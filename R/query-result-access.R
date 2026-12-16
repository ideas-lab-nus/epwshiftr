#' @include data-node-ranking.R query-result.R
NULL

# Check source endpoints and reuse their reachability and latency evidence.

# query_result__url_scheme {{{
query_result__url_scheme <- function(url) {
    url <- as.character(url)
    out <- rep(NA_character_, length(url))
    ok <- !is.na(url) & nzchar(url)
    windows_drive_path <- ok & grepl("^[A-Za-z]:[/\\\\]", url)
    has_scheme <- ok &
        !windows_drive_path &
        grepl("^[A-Za-z][A-Za-z0-9+.-]*:", url)
    out[has_scheme] <- tolower(sub(
        "^([A-Za-z][A-Za-z0-9+.-]*):.*$",
        "\\1",
        url[has_scheme]
    ))
    out
}
# }}}

# query_result__url_http {{{
query_result__url_http <- function(url) {
    query_result__url_scheme(url) %in% c("http", "https")
}
# }}}

# query_result__url_local {{{
query_result__url_local <- function(url) {
    scheme <- query_result__url_scheme(url)
    missing <- is.na(url) | !nzchar(url)
    !missing & (is.na(scheme) | scheme == "file")
}
# }}}

# query_result__url_path {{{
query_result__url_path <- function(url) {
    url <- as.character(url[[1L]])
    scheme <- query_result__url_scheme(url)
    if (identical(scheme, "file")) {
        path <- sub("^file://", "", url, ignore.case = TRUE)
        path <- sub("^localhost(?=/)", "", path, perl = TRUE)
        return(utils::URLdecode(path))
    }

    url
}
# }}}

# query_result__url_host {{{
query_result__url_host <- function(url) {
    url <- as.character(url)
    out <- rep(NA_character_, length(url))
    use <- query_result__url_http(url)
    out[use] <- sub("^[A-Za-z][A-Za-z0-9+.-]*://([^/:?#]+).*$", "\\1", url[use])
    out
}
# }}}

# query_result__reach_missing {{{
query_result__reach_missing <- function(error) {
    list(reachable = NA, latency_ms = NA_real_, error = error)
}
# }}}

# query_result__reach_local {{{
query_result__reach_local <- function(url) {
    path <- query_result__url_path(url)
    ok <- file.exists(path)
    list(
        reachable = ok,
        latency_ms = 0,
        error = if (ok) NA_character_ else "File does not exist."
    )
}
# }}}

# query_result__reach_config {{{
query_result__reach_config <- function(
    check = NULL,
    include_level = FALSE,
    default_level = "data_node"
) {
    defaults <- list(
        timeout = 5,
        concurrency = 1L,
        network_policy = NULL,
        cache_seconds = 3600L,
        cache_failures_seconds = 0L
    )
    if (isTRUE(include_level)) {
        defaults$level <- default_level
    }
    if (!is.null(check)) {
        if (!is.list(check) || is.data.frame(check)) {
            cli::cli_abort("`check` must be `NULL` or a named list.")
        }
        if (length(check)) {
            names <- names(check)
            if (is.null(names) || any(!nzchar(names))) {
                cli::cli_abort("`check` must be a named list.")
            }
            unknown <- setdiff(names, names(defaults))
            if (length(unknown)) {
                cli::cli_abort("Unknown `check` field{?s}: {.field {unknown}}.")
            }
            defaults[names] <- check
        }
    }

    query_result__reach_check(
        timeout = defaults$timeout,
        network_policy = defaults$network_policy,
        check_concurrency = defaults$concurrency
    )
    checkmate::assert_count(defaults$cache_seconds, positive = FALSE)
    checkmate::assert_count(defaults$cache_failures_seconds, positive = FALSE)
    defaults$concurrency <- as.integer(defaults$concurrency)
    defaults$cache_seconds <- as.integer(defaults$cache_seconds)
    defaults$cache_failures_seconds <- as.integer(
        defaults$cache_failures_seconds
    )
    if (isTRUE(include_level)) {
        defaults$level <- match.arg(defaults$level, c("data_node", "url"))
    }

    defaults
}
# }}}

# query_result__reach_check {{{
query_result__reach_check <- function(
    timeout = 5,
    network_policy = NULL,
    check_concurrency = NULL
) {
    checkmate::assert_number(timeout, lower = 0, finite = TRUE)
    if (timeout <= 0) {
        cli::cli_abort("`timeout` must be greater than zero.")
    }
    if (!is.null(network_policy)) {
        checkmate::assert_list(network_policy, names = "unique")
    }
    if (!is.null(check_concurrency)) {
        checkmate::assert_count(check_concurrency, positive = TRUE)
    }

    invisible(NULL)
}
# }}}

# query_result__node_urls {{{
query_result__node_urls <- function(node) {
    node <- as.character(node[[1L]])
    if (is.na(node) || !nzchar(node)) {
        return(character())
    }
    if (grepl("^https?://", node, ignore.case = TRUE)) {
        return(node)
    }

    c(sprintf("https://%s/", node), sprintf("http://%s/", node))
}
# }}}

# Build a configured curl handle for query-result reachability checks.
# query_result__curl_handle {{{
query_result__curl_handle <- function(
    timeout,
    network_policy = NULL,
    nobody = TRUE,
    failonerror = NULL,
    range = FALSE
) {
    policy <- if (is.null(network_policy)) list() else network_policy
    connect_timeout <- if (is.null(policy$connect_timeout)) {
        min(timeout, 3)
    } else {
        policy$connect_timeout
    }
    ssl_verifypeer <- if (is.null(policy$ssl_verifypeer)) {
        TRUE
    } else {
        policy$ssl_verifypeer
    }
    handle <- curl::new_handle()
    opts <- list(
        timeout = timeout,
        followlocation = TRUE,
        ssl_verifypeer = isTRUE(ssl_verifypeer)
    )
    if (!is.null(connect_timeout)) {
        opts$connecttimeout <- connect_timeout
    }
    proxy <- state__nonempty_chr1(policy$proxy, default = NULL)
    if (!is.null(proxy)) {
        opts$proxy <- proxy
    }
    useragent <- state__nonempty_chr1(policy$useragent, default = NULL)
    if (!is.null(useragent)) {
        opts$useragent <- useragent
    }
    if (isTRUE(nobody)) {
        opts$nobody <- TRUE
    }
    if (!is.null(failonerror)) {
        opts$failonerror <- isTRUE(failonerror)
    }
    do.call(curl::handle_setopt, c(list(handle = handle), opts))
    if (isTRUE(range)) {
        curl::handle_setheaders(handle, Range = "bytes=0-0")
    }
    handle
}
# }}}

# query_result__set_reach_rows {{{
query_result__set_reach_rows <- function(dt, i, res, extra = list()) {
    if (is.logical(i)) {
        i <- which(i)
    }
    if (!length(i)) {
        return(invisible(dt))
    }
    values <- c(
        list(
            reachable = as.logical(res$reachable),
            latency_ms = as.numeric(res$latency_ms),
            error = as.character(res$error)
        ),
        extra
    )
    for (col in names(values)) {
        data.table::set(dt, i = i, j = col, value = values[[col]])
    }
    invisible(dt)
}
# }}}

# query_result__node_try {{{
query_result__node_try <- function(url, timeout = 5, network_policy = NULL) {
    res <- query_result__url_try(
        url,
        timeout = timeout,
        network_policy = network_policy,
        nobody = TRUE,
        failonerror = FALSE
    )
    list(
        reachable = isTRUE(res$ok),
        latency_ms = res$latency_ms,
        error = res$error,
        check_url = url
    )
}
# }}}

# query_result__reach_node_url {{{
query_result__reach_node_url <- function(
    url,
    timeout = 5,
    network_policy = NULL
) {
    query_result__reach_check(timeout, network_policy)
    if (is.na(url) || !nzchar(url)) {
        check <- query_result__reach_missing("Missing URL.")
        check$check_url <- NA_character_
        return(check)
    }
    if (!query_result__url_http(url)) {
        check <- query_result__reach_missing("Unsupported URL scheme.")
        check$check_url <- url
        return(check)
    }

    query_result__node_try(
        url,
        timeout = timeout,
        network_policy = network_policy
    )
}
# }}}

# Parse a dotted-quad IPv4 literal host into raw byte values for CIDR matching.
# query_result__parse_ipv4_bytes {{{
query_result__parse_ipv4_bytes <- function(host) {
    if (!is.character(host) || length(host) != 1L || is.na(host)) {
        return(NULL)
    }
    raw_host <- trimws(host)
    if (!grepl("^[0-9]+(\\.[0-9]+){3}$", raw_host)) {
        return(NULL)
    }
    parts <- strsplit(raw_host, ".", fixed = TRUE)[[1L]]
    if (length(parts) != 4L || !all(grepl("^[0-9]{1,3}$", parts))) {
        return(NULL)
    }
    vals <- suppressWarnings(as.integer(parts))
    if (anyNA(vals) || any(vals < 0L | vals > 255L)) {
        return(NULL)
    }
    vals
}
# }}}

# Test whether parsed host IP bytes fall inside a net_bytes/prefix CIDR block.
# query_result__cidr_match {{{
query_result__cidr_match <- function(host_bytes, net_bytes, prefix) {
    if (
        is.null(host_bytes) ||
            is.null(net_bytes) ||
            length(host_bytes) != length(net_bytes) ||
            !is.finite(prefix) ||
            prefix < 1L ||
            prefix > length(host_bytes) * 8L
    ) {
        return(FALSE)
    }
    prefix <- as.integer(prefix)
    full_bytes <- prefix %/% 8L
    if (full_bytes > 0L) {
        idx <- seq_len(full_bytes)
        if (
            !identical(
                as.integer(host_bytes[idx]),
                as.integer(net_bytes[idx])
            )
        ) {
            return(FALSE)
        }
    }
    rem_bits <- prefix %% 8L
    if (rem_bits > 0L) {
        mask <- bitwAnd(bitwShiftL(255L, 8L - rem_bits), 255L)
        b_pos <- full_bytes + 1L
        return(identical(
            bitwAnd(as.integer(host_bytes[[b_pos]]), mask),
            bitwAnd(as.integer(net_bytes[[b_pos]]), mask)
        ))
    }
    TRUE
}
# }}}

# Report whether the linked libcurl supports IPv4 CIDR entries in no_proxy.
# query_result__curl_has_cidr {{{
query_result__curl_has_cidr <- function() {
    tryCatch(
        numeric_version(
            strsplit(curl::curl_version()$version, "-", fixed = TRUE)[[1L]][[
                1L
            ]]
        ) >=
            "7.86.0",
        error = function(e) FALSE
    )
}
# }}}

# Check whether normalized bare hosts match any comma-separated no_proxy entry.
# query_result__proxy_bypassed {{{
query_result__proxy_bypassed <- function(hosts, no_proxy) {
    n <- length(hosts)
    out <- rep(FALSE, n)
    raw <- state__nonempty_chr1(no_proxy, default = NULL)
    if (!n || is.null(raw)) {
        return(out)
    }
    if (identical(raw, "*")) {
        return(!is.na(hosts) & hosts != "_default")
    }
    raw_parts <- strsplit(raw, ",", fixed = TRUE)[[1L]]
    raw_entries <- character()
    for (part in raw_parts) {
        # libcurl trims only horizontal whitespace around comma-separated entries
        # and stops parsing once embedded whitespace terminates a token.
        tok <- sub("^[ \t]+", "", sub("[ \t]+$", "", part))
        if (!nzchar(tok)) {
            next
        }
        has_blank <- grepl("[ \t]", tok)
        if (has_blank) {
            tok <- sub("[ \t].*$", "", tok)
        }
        tok <- tolower(tok)
        if (nzchar(tok) && tok != "*") {
            raw_entries <- c(raw_entries, tok)
        }
        if (has_blank) {
            break
        }
    }
    if (!length(raw_entries)) {
        return(out)
    }
    is_cidr <- grepl("/", raw_entries, fixed = TRUE)
    raw_host_entries <- raw_entries[!is_cidr]
    cidr_entries <- raw_entries[is_cidr]
    dns_entries <- sub("\\.$", "", sub("^\\.", "", raw_host_entries))
    dns_entries <- dns_entries[nzchar(dns_entries) & dns_entries != "*"]

    suffixes <- if (length(dns_entries)) {
        paste0(".", dns_entries)
    } else {
        character()
    }
    # Only match IPv4 CIDRs when linked libcurl supports CIDR exclusions (>= 7.86.0);
    # IPv6 CIDRs and unsupported entries remain conservatively routed via the proxy.
    has_cidr_support <- query_result__curl_has_cidr()
    cidr_specs <- list()
    if (isTRUE(has_cidr_support)) {
        for (ce in cidr_entries) {
            parts <- strsplit(ce, "/", fixed = TRUE)[[1L]]
            if (length(parts) != 2L || !grepl("^[0-9]+$", parts[[2L]])) {
                next
            }
            net_bytes <- query_result__parse_ipv4_bytes(parts[[1L]])
            prefix <- suppressWarnings(as.integer(parts[[2L]]))
            if (
                is.null(net_bytes) ||
                    is.na(prefix) ||
                    prefix < 1L ||
                    prefix > 32L
            ) {
                next
            }
            cidr_specs[[length(cidr_specs) + 1L]] <- list(
                bytes = net_bytes,
                prefix = prefix
            )
        }
    }
    if (!length(raw_host_entries) && !length(cidr_specs)) {
        return(out)
    }
    valid <- !is.na(hosts) & hosts != "_default"
    if (!any(valid)) {
        return(out)
    }
    has_cidr <- length(cidr_specs) > 0L
    out[valid] <- vapply(
        hosts[valid],
        function(h) {
            if (startsWith(h, "[") && endsWith(h, "]")) {
                h_bare <- substr(h, 2L, nchar(h) - 1L)
                return(length(dns_entries) > 0L && h_bare %in% dns_entries)
            }
            h_v4 <- query_result__parse_ipv4_bytes(h)
            if (!is.null(h_v4)) {
                if (length(raw_host_entries) > 0L && h %in% raw_host_entries) {
                    return(TRUE)
                }
                if (!has_cidr) {
                    return(FALSE)
                }
                return(any(vapply(
                    cidr_specs,
                    function(s) {
                        query_result__cidr_match(h_v4, s$bytes, s$prefix)
                    },
                    logical(1L)
                )))
            }
            h_dns <- sub("\\.$", "", h)
            length(dns_entries) > 0L &&
                (h_dns %in% dns_entries || any(endsWith(h_dns, suffixes)))
        },
        logical(1L)
    )
    out
}
# }}}

# Resolve the effective proxy URL per target matching network_policy$proxy or
# libcurl proxy environment variables when no_proxy does not bypass the host.
# query_result__effective_proxy {{{
query_result__effective_proxy <- function(urls, hosts, proxy = NULL) {
    n <- length(urls)
    out <- rep(NA_character_, n)
    is_http <- !is.na(urls) & grepl("^https?://", urls, ignore.case = TRUE)
    if (!any(is_http)) {
        return(out)
    }
    no_proxy <- state__nonempty_chr1(
        Sys.getenv("no_proxy", unset = ""),
        default = state__nonempty_chr1(
            Sys.getenv("NO_PROXY", unset = ""),
            default = NULL
        )
    )
    bypassed <- query_result__proxy_bypassed(hosts, no_proxy)
    active <- is_http & !bypassed
    if (!any(active)) {
        return(out)
    }

    explicit_proxy <- state__nonempty_chr1(proxy, default = NULL)
    if (!is.null(explicit_proxy)) {
        out[active] <- explicit_proxy
        return(out)
    }

    first_env <- function(keys) {
        for (k in keys) {
            val <- state__nonempty_chr1(
                Sys.getenv(k, unset = ""),
                default = NULL
            )
            if (!is.null(val)) {
                return(val)
            }
        }
        NULL
    }
    http_keys <- if (identical(.Platform$OS.type, "windows")) {
        c("http_proxy", "HTTP_PROXY", "all_proxy", "ALL_PROXY")
    } else {
        # Match libcurl on Unix, where uppercase HTTP_PROXY is ignored.
        c("http_proxy", "all_proxy", "ALL_PROXY")
    }
    http_proxy <- first_env(http_keys)
    https_proxy <- first_env(c(
        "https_proxy",
        "HTTPS_PROXY",
        "all_proxy",
        "ALL_PROXY"
    ))
    is_https <- grepl("^https://", urls, ignore.case = TRUE)
    if (!is.null(https_proxy)) {
        out[active & is_https] <- https_proxy
    }
    if (!is.null(http_proxy)) {
        out[active & !is_https] <- http_proxy
    }
    out
}
# }}}

# Extract normalized lower-case hostnames from URLs or proxy specs without scheme.
# query_result__extract_host {{{
query_result__extract_host <- function(values, allow_schemeless = FALSE) {
    n <- length(values)
    if (!n) {
        return(character())
    }
    raw_vals <- trimws(as.character(values))
    hosts <- rep.int("_default", n)
    has_scheme <- !is.na(raw_vals) &
        grepl("^[A-Za-z][A-Za-z0-9+.-]*://", raw_vals)
    if (isTRUE(allow_schemeless)) {
        add_scheme <- !is.na(raw_vals) & nzchar(raw_vals) & !has_scheme
        if (any(add_scheme)) {
            raw_vals[add_scheme] <- paste0("http://", raw_vals[add_scheme])
            has_scheme[add_scheme] <- TRUE
        }
    }
    if (any(has_scheme)) {
        auth <- sub(
            "^[A-Za-z][A-Za-z0-9+.-]*://([^/?#]*).*$",
            "\\1",
            raw_vals[has_scheme]
        )
        # Strip optional userinfo@ before dropping trailing :port.
        auth <- sub("^.*@", "", auth)
        is_v6 <- startsWith(auth, "[")
        if (any(is_v6)) {
            auth[is_v6] <- sub("^(\\[[^]]+\\])(:[0-9]*)?$", "\\1", auth[is_v6])
        }
        if (any(!is_v6)) {
            auth[!is_v6] <- sub("\\.$", "", sub(":[0-9]*$", "", auth[!is_v6]))
        }
        auth <- tolower(auth)
        ok <- !is.na(auth) & nzchar(auth)
        hosts[which(has_scheme)[ok]] <- auth[ok]
    }
    hosts
}
# }}}

# Extract normalized lower-case host keys so wave admission and contention
# tracking match across default ports, userinfo, and host casing. When an
# explicit or environment proxy applies, HTTP/HTTPS URLs collapse onto one proxy
# key so waves respect libcurl's per-proxy host connection cap.
# query_result__wave_host {{{
query_result__wave_host <- function(urls, proxy = NULL) {
    n <- length(urls)
    if (!n) {
        return(character())
    }
    raw_urls <- as.character(urls)
    hosts <- query_result__extract_host(raw_urls, allow_schemeless = FALSE)
    eff_proxy <- query_result__effective_proxy(raw_urls, hosts, proxy = proxy)
    use_proxy <- !is.na(eff_proxy) & nzchar(eff_proxy)
    if (any(use_proxy)) {
        hosts[use_proxy] <- paste0(
            "_proxy:",
            query_result__extract_host(
                eff_proxy[use_proxy],
                allow_schemeless = TRUE
            )
        )
    }
    hosts
}
# }}}

# Allocate bounded integer slots across hosts proportionally to remaining queue
# lengths using capped Hamilton (largest-remainder) apportionment.
# query_result__alloc_slots {{{
query_result__alloc_slots <- function(rem, cap, target) {
    n_act <- length(rem)
    target <- as.integer(target)
    if (!n_act || is.na(target) || target <= 0L) {
        return(integer(n_act))
    }
    rem <- as.integer(rem)
    cap <- pmin.int(rem, as.integer(cap))
    if (sum(cap) <= target) {
        return(cap)
    }
    take <- integer(n_act)
    repeat {
        free <- which(take < cap)
        rem_target <- target - sum(take)
        if (!length(free) || rem_target <= 0L) {
            break
        }
        w <- as.numeric(rem[free])
        total_w <- sum(w)
        if (!is.finite(total_w) || total_w <= 0) {
            break
        }
        quota <- (w * rem_target) / total_w
        over <- quota >= cap[free]
        if (any(over)) {
            take[free[over]] <- cap[free[over]]
            next
        }
        base_take <- as.integer(floor(quota))
        take[free] <- base_take
        leftover <- target - sum(take)
        if (leftover > 0L) {
            frac <- quota - base_take
            ord <- free[order(frac, rem[free], decreasing = TRUE)]
            bump <- ord[seq_len(min(leftover, length(ord)))]
            take[bump] <- take[bump] + 1L
        }
        break
    }
    take
}
# }}}

# Encode unsafe bytes in resolved redirect path or query segments consistently
# with libcurl without double-encoding existing percent escapes.
# query_result__encode_redirect_part {{{
query_result__encode_redirect_part <- function(text, space_as_plus = FALSE) {
    if (is.null(text) || !nzchar(text)) {
        return(text)
    }
    if (
        !grepl(
            "[^A-Za-z0-9._~:/?#\\[\\]@!$&'()*+,;=%%-]",
            text,
            perl = TRUE
        )
    ) {
        return(text)
    }
    raw_bytes <- charToRaw(enc2utf8(text))
    safe_raw <- charToRaw(paste0(
        "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789",
        "-._~:/?#[]@!$&'()*+,;=%"
    ))
    out <- character(length(raw_bytes))
    for (i in seq_along(raw_bytes)) {
        b <- raw_bytes[[i]]
        if (b %in% safe_raw) {
            out[[i]] <- rawToChar(b)
        } else if (identical(b, as.raw(0x20L))) {
            out[[i]] <- if (isTRUE(space_as_plus)) "+" else "%20"
        } else {
            out[[i]] <- sprintf("%%%02X", as.integer(b))
        }
    }
    paste0(out, collapse = "")
}
# }}}

# query_result__encode_redirect_url {{{
query_result__encode_redirect_url <- function(url) {
    if (is.null(url) || !query_result__url_http(url)) {
        return(url)
    }
    origin <- sub(
        "^([A-Za-z][A-Za-z0-9+.-]*://[^/?#]*).*$",
        "\\1",
        url
    )
    rest <- substring(url, nchar(origin) + 1L)
    if (!nzchar(rest)) {
        return(url)
    }
    if (grepl("\\?", rest, fixed = FALSE)) {
        path_part <- sub("\\?.*$", "", rest)
        query_part <- sub("^[^?]*\\?", "", rest)
        paste0(
            origin,
            query_result__encode_redirect_part(
                path_part,
                space_as_plus = FALSE
            ),
            "?",
            query_result__encode_redirect_part(query_part, space_as_plus = TRUE)
        )
    } else {
        paste0(
            origin,
            query_result__encode_redirect_part(rest, space_as_plus = FALSE)
        )
    }
}
# }}}

# Resolve HTTP redirect Location targets against the current request URL.
# query_result__resolve_redirect_url {{{
query_result__resolve_redirect_url <- function(base_url, location) {
    loc <- state__nonempty_chr1(location, default = NULL)
    if (is.null(loc)) {
        return(NULL)
    }
    normalize_path <- function(raw_path) {
        if (!nzchar(raw_path)) {
            return("")
        }
        segs <- strsplit(
            paste0(sub("^/", "", raw_path), "\001"),
            "/",
            fixed = TRUE
        )[[1L]]
        segs[[length(segs)]] <- sub("\001$", "", segs[[length(segs)]])
        stack <- character()
        n_seg <- length(segs)
        for (idx in seq_len(n_seg)) {
            seg <- segs[[idx]]
            if (identical(seg, ".")) {
                if (idx == n_seg) {
                    stack <- c(stack, "")
                }
            } else if (identical(seg, "..")) {
                if (length(stack)) {
                    stack <- stack[-length(stack)]
                }
                if (idx == n_seg) {
                    stack <- c(stack, "")
                }
            } else {
                stack <- c(stack, seg)
            }
        }
        paste0("/", paste(stack, collapse = "/"))
    }
    normalize_resolved_url <- function(url) {
        url <- sub("#.*$", "", url)
        if (!grepl("^[A-Za-z][A-Za-z0-9+.-]*://[^/?#]+", url)) {
            return(query_result__encode_redirect_url(url))
        }
        u_origin <- sub(
            "^([A-Za-z][A-Za-z0-9+.-]*://[^/?#]+).*$",
            "\\1",
            url
        )
        u_rest <- substr(url, nchar(u_origin) + 1L, nchar(url))
        if (!nzchar(u_rest) || startsWith(u_rest, "?")) {
            return(query_result__encode_redirect_url(url))
        }
        u_path <- sub("\\?.*$", "", u_rest)
        u_query <- if (grepl("\\?", u_rest, fixed = FALSE)) {
            sub("^[^?]*", "", u_rest)
        } else {
            ""
        }
        query_result__encode_redirect_url(paste0(
            u_origin,
            normalize_path(u_path),
            u_query
        ))
    }

    loc <- sub("#.*$", "", loc)
    if (!nzchar(loc)) {
        return(normalize_resolved_url(base_url))
    }
    if (grepl("^[A-Za-z][A-Za-z0-9+.-]*:", loc)) {
        return(normalize_resolved_url(loc))
    }
    scheme <- sub("^([A-Za-z][A-Za-z0-9+.-]*):.*$", "\\1", base_url)
    if (startsWith(loc, "//")) {
        return(normalize_resolved_url(paste0(scheme, ":", loc)))
    }
    origin <- sub(
        "^([A-Za-z][A-Za-z0-9+.-]*://[^/?#]+).*$",
        "\\1",
        base_url
    )
    if (startsWith(loc, "/")) {
        return(normalize_resolved_url(paste0(origin, loc)))
    }
    base_no_frag <- sub("#.*$", "", base_url)
    base_no_query <- sub("\\?.*$", "", base_no_frag)
    if (startsWith(loc, "?")) {
        return(normalize_resolved_url(paste0(base_no_query, loc)))
    }
    rel_path <- sub("\\?.*$", "", loc)
    rel_query <- if (grepl("\\?", loc, fixed = FALSE)) {
        sub("^[^?]*", "", loc)
    } else {
        ""
    }
    base_path <- sub(
        "^[A-Za-z][A-Za-z0-9+.-]*://[^/?#]*",
        "",
        base_no_query
    )
    if (!nzchar(base_path)) {
        base_path <- "/"
    } else {
        base_path <- normalize_path(base_path)
    }
    raw_path <- paste0(sub("[^/]*$", "", base_path), rel_path)
    norm_path <- normalize_path(raw_path)
    query_result__encode_redirect_url(paste0(origin, norm_path, rel_query))
}
# }}}

# Execute a normalized batch of URL checks through bounded curl waves.
# query_result__run_url_checks {{{
query_result__run_url_checks <- function(
    urls,
    timeout,
    network_policy,
    concurrency,
    serial_check,
    done_result,
    clock = function() proc.time()[["elapsed"]],
    failonerror = NULL,
    nobody = TRUE,
    request_url = function(url) url,
    retry_failed = TRUE
) {
    checkmate::assert_flag(retry_failed)
    # Keep serial execution authoritative for one target and as the fallback path.
    serial <- function(targets) {
        stats::setNames(lapply(targets, serial_check), targets)
    }
    if (!length(urls)) {
        return(stats::setNames(list(), character()))
    }
    if (concurrency <= 1L || length(urls) <= 1L) {
        return(serial(urls))
    }

    concurrency <- max(1L, as.integer(concurrency))
    host_limit <- 6L
    max_redirects <- 10L
    redirect_statuses <- c(300L, 301L, 302L, 303L, 307L, 308L)
    proxy <- state__nonempty_chr1(
        if (is.list(network_policy)) network_policy$proxy else NULL,
        default = NULL
    )
    connect_limit <- if (
        is.list(network_policy) && !is.null(network_policy$connect_timeout)
    ) {
        network_policy$connect_timeout
    } else {
        min(timeout, 3)
    }
    elapsed_secs <- function(t1, t0) {
        if (inherits(t1, "POSIXt")) {
            as.numeric(difftime(t1, t0, units = "secs"))
        } else {
            as.numeric(t1 - t0)
        }
    }
    req_urls <- vapply(urls, request_url, character(1L), USE.NAMES = FALSE)
    active_urls <- req_urls
    hops <- integer(length(urls))
    active_elapsed <- numeric(length(urls))
    hop_started_at <- vector("list", length(urls))
    handles_by_url <- vector("list", length(urls))
    on.exit(
        {
            for (h in handles_by_url) {
                if (!is.null(h)) {
                    try(curl::multi_cancel(h), silent = TRUE)
                }
            }
        },
        add = TRUE
    )
    has_pipewait <- "pipewait" %in% names(curl::curl_options())
    out <- vector("list", length(urls))
    names(out) <- urls
    failed <- rep(FALSE, length(urls))
    failure_messages <- rep(NA_character_, length(urls))

    cancel_handle <- function(idx) {
        h <- handles_by_url[[idx]]
        if (!is.null(h)) {
            try(curl::multi_cancel(h), silent = TRUE)
            handles_by_url[idx] <<- list(NULL)
        }
    }

    mark_timeout <- function(idx) {
        failed[[idx]] <<- TRUE
        failure_messages[[idx]] <<- sprintf(
            "Operation timed out after %d milliseconds.",
            as.integer(round(timeout * 1000))
        )
        cancel_handle(idx)
    }

    hop_elapsed <- function(data, now = clock(), started = NULL) {
        times <- if (is.list(data)) data$times else NULL
        if (is.numeric(times)) {
            for (nm in c("total", "starttransfer")) {
                if (
                    nm %in%
                        names(times) &&
                        is.finite(times[[nm]]) &&
                        times[[nm]] > 0
                ) {
                    return(unname(times[[nm]]))
                }
            }
        }
        if (is.null(started)) {
            return(0)
        }
        max(0, elapsed_secs(now, started))
    }

    extract_complete_redirect <- function(data, require_terminator = TRUE) {
        if (!is.list(data) || length(data$headers) == 0L) {
            return(NULL)
        }
        status <- suppressWarnings(as.integer(data$status_code))
        if (!isTRUE(status %in% redirect_statuses)) {
            return(NULL)
        }
        raw_hdr <- if (is.character(data$headers)) {
            charToRaw(paste(data$headers, collapse = "\r\n"))
        } else {
            data$headers
        }
        if (!is.raw(raw_hdr) || !length(raw_hdr)) {
            return(NULL)
        }
        raw_hdr <- raw_hdr[raw_hdr != as.raw(0L)]
        if (!length(raw_hdr)) {
            return(NULL)
        }
        hdr_bytes <- rawToChar(raw_hdr)
        status_re <- "(^|\r?\n)HTTP/[0-9]+(\\.[0-9]+)?[ \t]+[0-9]{3}"
        m <- gregexpr(status_re, hdr_bytes, useBytes = TRUE)[[1L]]
        if (m[[1L]] == -1L) {
            return(NULL)
        }
        last_pos <- m[[length(m)]]
        tail_bytes <- rawToChar(raw_hdr[last_pos:length(raw_hdr)])
        tail_bytes <- sub("^\r?\n", "", tail_bytes, useBytes = TRUE)
        has_term <- grepl("(\r?\n){2}", tail_bytes, useBytes = TRUE)
        if (isTRUE(require_terminator) && !has_term) {
            return(NULL)
        }
        block <- strsplit(tail_bytes, "(\r?\n){2}", useBytes = TRUE)[[1L]][[1L]]
        lines <- strsplit(block, "\r?\n", useBytes = TRUE)[[1L]]
        if (length(lines) <= 1L) {
            return(NULL)
        }
        loc_idx <- grep(
            "^[Ll][Oo][Cc][Aa][Tt][Ii][Oo][Nn]:",
            lines[-1L],
            useBytes = TRUE
        )
        if (!length(loc_idx)) {
            return(NULL)
        }
        val <- sub(
            "^[Ll][Oo][Cc][Aa][Tt][Ii][Oo][Nn]:[ \t]*",
            "",
            lines[-1L][[loc_idx[[length(loc_idx)]]]],
            useBytes = TRUE
        )
        val <- sub("[ \t]+$", "", val, useBytes = TRUE)
        if (!nzchar(val)) {
            return(NULL)
        }
        val_raw <- charToRaw(val)
        hi <- as.integer(val_raw) >= 128L
        if (any(hi)) {
            val <- paste0(
                vapply(
                    as.integer(val_raw),
                    function(b) {
                        if (b >= 128L) {
                            sprintf("%%%02X", b)
                        } else {
                            rawToChar(as.raw(b))
                        }
                    },
                    character(1L)
                ),
                collapse = ""
            )
        }
        val
    }

    queue_redirect <- function(idx, location) {
        if (active_elapsed[[idx]] >= timeout) {
            mark_timeout(idx)
            return(FALSE)
        }
        target_url <- query_result__resolve_redirect_url(
            active_urls[[idx]],
            location
        )
        if (
            is.null(target_url) ||
                !query_result__url_http(target_url)
        ) {
            failed[[idx]] <<- TRUE
            failure_messages[[idx]] <<- "Unsupported redirect location."
            cancel_handle(idx)
            return(FALSE)
        }
        if (hops[[idx]] >= max_redirects) {
            failed[[idx]] <<- TRUE
            failure_messages[[idx]] <<- sprintf(
                "Maximum (%d) redirects followed.",
                max_redirects
            )
            cancel_handle(idx)
            return(FALSE)
        }
        hops[[idx]] <<- hops[[idx]] + 1L
        active_urls[[idx]] <<- target_url
        hk <- query_result__wave_host(target_url, proxy = proxy)[[1L]]
        q <- redirect_queues[[hk]]
        if (is.null(q)) {
            redirect_queues[[hk]] <<- idx
            redirect_hosts <<- c(redirect_hosts, hk)
        } else {
            redirect_queues[[hk]] <<- c(q, idx)
        }
        redirect_count <<- redirect_count + 1L
        TRUE
    }

    make_pool <- function() {
        curl::new_pool(
            total_con = concurrency,
            host_con = min(concurrency, host_limit)
        )
    }
    pool <- make_pool()

    init_hosts <- query_result__wave_host(active_urls, proxy = proxy)
    init_levels <- unique(init_hosts)
    init_queues <- split(seq_along(urls), match(init_hosts, init_levels))
    init_len <- lengths(init_queues)
    init_pos <- rep.int(1L, length(init_queues))
    active_init_hosts <- seq_along(init_queues)

    in_flight <- integer()
    in_flight_host <- character(length(urls))
    redirect_queues <- list()
    redirect_hosts <- character()
    redirect_count <- 0L
    max_redirect_backlog <- max(concurrency * 2L, 16L)
    caught_redirects <- integer()

    # Schedule followlocation = FALSE through an event-driven poll = TRUE pool
    # pump so completed handles free slots immediately, ready redirects run
    # without waiting behind slow unrelated transfers, and per-URL cookies and
    # active timeout budgets carry cleanly across hops.
    admit_handle <- function(idx, host_key) {
        rem_timeout <- timeout - active_elapsed[[idx]]
        if (!is.finite(rem_timeout) || rem_timeout <= 0) {
            mark_timeout(idx)
            return(FALSE)
        }
        handle <- handles_by_url[[idx]]
        if (is.null(handle)) {
            handle <- query_result__curl_handle(
                timeout = timeout,
                network_policy = network_policy,
                nobody = nobody,
                failonerror = failonerror
            )
            # Isolate an in-memory cookie jar per request across hops.
            curl::handle_setopt(handle, cookiefile = "")
            if (!isTRUE(nobody)) {
                # Abort stalled 3xx response bodies once headers terminate.
                curl::handle_setopt(
                    handle,
                    noprogress = FALSE,
                    progressfunction = function(down, up) {
                        if (
                            !(idx %in% in_flight) ||
                                is.null(handles_by_url[[idx]])
                        ) {
                            return(TRUE)
                        }
                        d <- tryCatch(
                            curl::handle_data(handle),
                            error = function(e) NULL
                        )
                        if (
                            !is.null(
                                extract_complete_redirect(
                                    d,
                                    require_terminator = TRUE
                                )
                            )
                        ) {
                            caught_redirects <<- unique(c(
                                caught_redirects,
                                idx
                            ))
                            return(FALSE)
                        }
                        TRUE
                    }
                )
            }
            handles_by_url[[idx]] <<- handle
        }
        rem_ms <- max(1L, as.integer(round(rem_timeout * 1000)))
        opt_args <- list(
            handle = handle,
            url = active_urls[[idx]],
            followlocation = FALSE,
            timeout_ms = rem_ms
        )
        if (!is.null(connect_limit)) {
            opt_args$connecttimeout_ms <- if (connect_limit <= 0) {
                0L
            } else {
                max(
                    1L,
                    as.integer(round(min(rem_timeout, connect_limit) * 1000))
                )
            }
        }
        if (isTRUE(has_pipewait)) {
            opt_args$pipewait <- FALSE
        }
        do.call(curl::handle_setopt, opt_args)
        hop_started_at[[idx]] <<- clock()
        in_flight <<- c(in_flight, idx)
        in_flight_host[[idx]] <<- host_key

        curl::multi_add(
            handle,
            done = function(response) {
                in_flight <<- in_flight[in_flight != idx]
                now <- clock()
                hop_total <- hop_elapsed(
                    response,
                    now = now,
                    started = hop_started_at[[idx]]
                )
                active_elapsed[[idx]] <<- active_elapsed[[idx]] + hop_total
                location <- extract_complete_redirect(
                    response,
                    require_terminator = FALSE
                )
                if (!is.null(location)) {
                    queue_redirect(idx, location)
                    return(invisible(NULL))
                }
                res <- done_result(
                    response = response,
                    url = urls[[idx]],
                    started_at = now - active_elapsed[[idx]]
                )
                # Avoid out[[idx]] <<- NULL, which removes element idx
                # and shifts subsequent list entries in R.
                if (!is.null(res)) {
                    out[[idx]] <<- res
                }
                cancel_handle(idx)
            },
            fail = function(error) {
                in_flight <<- in_flight[in_flight != idx]
                d <- tryCatch(curl::handle_data(handle), error = function(e) {
                    NULL
                })
                location <- extract_complete_redirect(
                    d,
                    require_terminator = TRUE
                )
                if (!is.null(location)) {
                    active_elapsed[[idx]] <<- active_elapsed[[idx]] +
                        hop_elapsed(
                            d,
                            now = clock(),
                            started = hop_started_at[[idx]]
                        )
                    queue_redirect(idx, location)
                    return(invisible(NULL))
                }
                failed[[idx]] <<- TRUE
                failure_messages[[idx]] <<- if (inherits(error, "condition")) {
                    conditionMessage(error)
                } else {
                    as.character(error)[[1L]]
                }
                cancel_handle(idx)
            },
            pool = pool
        )
        TRUE
    }

    admit_available <- function() {
        host_count <- function(host_key) {
            if (!length(in_flight)) {
                return(0L)
            }
            sum(in_flight_host[in_flight] == host_key)
        }
        take_host_slots <- function(host_keys, rem) {
            headroom <- vapply(
                host_keys,
                function(hk) max(0L, host_limit - host_count(hk)),
                integer(1L)
            )
            cap <- pmin.int(rem, headroom)
            avail <- sum(cap)
            if (avail <= 0L) {
                return(NULL)
            }
            target <- min(concurrency - length(in_flight), avail)
            query_result__alloc_slots(rem, cap, target)
        }
        while (redirect_count > 0L && length(in_flight) < concurrency) {
            n_r <- length(redirect_hosts)
            rem <- lengths(redirect_queues[redirect_hosts], use.names = FALSE)
            take <- take_host_slots(redirect_hosts, rem)
            if (is.null(take)) {
                break
            }
            drop <- logical(n_r)
            for (i in seq_len(n_r)) {
                tk <- take[[i]]
                if (tk > 0L) {
                    hk <- redirect_hosts[[i]]
                    q <- redirect_queues[[hk]]
                    for (idx in q[seq_len(tk)]) {
                        admit_handle(idx, hk)
                    }
                    redirect_count <<- redirect_count - tk
                    if (tk >= length(q)) {
                        redirect_queues[[hk]] <<- NULL
                        drop[[i]] <- TRUE
                    } else {
                        redirect_queues[[hk]] <<- q[-seq_len(tk)]
                    }
                }
            }
            if (any(drop)) {
                redirect_hosts <<- redirect_hosts[!drop]
            }
        }
        while (
            redirect_count < max_redirect_backlog &&
                length(in_flight) < concurrency &&
                length(active_init_hosts) > 0L
        ) {
            n_act <- length(active_init_hosts)
            rem <- init_len[active_init_hosts] -
                init_pos[active_init_hosts] +
                1L
            take <- take_host_slots(init_levels[active_init_hosts], rem)
            if (is.null(take)) {
                break
            }
            drop <- logical(n_act)
            for (i in seq_len(n_act)) {
                h <- active_init_hosts[[i]]
                tk <- take[[i]]
                if (tk > 0L) {
                    pos <- init_pos[[h]]
                    src_end <- pos + tk - 1L
                    hk <- init_levels[[h]]
                    for (idx in init_queues[[h]][pos:src_end]) {
                        admit_handle(idx, hk)
                    }
                    init_pos[[h]] <<- src_end + 1L
                }
                if (init_pos[[h]] > init_len[[h]]) {
                    drop[[i]] <- TRUE
                }
            }
            if (any(drop)) {
                active_init_hosts <<- active_init_hosts[!drop]
            }
        }
    }

    scan_stalled_redirects <- function() {
        if (!length(in_flight)) {
            return(0L)
        }
        moved <- 0L
        for (idx in in_flight) {
            h <- handles_by_url[[idx]]
            if (is.null(h)) {
                next
            }
            d <- tryCatch(curl::handle_data(h), error = function(e) NULL)
            location <- extract_complete_redirect(d, require_terminator = TRUE)
            if (is.null(location)) {
                next
            }
            try(curl::multi_cancel(h), silent = TRUE)
            in_flight <<- in_flight[in_flight != idx]
            active_elapsed[[idx]] <<- active_elapsed[[idx]] +
                hop_elapsed(d, now = clock(), started = hop_started_at[[idx]])
            queue_redirect(idx, location)
            moved <- moved + 1L
        }
        moved
    }

    no_progress_elapsed <- 0
    while (
        redirect_count > 0L ||
            length(active_init_hosts) > 0L ||
            length(in_flight) > 0L
    ) {
        admit_available()
        if (!length(in_flight)) {
            if (redirect_count == 0L && !length(active_init_hosts)) {
                break
            }
            next
        }
        max_rem <- max(pmax(timeout - active_elapsed[in_flight], 0))
        step_timeout <- max(2 * max_rem, 2)
        before_in_flight <- in_flight
        caught_redirects <- integer()
        step_t0 <- clock()
        st <- tryCatch(
            curl::multi_run(timeout = step_timeout, poll = TRUE, pool = pool),
            interrupt = function(e) {
                if (length(caught_redirects) > 0L) {
                    return(structure(
                        list(pending = length(in_flight)),
                        class = "epwshiftr_redirect_interrupt"
                    ))
                }
                rlang::interrupt()
            },
            error = function(error) {
                structure(list(error = error), class = "epwshiftr_pool_error")
            }
        )
        if (inherits(st, "epwshiftr_pool_error")) {
            # A failed pool slice cancels remaining in-flight handles as
            # unreported without touching later, unattempted queued URLs.
            for (idx in in_flight) {
                cancel_handle(idx)
            }
            in_flight <- integer()
            pool <- make_pool()
            no_progress_elapsed <- 0
            next
        }
        aborted_redirects <- if (!isTRUE(nobody)) {
            scan_stalled_redirects()
        } else {
            0L
        }
        progressed <- !identical(in_flight, before_in_flight) ||
            aborted_redirects > 0L
        if (isTRUE(progressed)) {
            no_progress_elapsed <- 0
        } else if (is.null(st) || (is.list(st) && isTRUE(st$pending == 0L))) {
            for (idx in in_flight) {
                cancel_handle(idx)
            }
            in_flight <- integer()
            no_progress_elapsed <- 0
        } else {
            step_dt <- max(0, elapsed_secs(clock(), step_t0))
            no_progress_elapsed <- no_progress_elapsed +
                max(step_dt, step_timeout * 0.5)
            if (no_progress_elapsed >= max(2 * max_rem, 2)) {
                for (idx in in_flight) {
                    cancel_handle(idx)
                }
                in_flight <- integer()
                no_progress_elapsed <- 0
            }
        }
    }

    # Pool errors retain completed callbacks and use the same bounded recovery
    # as a timeout; never restart every previously successful URL.

    # HTTP checks may need a serial HEAD-to-Range recovery. A failed DDS GET is
    # already conclusive and should not repeat the same timeout one URL at a
    # time after the concurrent request has finished.
    unreported <- vapply(out, is.null, logical(1L)) & !failed
    if (any(unreported)) {
        retry_unreported <- isTRUE(retry_failed) ||
            sum(unreported) <= min(concurrency, 8L)
        if (isTRUE(retry_unreported)) {
            # HTTP reachability checks and a small indeterminate tail retain
            # serial recovery without reopening hundreds of timed-out handles.
            out[unreported] <- lapply(urls[unreported], serial_check)
        } else {
            # A large OPeNDAP pool may reach its wall-clock limit before every
            # queued handle invokes a callback. Classify those handles without
            # turning one bounded concurrent check into hours of serial retries.
            out[unreported] <- lapply(which(unreported), function(index) {
                list(
                    reachable = FALSE,
                    latency_ms = NA_real_,
                    error = paste(
                        "Concurrent URL check ended without a response",
                        "before the pool timeout."
                    )
                )
            })
        }
    }
    if (any(failed)) {
        if (isTRUE(retry_failed)) {
            out[failed] <- lapply(urls[failed], serial_check)
        } else {
            out[failed] <- lapply(which(failed), function(index) {
                message <- failure_messages[[index]]
                if (is.na(message) || !nzchar(message)) {
                    message <- "Concurrent URL check failed without a response."
                }
                list(
                    reachable = FALSE,
                    latency_ms = NA_real_,
                    error = message
                )
            })
        }
    }

    out
}
# }}}

# Check a normalized batch of HTTP(S) URLs for either HTTP service availability
# ("http") or data-node responsiveness ("node").
# query_result__reach_urls {{{
query_result__reach_urls <- function(
    urls,
    mode = c("http", "node"),
    timeout = 5,
    network_policy = NULL,
    check_concurrency = 1L
) {
    mode <- match.arg(mode)
    is_node <- identical(mode, "node")
    urls <- unique(urls[!is.na(urls) & nzchar(urls)])
    urls <- urls[query_result__url_http(urls)]
    out <- query_result__run_url_checks(
        urls = urls,
        timeout = timeout,
        network_policy = network_policy,
        concurrency = check_concurrency,
        # Keep data-node checks status-agnostic and HTTP service checks on
        # HEAD-then-Range recovery.
        serial_check = function(url) {
            if (is_node) {
                query_result__reach_node_url(
                    url,
                    timeout = timeout,
                    network_policy = network_policy
                )
            } else {
                query_result__reach_url(
                    url,
                    timeout = timeout,
                    network_policy = network_policy
                )
            }
        },
        done_result = function(response, url, started_at) {
            if (!is_node && !query_result__head_has_content(response)) {
                # Defer to a direct 1-byte Range GET below without repeating HEAD.
                return(list(.needs_range = TRUE))
            }
            res <- list(
                reachable = TRUE,
                latency_ms = (proc.time()[["elapsed"]] - started_at) * 1000,
                error = NA_character_
            )
            if (is_node) {
                res$check_url <- url
            }
            res
        },
        failonerror = !is_node
    )
    if (!is_node && length(out)) {
        out_names <- names(out)
        for (k in seq_along(out)) {
            if (isTRUE(out[[k]]$.needs_range)) {
                out[[k]] <- query_result__reach_url_range(
                    out_names[[k]],
                    timeout = timeout,
                    network_policy = network_policy
                )
            }
        }
    }
    out
}
# }}}

# query_result__net_key {{{
query_result__net_key <- function(network_policy = NULL) {
    if (is.null(network_policy) || !length(network_policy)) {
        return(NULL)
    }
    network_policy[sort(names(network_policy))]
}
# }}}

# query_result__reach_cache_key {{{
query_result__reach_cache_key <- function(
    level,
    target,
    timeout = 5,
    network_policy = NULL
) {
    cache__key(
        "reach",
        list(
            level = level,
            target = target,
            timeout = timeout,
            network_policy = query_result__net_key(network_policy)
        )
    )
}
# }}}

# query_result__reach_cache_get {{{
query_result__reach_cache_get <- function(
    level,
    target,
    timeout = 5,
    network_policy = NULL,
    cache_seconds = 3600L,
    cache_failures_seconds = 0L
) {
    if (cache__mode() == "off") {
        return(NULL)
    }
    key <- query_result__reach_cache_key(level, target, timeout, network_policy)
    cached <- cache__get()$get(key)
    if (cache__missing(cached)) {
        if (cache__mode() == "offline") {
            cli::cli_abort(
                "Cache miss in offline mode for reachability check target {.val {target}}."
            )
        }
        return(NULL)
    }
    if (is.null(cached$timestamp) || !inherits(cached$timestamp, "POSIXt")) {
        return(NULL)
    }

    age <- as.numeric(difftime(Sys.time(), cached$timestamp, units = "secs"))
    ttl <- if (isTRUE(cached$result$reachable)) {
        cache_seconds
    } else {
        cache_failures_seconds
    }
    if (is.na(age) || is.na(ttl) || ttl <= 0L || age > ttl) {
        return(NULL)
    }

    result <- cached$result
    result$check_cached <- TRUE
    result
}
# }}}

# query_result__reach_cache_set {{{
query_result__reach_cache_set <- function(
    level,
    target,
    timeout = 5,
    network_policy = NULL,
    result,
    cache_seconds = 3600L,
    cache_failures_seconds = 0L
) {
    if (cache__mode() == "off" || is.na(target) || !nzchar(target)) {
        return(invisible(NULL))
    }
    ok <- isTRUE(result$reachable)
    if ((!ok && cache_failures_seconds <= 0L) || (ok && cache_seconds <= 0L)) {
        return(invisible(NULL))
    }

    key <- query_result__reach_cache_key(level, target, timeout, network_policy)
    value <- list(
        timestamp = Sys.time(),
        result = list(
            reachable = as.logical(result$reachable),
            latency_ms = as.numeric(result$latency_ms),
            error = as.character(result$error),
            check_url = as.character(result$check_url)
        )
    )
    cache__get()$set(key, value)
    invisible(NULL)
}
# }}}

# Confirm that a successful HTTP HEAD response advertises a positive payload
# length in its final header block. Broken ESGF THREDDS nodes (for example
# esgf-data04.diasjp.net) reply to HEAD with status 200 and no Content-Length
# even when the backing file is missing and GET/Range returns 404; treating
# such responses as inconclusive forces a 1-byte Range GET verification.
# query_result__head_has_content {{{
query_result__head_has_content <- function(response) {
    if (is.null(response) || is.null(response$headers)) {
        return(FALSE)
    }
    blocks <- tryCatch(
        curl::parse_headers(response$headers, multiple = TRUE),
        error = function(e) list()
    )
    if (!length(blocks)) {
        return(FALSE)
    }
    headers <- tryCatch(
        curl::parse_headers_list(blocks[[length(blocks)]]),
        error = function(e) list()
    )
    cl <- headers[["content-length"]]
    if (is.null(cl) || !length(cl)) {
        return(FALSE)
    }
    len <- suppressWarnings(as.numeric(cl[[length(cl)]]))
    is.finite(len) && len > 0
}
# }}}

# query_result__url_try {{{
query_result__url_try <- function(
    url,
    timeout = 5,
    network_policy = NULL,
    nobody = TRUE,
    range = FALSE,
    failonerror = TRUE
) {
    start <- proc.time()[["elapsed"]]
    tryCatch(
        {
            handle <- query_result__curl_handle(
                timeout = timeout,
                network_policy = network_policy,
                nobody = nobody,
                failonerror = failonerror,
                range = range
            )
            response <- curl::curl_fetch_memory(url, handle = handle)
            list(
                ok = TRUE,
                latency_ms = (proc.time()[["elapsed"]] - start) * 1000,
                error = NA_character_,
                response = response
            )
        },
        error = function(e) {
            list(
                ok = FALSE,
                latency_ms = NA_real_,
                error = conditionMessage(e),
                response = NULL
            )
        }
    )
}
# }}}

# Verify HTTP file availability using a 1-byte Range GET request when HEAD fails
# or omits a positive Content-Length header.
# query_result__reach_url_range {{{
query_result__reach_url_range <- function(
    url,
    timeout = 5,
    network_policy = NULL,
    fallback_error = NULL
) {
    body <- query_result__url_try(
        url,
        timeout = timeout,
        network_policy = network_policy,
        nobody = FALSE,
        range = TRUE
    )
    if (isTRUE(body$ok)) {
        return(list(
            reachable = TRUE,
            latency_ms = body$latency_ms,
            error = NA_character_
        ))
    }

    errs <- c(body$error, fallback_error, "URL check failed.")
    errs <- errs[!is.na(errs) & nzchar(errs)]
    list(reachable = FALSE, latency_ms = NA_real_, error = errs[[1L]])
}
# }}}

# query_result__reach_url {{{
query_result__reach_url <- function(url, timeout = 5, network_policy = NULL) {
    query_result__reach_check(timeout, network_policy)

    if (is.na(url) || !nzchar(url)) {
        return(query_result__reach_missing("Missing URL."))
    }
    if (query_result__url_local(url)) {
        return(query_result__reach_local(url))
    }
    if (!query_result__url_http(url)) {
        return(query_result__reach_missing("Unsupported URL scheme."))
    }

    head <- query_result__url_try(
        url,
        timeout = timeout,
        network_policy = network_policy,
        nobody = TRUE
    )
    if (isTRUE(head$ok) && query_result__head_has_content(head$response)) {
        return(list(
            reachable = TRUE,
            latency_ms = head$latency_ms,
            error = NA_character_
        ))
    }

    query_result__reach_url_range(
        url,
        timeout = timeout,
        network_policy = network_policy,
        fallback_error = head$error
    )
}
# }}}

# Convert an ESGF OPeNDAP data URL to its DAP2 Dataset Descriptor Structure
# endpoint without carrying a selection expression or fragment into the check.
# query_result__opendap_dds_url {{{
query_result__opendap_dds_url <- function(url) {
    url <- sub("[?#].*$", "", as.character(url))
    url <- sub("\\.html$", "", url, ignore.case = TRUE)
    data.table::fifelse(
        grepl("\\.dds$", url, ignore.case = TRUE),
        url,
        paste0(url, ".dds")
    )
}
# }}}

# Confirm that a successful HTTP response is a DAP Dataset Descriptor Structure
# rather than an HTML error page returned with status 200.
# query_result__valid_dds {{{
query_result__valid_dds <- function(content) {
    if (is.null(content) || !length(content)) {
        return(FALSE)
    }
    text <- tryCatch(rawToChar(content), error = function(error) "")
    isTRUE(grepl("^[[:space:]]*Dataset[[:space:]]*\\{", text)) &&
        isTRUE(grepl(
            "\\}[[:space:]]*[^;[:space:]]+[[:space:]]*;[[:space:]]*$",
            text
        ))
}
# }}}

# Check one exact OPeNDAP file endpoint by requesting its DDS metadata. A data
# node homepage or an arbitrary 200 response cannot satisfy this contract.
# query_result__check_opendap_url {{{
query_result__check_opendap_url <- function(
    url,
    timeout = 5,
    network_policy = NULL
) {
    query_result__reach_check(timeout, network_policy)
    if (is.na(url) || !nzchar(url)) {
        return(query_result__reach_missing("Missing URL."))
    }
    if (!query_result__url_http(url)) {
        return(query_result__reach_missing("Unsupported URL scheme."))
    }
    started_at <- proc.time()[["elapsed"]]
    tryCatch(
        {
            handle <- query_result__curl_handle(
                timeout = timeout,
                network_policy = network_policy,
                nobody = FALSE,
                failonerror = TRUE
            )
            response <- curl::curl_fetch_memory(
                query_result__opendap_dds_url(url),
                handle = handle
            )
            if (!query_result__valid_dds(response$content)) {
                return(list(
                    reachable = FALSE,
                    latency_ms = NA_real_,
                    error = "OPeNDAP endpoint did not return a valid DDS response."
                ))
            }
            list(
                reachable = TRUE,
                latency_ms = (proc.time()[["elapsed"]] - started_at) * 1000,
                error = NA_character_
            )
        },
        error = function(error) {
            list(
                reachable = FALSE,
                latency_ms = NA_real_,
                error = conditionMessage(error)
            )
        }
    )
}
# }}}

# Check unique OPeNDAP URLs concurrently while retaining the original base URL
# as the result key used by catalog records and cache entries.
# query_result__check_opendap_urls {{{
query_result__check_opendap_urls <- function(
    urls,
    timeout = 5,
    network_policy = NULL,
    concurrency = 1L
) {
    urls <- unique(urls[!is.na(urls) & nzchar(urls)])
    urls <- urls[query_result__url_http(urls)]
    query_result__run_url_checks(
        urls = urls,
        timeout = timeout,
        network_policy = network_policy,
        concurrency = concurrency,
        serial_check = function(url) {
            query_result__check_opendap_url(
                url,
                timeout = timeout,
                network_policy = network_policy
            )
        },
        done_result = function(response, url, started_at) {
            if (!query_result__valid_dds(response$content)) {
                return(list(
                    reachable = FALSE,
                    latency_ms = NA_real_,
                    error = "OPeNDAP endpoint did not return a valid DDS response."
                ))
            }
            list(
                reachable = TRUE,
                latency_ms = (proc.time()[["elapsed"]] - started_at) * 1000,
                error = NA_character_
            )
        },
        failonerror = TRUE,
        nobody = FALSE,
        request_url = query_result__opendap_dds_url,
        retry_failed = FALSE
    )
}
# }}}

# Dispatch exact URL checks by ESGF service and cache them independently so a
# generic HTTP response can never be reused as evidence of DAP availability.
# query_result__reach_service_urls {{{
query_result__reach_service_urls <- function(
    urls,
    service,
    timeout = 5,
    network_policy = NULL,
    concurrency = 1L,
    cache_seconds = 3600L,
    cache_failures_seconds = 0L,
    transport = NULL
) {
    if (!is.null(transport) && !is.null(transport$reach_service_urls)) {
        return(transport$reach_service_urls(
            urls,
            service = service,
            timeout = timeout,
            network_policy = network_policy,
            concurrency = concurrency,
            cache_seconds = cache_seconds,
            cache_failures_seconds = cache_failures_seconds
        ))
    }
    checkmate::assert_character(urls, any.missing = TRUE)
    checkmate::assert_string(service)
    query_result__reach_check(timeout, network_policy, concurrency)
    out <- data.table::data.table(
        url = urls,
        reachable = rep(NA, length(urls)),
        latency_ms = rep(NA_real_, length(urls)),
        error = rep(NA_character_, length(urls)),
        check_cached = rep(FALSE, length(urls))
    )
    if (!length(urls)) {
        return(out)
    }

    g <- collapse::GRP(urls, sort = FALSE)
    unique_urls <- g$groups[[1L]]
    pos_list <- collapse::gsplit(seq_along(urls), g, use.g.names = FALSE)
    pending <- character(length(unique_urls))
    n_pending <- 0L
    cache_level <- paste0("url:", toupper(service))

    reach_vec <- out$reachable
    lat_vec <- out$latency_ms
    err_vec <- out$error
    chk_cached_vec <- out$check_cached

    for (k in seq_along(unique_urls)) {
        url <- unique_urls[[k]]
        rows <- pos_list[[k]]
        if (is.na(url) || !nzchar(url) || !query_result__url_http(url)) {
            result <- query_result__reach_url(
                url,
                timeout = timeout,
                network_policy = network_policy
            )
            reach_vec[rows] <- as.logical(result$reachable)
            lat_vec[rows] <- as.numeric(result$latency_ms)
            err_vec[rows] <- as.character(result$error)
            next
        }
        cached <- query_result__reach_cache_get(
            cache_level,
            url,
            timeout = timeout,
            network_policy = network_policy,
            cache_seconds = cache_seconds,
            cache_failures_seconds = cache_failures_seconds
        )
        if (is.null(cached)) {
            n_pending <- n_pending + 1L
            pending[[n_pending]] <- url
            next
        }
        reach_vec[rows] <- as.logical(cached$reachable)
        lat_vec[rows] <- as.numeric(cached$latency_ms)
        err_vec[rows] <- as.character(cached$error)
        chk_cached_vec[rows] <- TRUE
    }

    if (n_pending > 0L) {
        pending <- pending[seq_len(n_pending)]
        checked <- if (identical(toupper(service), "OPENDAP")) {
            query_result__check_opendap_urls(
                pending,
                timeout = timeout,
                network_policy = network_policy,
                concurrency = concurrency
            )
        } else if (!is.null(transport) && !is.null(transport$reach_urls)) {
            transport$reach_urls(
                pending,
                mode = "http",
                timeout = timeout,
                network_policy = network_policy,
                check_concurrency = concurrency
            )
        } else {
            query_result__reach_urls(
                pending,
                mode = "http",
                timeout = timeout,
                network_policy = network_policy,
                check_concurrency = concurrency
            )
        }
        chk_names <- names(checked)
        hit_k <- collapse::fmatch(chk_names, unique_urls)
        for (j in seq_along(checked)) {
            url <- chk_names[[j]]
            result <- checked[[j]]
            result$check_url <- url
            query_result__reach_cache_set(
                cache_level,
                url,
                timeout = timeout,
                network_policy = network_policy,
                result = result,
                cache_seconds = cache_seconds,
                cache_failures_seconds = cache_failures_seconds
            )
            gk <- hit_k[[j]]
            if (!is.na(gk)) {
                rows <- pos_list[[gk]]
                reach_vec[rows] <- as.logical(result$reachable)
                lat_vec[rows] <- as.numeric(result$latency_ms)
                err_vec[rows] <- as.character(result$error)
                chk_cached_vec[rows] <- FALSE
            }
        }
    }

    data.table::set(out, j = "reachable", value = reach_vec)
    data.table::set(out, j = "latency_ms", value = lat_vec)
    data.table::set(out, j = "error", value = err_vec)
    data.table::set(out, j = "check_cached", value = chk_cached_vec)
    out[]
}
# }}}

# query_result__reach_nodes {{{
query_result__reach_nodes <- function(
    data_node,
    timeout = 5,
    network_policy = NULL,
    check_concurrency = 1L,
    cache_seconds = 3600L,
    cache_failures_seconds = 0L,
    transport = NULL
) {
    if (!is.null(transport) && !is.null(transport$reach_nodes)) {
        return(transport$reach_nodes(
            data_node,
            timeout = timeout,
            network_policy = network_policy,
            check_concurrency = check_concurrency,
            cache_seconds = cache_seconds,
            cache_failures_seconds = cache_failures_seconds
        ))
    }
    checkmate::assert_character(data_node, any.missing = TRUE)
    query_result__reach_check(timeout, network_policy, check_concurrency)
    checkmate::assert_count(cache_seconds, positive = FALSE)
    checkmate::assert_count(cache_failures_seconds, positive = FALSE)

    out <- data.table::data.table(
        data_node = data_node,
        reachable = rep(NA, length(data_node)),
        latency_ms = rep(NA_real_, length(data_node)),
        error = rep(NA_character_, length(data_node)),
        check_url = rep(NA_character_, length(data_node)),
        check_cached = rep(FALSE, length(data_node))
    )
    if (!length(data_node)) {
        return(out)
    }

    g_nodes <- collapse::GRP(data_node, sort = FALSE)
    unique_nodes <- g_nodes$groups[[1L]]
    node_pos_list <- collapse::gsplit(
        seq_along(data_node),
        g_nodes,
        use.g.names = FALSE
    )
    checks <- vector("list", length(unique_nodes))
    network_pos <- integer(length(unique_nodes))
    n_net <- 0L
    for (k in seq_along(unique_nodes)) {
        node <- unique_nodes[[k]]
        if (is.na(node) || !nzchar(node)) {
            check <- query_result__reach_missing("Missing data node.")
            check$check_url <- NA_character_
            check$check_cached <- FALSE
            checks[[k]] <- check
            next
        }
        cached <- query_result__reach_cache_get(
            "data_node",
            node,
            timeout = timeout,
            network_policy = network_policy,
            cache_seconds = cache_seconds,
            cache_failures_seconds = cache_failures_seconds
        )
        if (!is.null(cached)) {
            checks[[k]] <- cached
            next
        }

        n_net <- n_net + 1L
        network_pos[[n_net]] <- k
    }
    network_pos <- network_pos[seq_len(n_net)]

    if (length(network_pos)) {
        node_values <- unique_nodes[network_pos]
        node_urls <- lapply(node_values, query_result__node_urls)
        first_urls <- vapply(
            node_urls,
            function(urls) {
                if (length(urls)) urls[[1L]] else NA_character_
            },
            character(1L)
        )
        check_node_urls <- function(target_urls) {
            if (!is.null(transport) && !is.null(transport$reach_urls)) {
                transport$reach_urls(
                    target_urls,
                    mode = "node",
                    timeout = timeout,
                    network_policy = network_policy,
                    check_concurrency = check_concurrency
                )
            } else {
                query_result__reach_urls(
                    target_urls,
                    mode = "node",
                    timeout = timeout,
                    network_policy = network_policy,
                    check_concurrency = check_concurrency
                )
            }
        }
        first_checks <- check_node_urls(first_urls)

        normalize_node_check <- function(check, url) {
            if (is.null(check)) {
                check <- query_result__reach_missing(
                    "Unsupported data node URL scheme."
                )
                check$check_url <- url
            }
            check
        }
        format_node_error <- function(check, url) {
            err <- as.character(check$error)
            if (!length(err) || is.na(err[[1L]]) || !nzchar(err[[1L]])) {
                err <- "Data node check failed."
            }
            sprintf("%s: %s", url, err[[1L]])
        }

        second_pos <- integer()
        first_errors <- rep(NA_character_, length(network_pos))
        for (j in seq_along(network_pos)) {
            k <- network_pos[[j]]
            urls <- node_urls[[j]]
            if (!length(urls)) {
                check <- query_result__reach_missing("Missing data node.")
                check$check_url <- NA_character_
                check$check_cached <- FALSE
                checks[[k]] <- check
                next
            }

            check <- normalize_node_check(
                first_checks[[first_urls[[j]]]],
                first_urls[[j]]
            )
            if (isTRUE(check$reachable)) {
                check$check_cached <- FALSE
                checks[[k]] <- check
                next
            }

            first_errors[[j]] <- format_node_error(check, first_urls[[j]])
            if (length(urls) > 1L) {
                second_pos <- c(second_pos, j)
            } else {
                check$check_cached <- FALSE
                checks[[k]] <- check
            }
        }

        if (length(second_pos)) {
            second_urls <- vapply(
                node_urls[second_pos],
                `[[`,
                character(1L),
                2L
            )
            second_checks <- check_node_urls(second_urls)
            for (j in second_pos) {
                k <- network_pos[[j]]
                second_url <- node_urls[[j]][[2L]]
                check <- normalize_node_check(
                    second_checks[[second_url]],
                    second_url
                )
                if (!isTRUE(check$reachable)) {
                    check$error <- paste(
                        c(
                            first_errors[[j]],
                            format_node_error(check, second_url)
                        ),
                        collapse = " | "
                    )
                    check$check_url <- node_urls[[j]][[1L]]
                }
                check$check_cached <- FALSE
                checks[[k]] <- check
            }
        }

        for (k in network_pos) {
            query_result__reach_cache_set(
                "data_node",
                unique_nodes[[k]],
                timeout = timeout,
                network_policy = network_policy,
                result = checks[[k]],
                cache_seconds = cache_seconds,
                cache_failures_seconds = cache_failures_seconds
            )
        }
    }

    reach_vec <- out$reachable
    lat_vec <- out$latency_ms
    err_vec <- out$error
    chk_url_vec <- out$check_url
    chk_cached_vec <- out$check_cached
    for (k in seq_along(unique_nodes)) {
        check <- checks[[k]]
        rows <- node_pos_list[[k]]
        reach_vec[rows] <- as.logical(check$reachable)
        lat_vec[rows] <- as.numeric(check$latency_ms)
        err_vec[rows] <- as.character(check$error)
        chk_url_vec[rows] <- as.character(check$check_url)
        chk_cached_vec[rows] <- isTRUE(check$check_cached)
    }
    data.table::set(out, j = "reachable", value = reach_vec)
    data.table::set(out, j = "latency_ms", value = lat_vec)
    data.table::set(out, j = "error", value = err_vec)
    data.table::set(out, j = "check_url", value = chk_url_vec)
    data.table::set(out, j = "check_cached", value = chk_cached_vec)

    out[]
}
# }}}

# Normalize a URL-level reachability check table by populating default
# check_level, check_url, and check_cached columns when absent.
# query_result__reach_url_table {{{
query_result__reach_url_table <- function(checks, urls) {
    if (!"check_level" %in% names(checks)) {
        data.table::set(
            checks,
            j = "check_level",
            value = data.table::fifelse(
                !is.na(checks$url) &
                    nzchar(checks$url) &
                    query_result__url_local(checks$url),
                "local",
                "url"
            )
        )
    }
    if (!"check_url" %in% names(checks)) {
        data.table::set(checks, j = "check_url", value = checks$url)
    }
    if (!"check_cached" %in% names(checks)) {
        data.table::set(checks, j = "check_cached", value = FALSE)
    }
    checks[]
}
# }}}

# query_result__reach_targets {{{
query_result__reach_targets <- function(
    urls,
    data_node = NULL,
    service = "OPENDAP",
    level = c("data_node", "url"),
    timeout = 5,
    network_policy = NULL,
    check_concurrency = 1L,
    cache_seconds = 3600L,
    cache_failures_seconds = 0L,
    transport = NULL
) {
    level <- match.arg(level)
    checkmate::assert_character(urls, any.missing = TRUE)
    query_result__reach_check(timeout, network_policy, check_concurrency)
    n <- length(urls)
    if (is.null(data_node)) {
        data_node <- rep(NA_character_, n)
    }
    checkmate::assert_character(data_node, any.missing = TRUE, len = n)

    if (identical(level, "url")) {
        checks <- query_result__reach_service_urls(
            urls,
            service = service,
            timeout = timeout,
            network_policy = network_policy,
            concurrency = check_concurrency,
            cache_seconds = cache_seconds,
            cache_failures_seconds = cache_failures_seconds,
            transport = transport
        )
        return(query_result__reach_url_table(checks, urls))
    }

    out <- data.table::data.table(
        url = urls,
        reachable = rep(NA, n),
        latency_ms = rep(NA_real_, n),
        error = rep(NA_character_, n),
        check_level = rep("data_node", n),
        check_url = rep(NA_character_, n),
        check_cached = rep(FALSE, n)
    )
    if (!n) {
        return(out)
    }

    missing <- is.na(urls) | !nzchar(urls)
    if (any(missing)) {
        query_result__set_reach_rows(
            out,
            missing,
            query_result__reach_missing("Missing URL.")
        )
    }

    local <- !missing & query_result__url_local(urls)
    for (i in which(local)) {
        query_result__set_reach_rows(
            out,
            i,
            query_result__reach_local(urls[[i]]),
            list(
                check_level = "local",
                check_url = urls[[i]],
                check_cached = FALSE
            )
        )
    }

    remote <- !missing & !local & query_result__url_http(urls)
    unsupported <- !missing & !local & !remote
    if (any(unsupported)) {
        query_result__set_reach_rows(
            out,
            unsupported,
            query_result__reach_missing("Unsupported URL scheme."),
            list(check_url = urls[unsupported])
        )
    }

    if (any(remote)) {
        nodes <- data_node
        fallback <- is.na(nodes) | !nzchar(nodes)
        nodes[fallback] <- query_result__url_host(urls[fallback])
        node_checks <- query_result__reach_nodes(
            nodes[remote],
            timeout = timeout,
            network_policy = network_policy,
            check_concurrency = check_concurrency,
            cache_seconds = cache_seconds,
            cache_failures_seconds = cache_failures_seconds,
            transport = transport
        )
        query_result__set_reach_rows(
            out,
            which(remote),
            node_checks,
            list(
                check_url = node_checks$check_url,
                check_cached = node_checks$check_cached
            )
        )
    }

    out[]
}
# }}}

# query_result__latency_url {{{
query_result__latency_url <- function(url, timeout = 5, network_policy = NULL) {
    if (is.na(url) || !nzchar(url) || startsWith(url, "file://")) {
        return(list(latency = NA_real_, throughput = NA_real_))
    }
    res <- query_result__url_try(
        url,
        timeout = timeout,
        network_policy = network_policy,
        nobody = TRUE,
        failonerror = NULL
    )
    if (!isTRUE(res$ok)) {
        res <- query_result__url_try(
            url,
            timeout = timeout,
            network_policy = network_policy,
            nobody = FALSE,
            range = TRUE,
            failonerror = NULL
        )
    }
    list(
        latency = if (isTRUE(res$ok)) res$latency_ms / 1000 else NA_real_,
        throughput = NA_real_
    )
}
# }}}

# query_result__latency_urls {{{
query_result__latency_urls <- function(
    urls,
    timeout = 5,
    network_policy = NULL,
    check_concurrency = 1L,
    transport = NULL
) {
    urls <- unique(urls[!is.na(urls) & nzchar(urls)])
    urls <- urls[!startsWith(urls, "file://")]
    if (!is.null(transport) && !is.null(transport$latency_url)) {
        return(stats::setNames(
            lapply(urls, function(url) {
                transport$latency_url(
                    url,
                    timeout = timeout,
                    network_policy = network_policy
                )
            }),
            urls
        ))
    }
    query_result__run_url_checks(
        urls = urls,
        timeout = timeout,
        network_policy = network_policy,
        concurrency = check_concurrency,
        # Retain the existing latency check and its Range fallback.
        serial_check = function(url) {
            query_result__latency_url(
                url,
                timeout = timeout,
                network_policy = network_policy
            )
        },
        # Latency remains measured in seconds with an unavailable throughput.
        done_result = function(response, url, started_at) {
            list(
                latency = as.numeric(difftime(
                    Sys.time(),
                    started_at,
                    units = "secs"
                )),
                throughput = NA_real_
            )
        },
        clock = Sys.time
    )
}
# }}}

# query_result__latency_table {{{
query_result__latency_table <- function(
    urls,
    data_node = NULL,
    service = "HTTPServer",
    timeout = 5,
    network_policy = NULL,
    node_stats = NULL,
    node_policy = NULL,
    check_concurrency = 1L,
    check_cache_seconds = DATA_NODE_TELEMETRY_DEFAULTS$check_cache_seconds,
    transport = NULL
) {
    checkmate::assert_character(urls, any.missing = TRUE)
    checkmate::assert_count(check_concurrency, positive = TRUE)
    if (!is.null(check_cache_seconds)) {
        checkmate::assert_count(check_cache_seconds, positive = FALSE)
    }
    n <- length(urls)
    out <- data.table::data.table(
        url = urls,
        check_latency = rep(NA_real_, n),
        check_throughput = rep(NA_real_, n),
        check_cached = rep(FALSE, n)
    )
    if (!n) {
        return(out)
    }

    if (
        !is.null(data_node) &&
            !is.null(node_stats) &&
            !is.null(check_cache_seconds) &&
            check_cache_seconds > 0L
    ) {
        cached <- data_node_ranking__cached_check_metrics(
            data_node,
            node_stats = node_stats,
            service = service,
            check_cache_seconds = check_cache_seconds,
            node_policy = node_policy
        )
        use_cache <- which(cached$check_cached %in% TRUE)
        if (length(use_cache)) {
            data.table::set(
                out,
                i = use_cache,
                j = "check_latency",
                value = cached$check_latency[use_cache]
            )
            data.table::set(
                out,
                i = use_cache,
                j = "check_throughput",
                value = cached$check_throughput[use_cache]
            )
            data.table::set(
                out,
                i = use_cache,
                j = "check_cached",
                value = TRUE
            )
        }
    }

    uncached_idx <- collapse::whichv(
        !out$check_cached & !is.na(out$url) & nzchar(out$url),
        TRUE
    )
    if (length(uncached_idx)) {
        check_urls <- collapse::funique(out$url[uncached_idx], sort = FALSE)
        checks <- query_result__latency_urls(
            check_urls,
            timeout = timeout,
            network_policy = network_policy,
            check_concurrency = as.integer(check_concurrency),
            transport = transport
        )
        if (length(checks)) {
            g_u <- collapse::GRP(out$url[uncached_idx], sort = FALSE)
            pos_list <- collapse::gsplit(
                uncached_idx,
                g_u,
                use.g.names = FALSE
            )
            chk_names <- names(checks)
            hit_g <- collapse::fmatch(chk_names, g_u$groups[[1L]])
            lat_vec <- out$check_latency
            thr_vec <- out$check_throughput
            for (j in seq_along(checks)) {
                gk <- hit_g[[j]]
                if (is.na(gk)) {
                    next
                }
                chk <- checks[[j]]
                rows <- pos_list[[gk]]
                lat_vec[rows] <- as.numeric(chk$latency)
                thr_vec[rows] <- as.numeric(chk$throughput)
            }
            data.table::set(out, j = "check_latency", value = lat_vec)
            data.table::set(out, j = "check_throughput", value = thr_vec)
        }
    }
    out[]
}
# }}}

# Download planning and dataset opening {{{

# Rank source candidates and construct a download plan from a query result.
# query_result__download_plan {{{
query_result__download_plan <- function(
    result,
    service = "HTTPServer",
    check = FALSE,
    strategy = DATA_NODE_STRATEGIES,
    node_stats = NULL,
    network_policy = NULL,
    node_policy = NULL,
    check_concurrency = 1L,
    check_cache_seconds = DATA_NODE_TELEMETRY_DEFAULTS$check_cache_seconds
) {
    strategy <- data_node_ranking__strategy(strategy)
    checkmate::assert_string(service)
    checkmate::assert_flag(check)
    checkmate::assert_count(check_concurrency, positive = TRUE)
    checkmate::assert_count(check_cache_seconds, positive = FALSE)

    dt <- result$to_data_table()
    n <- nrow(dt)
    if (!n) {
        return(data.table::data.table())
    }
    state <- query_result__state(result)
    urls <- state$service_url(service, service)
    filename <- if ("filename" %in% result$fields) {
        result$filename
    } else {
        query_result__col(dt, "title")
    }
    plan <- data.table::data.table(
        logical_file_id = query_result__file_key(dt),
        record_index = seq_len(n),
        file_key = query_result__col(dt, "file_key"),
        esgf_id = query_result__col(dt, "id"),
        dataset_id = query_result__col(dt, "dataset_id"),
        filename = filename,
        subdir = NA_character_,
        checksum = query_result__col(dt, "checksum"),
        checksum_type = tolower(query_result__col(
            dt,
            "checksum_type",
            "sha256"
        )),
        size = suppressWarnings(as.numeric(query_result__col(
            dt,
            "size",
            NA_real_
        ))),
        url = urls,
        service = service,
        data_node = query_result__col(dt, "data_node"),
        priority = seq_len(n),
        check_latency = NA_real_,
        check_throughput = NA_real_,
        check_cached = FALSE
    )
    keep_idx <- collapse::whichv(!is.na(plan$url) & nzchar(plan$url), TRUE)
    if (!length(keep_idx)) {
        return(plan[0L])
    }
    if (length(keep_idx) < nrow(plan)) {
        plan <- data.table::as.data.table(data.table::copy(
            collapse::ss(plan, keep_idx, check = FALSE)
        ))
    }
    checks <- NULL
    if (check) {
        checks <- query_result__latency_table(
            plan$url,
            data_node = plan$data_node,
            service = service,
            network_policy = network_policy,
            node_stats = node_stats,
            node_policy = node_policy,
            check_concurrency = check_concurrency,
            check_cache_seconds = check_cache_seconds,
            transport = state$transport
        )
    }
    data_node_ranking__rank_download_candidates(
        plan,
        node_stats = node_stats,
        strategy = strategy,
        service = service,
        node_policy = node_policy,
        check_table = checks
    )
}
# }}}

# Resolve the shared downloader contract used by public download methods and
# HTTP fallback paths.
# query_result__resolve_downloader {{{
query_result__resolve_downloader <- function(
    downloader = NULL,
    store = NULL,
    message
) {
    if (!is.null(downloader)) {
        return(downloader)
    }
    if (!is.null(store)) {
        return(store$downloader())
    }

    cli::cli_abort(message)
}
# }}}

# Shared implementation for File and Aggregation result downloads. The public
# wrappers keep class-specific argument defaults and delegate the common work here.
# query_result__download {{{
query_result__download <- function(
    result,
    downloader = NULL,
    store = NULL,
    replica,
    service = "HTTPServer",
    check = TRUE,
    strategy = DATA_NODE_STRATEGIES,
    check_concurrency = NULL,
    check_cache_seconds = DATA_NODE_TELEMETRY_DEFAULTS$check_cache_seconds,
    session_label = NULL,
    run = TRUE,
    ...
) {
    strategy <- data_node_ranking__strategy(strategy)
    downloader <- query_result__resolve_downloader(
        downloader,
        store,
        "`download()` requires an explicit `store` or persistent `downloader`."
    )

    # Reuse downloader history and network settings so ranking stays consistent
    # with explicit calls to $download_plan().
    node_stats <- tryCatch(
        downloader$data_nodes(service = service),
        error = function(e) NULL
    )
    network_policy <- tryCatch(downloader$network_policy, error = function(e) {
        NULL
    })
    node_policy <- tryCatch(downloader$node_policy, error = function(e) NULL)
    if (is.null(check_concurrency)) {
        check_concurrency <- min(max(downloader$workers, 1L), 8L)
    }

    # Let each result class keep its own $download_plan() replica semantics.
    plan <- result$download_plan(
        replica = replica,
        service = service,
        check = check,
        strategy = strategy,
        node_stats = node_stats,
        network_policy = network_policy,
        node_policy = node_policy,
        check_concurrency = check_concurrency,
        check_cache_seconds = check_cache_seconds
    )
    tryCatch(
        downloader$record_checks(plan, checked = check),
        error = function(e) NULL
    )
    session_id <- downloader$enqueue(plan, session_label = session_label)
    if (isTRUE(run)) {
        downloader$run(session_id = session_id, ...)
    }

    session_id
}
# }}}

# Download missing or failed OPeNDAP records over HTTPServer as a recoverable
# fallback, repairing HTTP URLs only for the exact recovery subset.
# query_result__http_fallback {{{
query_result__http_fallback <- function(
    result,
    indices,
    downloader,
    session_label = NULL,
    progress = TRUE,
    missing_message = "HTTPServer download URLs are missing."
) {
    checkmate::assert_integerish(
        indices,
        lower = 1L,
        any.missing = FALSE,
        min.len = 1L
    )
    checkmate::assert_string(missing_message, min.chars = 1L)

    # HTTPServer is deliberately deferred during normal OPeNDAP resolution.
    # Check the exact recovery subset here and search compatible replicas only
    # for files that genuinely require a full download.
    selected <- result$slice(as.integer(indices))
    workers <- tryCatch(as.integer(downloader$workers), error = function(e) {
        1L
    })
    if (length(workers) != 1L || is.na(workers) || workers < 1L) {
        workers <- 1L
    }
    network_policy <- tryCatch(downloader$network_policy, error = function(e) {
        NULL
    })
    selected <- query_result__repair_urls(
        selected,
        service = "HTTPServer",
        check = list(
            level = "url",
            concurrency = min(workers, 8L),
            network_policy = network_policy,
            cache_failures_seconds = 1800L
        )
    )
    plan <- selected$download_plan(
        replica = "current",
        service = "HTTPServer",
        check = FALSE
    )
    if (!nrow(plan)) {
        cli::cli_abort(
            "HTTPServer download URLs are missing for one or more file records."
        )
    }

    selected_indices <- seq_along(indices)
    missing <- setdiff(selected_indices, unique(plan$record_index))
    if (length(missing)) {
        cli::cli_abort(c(
            missing_message,
            "x" = "Missing HTTPServer URL: {query_result__state(selected)$record_labels(missing)}"
        ))
    }

    session_id <- downloader$enqueue(plan, session_label = session_label)
    tasks <- downloader$run(session_id = session_id, progress = progress)
    failed <- tasks[
        !tasks[["status"]] %in% c("done", "skipped"),
        ,
        drop = FALSE
    ]
    if (nrow(failed)) {
        bullets <- c(
            "HTTP fallback download failed for {nrow(failed)} task(s). Inspect downloader$status(session_id = {.val {session_id}}) for details."
        )
        bad_url <- if ("url" %in% names(failed)) failed[["url"]][[1L]] else NULL
        detail <- if ("error" %in% names(failed)) {
            failed[["error"]][[1L]]
        } else {
            NULL
        }
        if (!is.null(bad_url) && !is.na(bad_url) && nzchar(bad_url)) {
            bullets <- c(bullets, "x" = "URL: {bad_url}")
        }
        if (!is.null(detail) && !is.na(detail) && nzchar(detail)) {
            bullets <- c(bullets, "x" = "Reason: {detail}")
        }
        cli::cli_abort(bullets)
    }

    plan_pos <- collapse::fmatch(selected_indices, plan$record_index)
    lfi <- plan$logical_file_id[plan_pos]
    task_pos <- rep(NA_integer_, length(lfi))
    ok_lfi <- !is.na(lfi)
    ok_tasks <- !is.na(tasks$logical_file_id)
    if (any(ok_lfi) && any(ok_tasks)) {
        t_idx <- collapse::whichv(ok_tasks, TRUE)
        task_pos[ok_lfi] <- t_idx[collapse::fmatch(
            lfi[ok_lfi],
            tasks$logical_file_id[t_idx]
        )]
    }
    paths <- tasks$target_path[task_pos]
    bad <- is.na(task_pos) | is.na(paths) | !nzchar(paths) | !file.exists(paths)
    if (any(bad)) {
        index <- selected_indices[[collapse::whichv(bad, TRUE)[[1L]]]]
        cli::cli_abort(
            "HTTP fallback completed but the downloaded file cannot be found for record {index}."
        )
    }
    unname(paths)
}
# }}}

# Shared OPeNDAP open and HTTP fallback implementation for File and Aggregation
# results. Class-specific wrappers provide labels and error messages.
# query_result__open_dataset {{{
query_result__open_dataset <- function(
    result,
    which = NULL,
    fallback = c("ask", "auto", "error"),
    store = NULL,
    downloader = NULL,
    progress = getOption("epwshiftr.ui.progress", interactive()),
    result_label = "File",
    empty_message,
    unavailable_message,
    http_missing_message
) {
    fallback <- match.arg(fallback)
    checkmate::assert_flag(progress)

    if (!result$count()) {
        cli::cli_abort(empty_message)
    }

    if (is.null(which)) {
        indices <- seq_len(result$count())
    } else if (is.character(which)) {
        checkmate::assert_character(
            which,
            any.missing = FALSE,
            min.len = 1L,
            unique = TRUE
        )
        checkmate::assert_subset(which, result$id, empty.ok = FALSE)
        indices <- match(which, result$id)
    } else {
        checkmate::assert_integerish(
            which,
            lower = 1L,
            upper = result$count(),
            any.missing = FALSE,
            min.len = 1L,
            unique = TRUE
        )
        indices <- as.integer(which)
    }

    # Pre-open OPeNDAP targets one by one so successful NetCDF handles can be
    # adopted by the final EsgDataset without reopening those URLs.
    urls <- result$url_opendap[indices]
    targets <- urls
    nc_handles <- vector("list", length(urls))
    opendap_errors <- vector("list", length(urls))
    failed <- rep(FALSE, length(urls))
    missing <- is.na(urls)

    # If any later validation or fallback step aborts, close handles that were
    # already opened during the preflight loop.
    close_preopened_handles <- function() {
        open_pos <- base::which(!vapply(nc_handles, is.null, logical(1L)))
        if (!length(open_pos)) {
            return(invisible(NULL))
        }

        dataset__close_handles(targets[open_pos], nc_handles[open_pos])
        nc_handles[open_pos] <<- vector("list", length(open_pos))
        invisible(NULL)
    }
    cleanup_preopened <- TRUE
    on.exit(
        if (isTRUE(cleanup_preopened)) {
            close_preopened_handles()
        },
        add = TRUE
    )

    # Close the progress bar explicitly so later fallback/download progress is
    # reported as a separate operation.
    progress_id <- dataset__progress_bar(
        progress,
        sprintf("Opening %s records", result_label),
        length(urls)
    )
    finish_opendap_progress <- function(ok) {
        if (!is.null(progress_id)) {
            dataset__progress_done(progress_id, ok)
            progress_id <<- NULL
        }
        invisible(NULL)
    }
    on.exit(finish_opendap_progress(FALSE), add = TRUE)

    for (j in seq_along(urls)) {
        if (missing[[j]]) {
            dataset__progress_update(progress_id, j)
            next
        }

        d <- NULL
        ok <- tryCatch(
            {
                d <- EsgDataset$new(urls[[j]])
                d$open(progress = FALSE)
                handles <- dataset__detach_handles(d)
                if (!length(handles) || is.null(handles[[1L]])) {
                    stop(
                        "Opened EsgDataset does not expose a transferable NetCDF handle.",
                        call. = FALSE
                    )
                }
                nc_handles[j] <- handles[1L]
                TRUE
            },
            error = function(e) {
                if (!is.null(d) && is.function(d$close)) {
                    d$close()
                }
                opendap_errors[[j]] <<- e
                FALSE
            }
        )
        failed[[j]] <- !ok
        dataset__progress_update(progress_id, j)
    }
    finish_opendap_progress(TRUE)

    result_state <- query_result__state(result)
    fallback_pos <- base::which(missing | failed)
    if (length(fallback_pos)) {
        missing_pos <- base::which(missing)
        failed_pos <- base::which(failed)
        if (length(missing_pos)) {
            cli::cli_alert_warning(
                "OPeNDAP URLs are missing for {result_state$record_labels(indices[missing_pos])}."
            )
        }
        if (length(failed_pos)) {
            cli::cli_alert_warning(
                "OPeNDAP connection failed for {result_state$record_labels(indices[failed_pos])}."
            )
        }

        opendap_error <- if (length(failed_pos)) {
            opendap_errors[[failed_pos[[1L]]]]
        } else {
            NULL
        }
        if (fallback == "error") {
            details <- c(
                if (length(missing_pos)) {
                    "x" <- "Missing OPeNDAP URL: {result_state$record_labels(indices[missing_pos])}"
                },
                if (length(failed_pos)) {
                    "x" <- "Failed OPeNDAP open: {result_state$record_labels(indices[failed_pos])}"
                }
            )
            cli::cli_abort(
                c(unavailable_message, details),
                parent = opendap_error
            )
        }

        if (fallback == "ask") {
            if (!interactive()) {
                cli::cli_abort(
                    "Cannot ask for fallback in a non-interactive session. Use fallback = 'auto' to download via HTTP."
                )
            } else {
                answer <- utils::menu(
                    choices = c(
                        sprintf(
                            "Download %d file(s) via HTTP",
                            length(fallback_pos)
                        ),
                        "Cancel"
                    ),
                    title = "OPeNDAP is not available. What would you like to do?"
                )
                if (answer != 1L) {
                    cli::cli_abort("Operation cancelled by user.")
                }
            }
        }

        download_urls <- result$url_download[indices[fallback_pos]]
        if (
            anyNA(download_urls) &&
                is.null(store) &&
                is.null(downloader)
        ) {
            http_missing_pos <- fallback_pos[is.na(download_urls)]
            cli::cli_abort(c(
                http_missing_message,
                "x" = "Missing HTTPServer URL: {result_state$record_labels(indices[http_missing_pos])}"
            ))
        }

        # Only require a downloader after HTTP fallback is known to be necessary.
        downloader <- query_result__resolve_downloader(
            downloader,
            store,
            "HTTP fallback requires an explicit `store` or `downloader` so downloaded files are recoverable."
        )
        cli::cli_alert_info(
            "Downloading {length(fallback_pos)} file(s) via HTTP as fallback..."
        )
        targets[fallback_pos] <- query_result__http_fallback(
            result,
            indices[fallback_pos],
            downloader,
            progress = progress,
            missing_message = http_missing_message
        )
    }

    # Reuse pre-opened handles for successful OPeNDAP records and open only the
    # fallback-downloaded targets that still need handles.
    ds <- EsgDataset$new(targets)
    dataset__adopt_handles(ds, nc_handles)
    if (!isTRUE(ds$is_open)) {
        ds$open(progress = FALSE)
    }
    dataset__set_context(
        ds,
        result_state$update_selection_context(indices)
    )
    cleanup_preopened <- FALSE
    ds
}
# }}}

# }}}

# vim: fdm=marker :
