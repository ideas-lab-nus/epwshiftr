#' @include state-primitives.R product-id.R schema.R
NULL

# Reproducible workflow Spec and Lock core API and shared helpers.
#
# Provides public export entry points `shift_spec()` and `shift_lock()`, S3
# printers, and internal canonicalization, environment capture, relative-path
# sanitization, secret-detection, and atomic JSON serialization helpers shared
# across future EPW and sibling native pipelines.

REPRO_SCHEMA_VERSION <- "1.0.0"
REPRO_SPEC_SCHEMA_URI <- "https://ideas-lab-nus.github.io/epwshiftr/schemas/spec-1.0.0.json"
REPRO_LOCK_SCHEMA_URI <- "https://ideas-lab-nus.github.io/epwshiftr/schemas/lock-1.0.0.json"

REPRO_ENVIRONMENT_DEPS <- c(
    "collapse",
    "RNetCDF",
    "duckdb",
    "data.table",
    "S7",
    "jsonlite",
    "checkmate",
    "curl",
    "mirai"
)

# Convert NULL, empty values, atomic vectors, or lists into an unnamed list so
# Draft 2020-12 JSON Schema validation and jsonlite auto_unbox = TRUE always
# treat the result as a JSON array (including length-0 and length-1 inputs).
# repro__json_array {{{
repro__json_array <- function(x) {
    if (is.null(x) || !length(x)) {
        return(list())
    }
    if (is.data.frame(x)) {
        if (!nrow(x)) {
            return(list())
        }
        return(lapply(seq_len(nrow(x)), function(i) {
            as.list(x[i, , drop = FALSE])
        }))
    }
    if (is.list(x)) {
        return(unname(x))
    }
    as.list(unname(x))
}
# }}}

# Convert NULL, empty inputs, or named vectors/lists into a named list so
# jsonlite and Draft 2020-12 JSON Schema validation treat the result as a JSON
# object (including empty `{}`).
# repro__json_object {{{
repro__json_object <- function(x = NULL) {
    if (is.null(x) || !length(x)) {
        return(stats::setNames(list(), character()))
    }
    if (!is.list(x) && !is.atomic(x)) {
        cli::cli_abort(
            "Cannot coerce object of class {.cls {class(x)}} to a JSON object."
        )
    }
    out <- as.list(unclass(x))
    nms <- names(out)
    if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
        cli::cli_abort("JSON object values must have non-empty names.")
    }
    out
}
# }}}

# Compute lowercase 64-character SHA-256 hex digest over recursively
# canonicalized JSON representation of `x`.
# repro__canonical_sha256 {{{
repro__canonical_sha256 <- function(x) {
    payload <- if (is.list(x)) unclass(x) else x
    tolower(state__checksum_bytes(
        charToRaw(product_id__canonical_json(payload)),
        algo = "sha256"
    ))
}
# }}}

# Compute lowercase 64-character SHA-256 hex digest of a file on disk.
# repro__sha256_file {{{
repro__sha256_file <- function(path) {
    tolower(state__checksum_file(path, algo = "sha256"))
}
# }}}

# Atomically write a Spec, Lock, or plain list as pretty-printed JSON via
# sibling temp file + rename.
# repro__write_json_atomic {{{
repro__write_json_atomic <- function(x, path, overwrite = FALSE) {
    checkmate::assert_string(path, min.chars = 1L)
    checkmate::assert_flag(overwrite)
    if (!isTRUE(overwrite) && file.exists(path)) {
        cli::cli_abort(
            "Output file already exists: {.path {path}}. Set {.arg overwrite = TRUE} to replace it."
        )
    }
    payload <- if (is.list(x)) unclass(x) else x
    state__write_json_atomic(
        payload,
        path = path,
        auto_unbox = TRUE,
        null = "null",
        na = "null",
        pretty = TRUE,
        digits = NA,
        error_message = sprintf("Could not publish JSON file: %s.", path)
    )
}
# }}}

# Format a timestamp (POSIXt or RFC 3339 / UTC character) as an RFC 3339 UTC
# string (`YYYY-MM-DDTHH:MM:SSZ`).
# repro__iso_utc {{{
repro__iso_utc <- function(x = Sys.time()) {
    if (is.null(x) || !length(x)) {
        return(NULL)
    }
    if (inherits(x, "POSIXt")) {
        val <- x[[1L]]
        return(
            if (is.na(val)) {
                NULL
            } else {
                format(val, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
            }
        )
    }
    if (!is.character(x)) {
        return(NULL)
    }
    val <- state__nonempty_chr1(x, default = NULL)
    if (is.null(val)) {
        return(NULL)
    }
    val <- trimws(val)
    if (
        grepl(
            "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}(\\.[0-9]+)?Z$",
            val
        )
    ) {
        return(val)
    }
    parsed <- strptime(
        sub("T", " ", val, fixed = TRUE),
        "%Y-%m-%d %H:%M:%OS",
        tz = "UTC"
    )
    if (is.na(parsed)) {
        NULL
    } else {
        format(parsed, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    }
}
# }}}

# Convert a scalar numeric value into a finite double (normalizing -0 to 0) or
# NULL.
# repro__num_or_null {{{
repro__num_or_null <- function(x) {
    if (is.null(x) || !length(x)) {
        return(NULL)
    }
    val <- suppressWarnings(as.numeric(x[[1L]]))
    if (!length(val) || is.na(val) || !is.finite(val)) {
        return(NULL)
    }
    if (val == 0) {
        val <- 0
    }
    val
}
# }}}

# Convert a scalar integer/byte-size numeric value into an exact integer (or
# integral double above 32-bit INT_MAX) satisfying an optional lower bound, or
# NULL.
# repro__int_or_null {{{
repro__int_or_null <- function(x, lower = NULL) {
    if (is.null(x) || !length(x)) {
        return(NULL)
    }
    val <- suppressWarnings(as.numeric(x[[1L]]))
    if (!length(val) || is.na(val) || !is.finite(val)) {
        return(NULL)
    }
    val <- trunc(val)
    if (!is.null(lower) && val < lower) {
        return(NULL)
    }
    if (abs(val) <= .Machine$integer.max) {
        as.integer(val)
    } else {
        val
    }
}
# }}}

# Convert a scalar logical value into TRUE, FALSE, or NULL.
# repro__bool_or_null {{{
repro__bool_or_null <- function(x) {
    if (is.null(x) || !length(x)) {
        return(NULL)
    }
    val <- suppressWarnings(as.logical(x[[1L]]))
    if (!length(val) || is.na(val)) {
        return(NULL)
    }
    isTRUE(val)
}
# }}}

# Validate and normalize a lowercase 64-character SHA-256 hex digest or return
# NULL.
# repro__sha256_or_null {{{
repro__sha256_or_null <- function(x) {
    val <- state__nonempty_chr1(x, default = NULL)
    if (is.null(val)) {
        return(NULL)
    }
    val <- tolower(trimws(val))
    if (grepl("^[0-9a-f]{64}$", val)) val else NULL
}
# }}}

# Convert a string vector or list into NULL or a non-empty unnamed JSON array
# of unique trimmed non-empty strings (optionally radix-sorted).
# repro__str_array_or_null {{{
repro__str_array_or_null <- function(x, sort = FALSE) {
    if (is.null(x) || !length(x)) {
        return(NULL)
    }
    vals <- collapse::na_rm(trimws(as.character(unlist(x, use.names = FALSE))))
    vals <- vals[nzchar(vals)]
    if (!length(vals)) {
        return(NULL)
    }
    vals <- collapse::funique(vals, sort = FALSE)
    if (isTRUE(sort)) {
        vals <- vals[order(vals, method = "radix")]
    }
    repro__json_array(vals)
}
# }}}

# Encode NULL, scalar string, string array, or deterministically key-sorted
# named string map matching spec.schema.json#/$defs/string_or_array_or_map.
# repro__str_or_array_or_map {{{
repro__str_or_array_or_map <- function(x) {
    if (is.null(x) || !length(x)) {
        return(NULL)
    }
    if ((is.list(x) || is.atomic(x)) && !is.null(names(x))) {
        nms <- names(x)
        vals <- lapply(
            as.list(unname(x)),
            function(v) state__nonempty_chr1(v, default = NULL)
        )
        keep <- !is.na(nms) & nzchar(nms) & !vapply(vals, is.null, logical(1L))
        if (!any(keep)) {
            return(NULL)
        }
        out <- vals[keep]
        names(out) <- nms[keep]
        return(out[order(names(out), method = "radix")])
    }
    vals <- collapse::na_rm(trimws(as.character(unlist(x, use.names = FALSE))))
    vals <- collapse::funique(vals[nzchar(vals)], sort = FALSE)
    if (!length(vals)) {
        return(NULL)
    }
    if (length(vals) == 1L) {
        return(vals[[1L]])
    }
    repro__json_array(vals)
}
# }}}

# Normalize a period table (`period`, `year`), named year map, or year vector
# into canonical spec.schema.json#/$defs/periods_spec (deterministically
# key-sorted for maps, sorted unique integer arrays for years).
# repro__periods_to_spec {{{
repro__periods_to_spec <- function(periods, years = NULL) {
    normalize_one <- function(obj) {
        if (is.null(obj) || !length(obj)) {
            return(NULL)
        }
        if (is.data.frame(obj)) {
            if (!nrow(obj) || !all(c("period", "year") %in% names(obj))) {
                return(NULL)
            }
            obj <- split(as.integer(obj$year), as.character(obj$period))
        }
        if (is.list(obj) && !is.null(names(obj))) {
            nms <- names(obj)
            valid_nm <- !is.na(nms) & nzchar(nms)
            if (!any(valid_nm)) {
                return(NULL)
            }
            nms <- nms[valid_nm]
            nms <- nms[order(nms, method = "radix")]
            out <- stats::setNames(vector("list", length(nms)), nms)
            keep <- logical(length(nms))
            for (i in seq_along(nms)) {
                yrs <- product_id__canonical_years(obj[[nms[[i]]]])
                if (!is.null(yrs) && length(yrs)) {
                    out[[i]] <- repro__json_array(as.integer(yrs))
                    keep[[i]] <- TRUE
                }
            }
            out <- out[keep]
            return(if (length(out)) out else NULL)
        }
        yrs <- product_id__canonical_years(obj)
        if (!is.null(yrs) && length(yrs)) {
            return(repro__json_array(as.integer(yrs)))
        }
        NULL
    }

    res <- normalize_one(periods)
    if (!is.null(res)) {
        return(res)
    }
    normalize_one(years)
}
# }}}

# Capture installed source commit from package DESCRIPTION metadata without
# ever shelling out to git.
# repro__source_commit {{{
repro__source_commit <- function() {
    desc <- tryCatch(
        utils::packageDescription("epwshiftr"),
        error = function(e) NULL
    )
    if (!is.list(desc)) {
        return(NULL)
    }
    for (field in c("RemoteSha", "GithubSHA1", "GitCommit")) {
        val <- state__nonempty_chr1(desc[[field]], default = NULL)
        if (!is.null(val)) {
            return(trimws(val))
        }
    }
    NULL
}
# }}}

# Capture or restore software environment metadata conforming to
# lock.schema.json#/$defs/environment.
# repro__environment {{{
repro__environment <- function(saved_json = NULL) {
    live <- function() {
        deps <- lapply(REPRO_ENVIRONMENT_DEPS, function(pkg) {
            tryCatch(
                as.character(utils::packageVersion(pkg)),
                error = function(e) NULL
            )
        })
        names(deps) <- REPRO_ENVIRONMENT_DEPS
        list(
            epwshiftr_version = as.character(utils::packageVersion(
                "epwshiftr"
            )),
            source_commit = repro__source_commit(),
            r_version = as.character(getRversion()),
            platform = state__nonempty_chr1(
                R.version$platform,
                default = "unknown"
            ),
            os = state__nonempty_chr1(R.version$os, default = "unknown"),
            arch = state__nonempty_chr1(R.version$arch, default = "unknown"),
            dependencies = deps
        )
    }

    parsed <- NULL
    if (!is.null(saved_json)) {
        if (is.character(saved_json)) {
            txt <- state__nonempty_chr1(saved_json, default = NULL)
            if (!is.null(txt)) {
                parsed <- tryCatch(
                    jsonlite::fromJSON(txt, simplifyVector = FALSE),
                    error = function(e) NULL
                )
            }
        } else if (is.list(saved_json)) {
            parsed <- unclass(saved_json)
        }
    }

    if (!is.list(parsed) || !length(parsed)) {
        return(live())
    }

    fallback <- live()
    deps_raw <- parsed$dependencies
    if (is.list(deps_raw) && !is.null(names(deps_raw))) {
        deps <- lapply(deps_raw, function(v) {
            state__nonempty_chr1(v, default = NULL)
        })
        names(deps) <- names(deps_raw)
    } else {
        deps <- fallback$dependencies
    }

    list(
        epwshiftr_version = state__coalesce(
            state__nonempty_chr1(parsed$epwshiftr_version, default = NULL),
            fallback$epwshiftr_version
        ),
        source_commit = if ("source_commit" %in% names(parsed)) {
            state__nonempty_chr1(parsed$source_commit, default = NULL)
        } else {
            fallback$source_commit
        },
        r_version = state__coalesce(
            state__nonempty_chr1(parsed$r_version, default = NULL),
            fallback$r_version
        ),
        platform = state__coalesce(
            state__nonempty_chr1(parsed$platform, default = NULL),
            fallback$platform
        ),
        os = state__coalesce(
            state__nonempty_chr1(parsed$os, default = NULL),
            fallback$os
        ),
        arch = state__coalesce(
            state__nonempty_chr1(parsed$arch, default = NULL),
            fallback$arch
        ),
        dependencies = repro__json_object(deps)
    )
}
# }}}

# Convert a file path into a forward-slash relative path hint strictly
# satisfying `rel_path` in spec.schema.json and lock.schema.json (never
# starting with `/`, `\`, or a Windows drive letter). Tries `base_dir` then
# optional `fallback_base_dir` with a single normalization pass on `path`,
# preserves clean relative paths without `..`, and falls back to
# `basename(path)` for absolute or `..`-escaping paths outside all roots.
# repro__rel_path_hint {{{
repro__rel_path_hint <- function(
    path,
    base_dir = NULL,
    fallback_base_dir = NULL
) {
    val <- state__nonempty_chr1(path, default = NULL)
    if (is.null(val)) {
        return(NULL)
    }
    clean <- gsub("\\\\", "/", trimws(val))
    clean <- sub("/+$", "", clean)
    if (!nzchar(clean)) {
        return(NULL)
    }

    base <- state__nonempty_chr1(base_dir, default = NULL)
    fallback <- state__nonempty_chr1(fallback_base_dir, default = NULL)
    strip_from <- function(norm_p, root) {
        if (is.null(root)) {
            return(NULL)
        }
        norm_r <- sub("/+$", "", store_normalize_path(root))
        prefix <- paste0(norm_r, "/")
        if (
            nzchar(norm_r) &&
                nchar(norm_p) > nchar(prefix) &&
                identical(substr(norm_p, 1L, nchar(prefix)), prefix)
        ) {
            return(substr(norm_p, nchar(prefix) + 1L, nchar(norm_p)))
        }
        NULL
    }

    hint <- NULL
    if (!is.null(base) || !is.null(fallback)) {
        norm_path <- sub("/+$", "", store_normalize_path(clean))
        hint <- strip_from(norm_path, base)
        if (is.null(hint)) {
            hint <- strip_from(norm_path, fallback)
        }
        if (is.null(hint)) {
            hint <- if (
                !store_is_abs_path(clean) && !grepl("(^|/)\\.\\.(/|$)", clean)
            ) {
                clean
            } else {
                basename(clean)
            }
        }
    } else if (store_is_abs_path(clean)) {
        hint <- basename(clean)
    } else {
        hint <- clean
    }

    hint <- gsub("\\\\", "/", hint)
    while (startsWith(hint, "./")) {
        hint <- substr(hint, 3L, nchar(hint))
    }
    hint <- sub("^/+", "", hint)
    hint <- sub("/+$", "", hint)

    if (!nzchar(hint) || identical(hint, ".") || store_is_abs_path(hint)) {
        hint <- basename(clean)
        hint <- gsub("\\\\", "/", hint)
        hint <- sub("^/+", "", hint)
    }
    if (!nzchar(hint) || identical(hint, ".") || store_is_abs_path(hint)) {
        return(NULL)
    }
    hint
}
# }}}

# Recursively inspect list keys and string values for API keys, CDS tokens,
# passwords, Authorization/Bearer headers, or embedded URL credentials,
# aborting loudly without echoing the secret value.
# repro__assert_no_secrets {{{
repro__assert_no_secrets <- function(x, context = "payload") {
    checkmate::assert_string(context, min.chars = 1L)

    key_pattern <- paste0(
        "(^|[^a-z0-9])(",
        "api_?key|cds_?key|cds_?api_?key|cds_?token|",
        "access_?token|refresh_?token|auth_?token|bearer_?token|token|",
        "secret|client_?secret|password|passwd|credential|credentials|",
        "private_?key|authorization|cdsapirc",
        ")($|[^a-z0-9])"
    )
    value_patterns <- list(
        cds_uid_uuid = "(?<![0-9A-Za-z./_-])[0-9]{3,10}:[0-9a-fA-F]{8}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{4}-[0-9a-fA-F]{12}",
        bearer_header = "(?i)(^|\\s)(bearer|basic)\\s+[A-Za-z0-9._~+/=-]{8,}",
        auth_header = "(?i)(^|[\\r\\n\\s])authorization\\s*[:=]\\s*\\S+",
        url_credentials = "https?://[^/\\s:@]+:[^/\\s@]+@",
        query_secret = "(?i)[?&](api_?key|cds_?key|token|access_?token|secret|password|passwd)=[^&\\s]+",
        inline_secret = "(?i)(^|[\\r\\n;\\s])(cds_?api_?key|cds_?key|api_?key|access_?token|password|passwd)\\s*[:=]\\s*[^\\s,;]{4,}",
        private_key_block = "-----BEGIN [A-Z ]*PRIVATE KEY-----",
        provider_token = "(ghp_[A-Za-z0-9]{20,}|AKIA[0-9A-Z]{16})"
    )

    check_node <- function(node, path) {
        if (is.null(node)) {
            return(invisible(NULL))
        }
        if (is.list(node)) {
            raw_node <- unclass(node)
            nms <- names(raw_node)
            if (!is.null(nms)) {
                for (i in seq_along(raw_node)) {
                    nm <- nms[[i]]
                    child_path <- if (!is.na(nm) && nzchar(nm)) {
                        paste0(path, "$", nm)
                    } else {
                        paste0(path, "[[", i, "]]")
                    }
                    if (
                        !is.na(nm) &&
                            nzchar(nm) &&
                            grepl(key_pattern, tolower(nm), perl = TRUE)
                    ) {
                        cli::cli_abort(
                            "Potential credential or secret key detected in {context} at {.field {child_path}}. Credentials must never be serialized into Spec or Lock files."
                        )
                    }
                    check_node(raw_node[[i]], child_path)
                }
            } else {
                for (i in seq_along(raw_node)) {
                    check_node(raw_node[[i]], paste0(path, "[[", i, "]]"))
                }
            }
            return(invisible(NULL))
        }
        if (is.character(node)) {
            vals <- node[!is.na(node) & nzchar(node)]
            if (!length(vals)) {
                return(invisible(NULL))
            }
            for (kind in names(value_patterns)) {
                pat <- value_patterns[[kind]]
                if (any(grepl(pat, vals, perl = TRUE))) {
                    cli::cli_abort(
                        "Potential credential or secret value ({kind}) detected in {context} at {.field {path}}. Credentials must never be serialized into Spec or Lock files."
                    )
                }
            }
        }
        invisible(NULL)
    }

    check_node(x, context)
    invisible(TRUE)
}
# }}}

# Normalize optional non-executable external reference metadata into NULL or
# an unnamed list of `external_reference` objects.
# repro__normalize_external_refs {{{
repro__normalize_external_refs <- function(external_references = NULL) {
    if (is.null(external_references)) {
        return(NULL)
    }

    if (is.data.frame(external_references)) {
        if (!nrow(external_references)) {
            return(list())
        }
        items <- lapply(seq_len(nrow(external_references)), function(i) {
            as.list(external_references[i, , drop = FALSE])
        })
    } else if (is.list(external_references)) {
        if (!length(external_references)) {
            return(list())
        }
        if (
            !is.null(names(external_references)) &&
                all(c("id", "kind") %in% names(external_references))
        ) {
            items <- list(unclass(external_references))
        } else {
            items <- unname(external_references)
        }
    } else {
        cli::cli_abort(
            "{.arg external_references} must be NULL, a data.frame, or a list of reference objects."
        )
    }

    known_str <- c(
        "id",
        "kind",
        "title",
        "uri",
        "version",
        "sha256",
        "description"
    )
    lapply(items, function(item) {
        if (!is.list(item) || is.null(names(item))) {
            cli::cli_abort(
                "Each entry in {.arg external_references} must be a named list."
            )
        }
        out <- unclass(item)
        for (k in intersect(names(out), known_str)) {
            val <- state__nonempty_chr1(out[[k]], default = NULL)
            if (identical(k, "sha256") && !is.null(val)) {
                val <- tolower(val)
            }
            out[[k]] <- val
        }
        if ("metadata" %in% names(out)) {
            out$metadata <- if (is.null(out$metadata)) {
                NULL
            } else {
                repro__json_object(out$metadata)
            }
        }
        out
    })
}
# }}}

# Map persisted DuckDB/writer QA fields into lock.schema.json#/$defs/output_qa.
# Maps "ok" -> "pass", "warning" -> "warn", and failed/unreadback -> "fail".
# repro__qa_to_lock {{{
repro__qa_to_lock <- function(
    qa_status,
    readback_verified = TRUE,
    warning_count = 0L,
    abnormal_replaced = 0L,
    physical_issues = 0L,
    qa_json = NULL
) {
    rb <- isTRUE(readback_verified)
    raw_status <- tolower(state__nonempty_chr1(qa_status, default = ""))

    wc <- repro__int_or_null(warning_count, lower = 0L)
    ar <- repro__int_or_null(abnormal_replaced, lower = 0L)
    pi <- repro__int_or_null(physical_issues, lower = 0L)

    status <- if (!rb) {
        "fail"
    } else if (raw_status %in% c("ok", "pass", "passed")) {
        "pass"
    } else if (raw_status %in% c("warning", "warn", "warnings")) {
        "warn"
    } else if (raw_status %in% c("fail", "failed", "error", "invalid")) {
        "fail"
    } else if (
        (!is.null(wc) && wc > 0L) ||
            (!is.null(ar) && ar > 0L) ||
            (!is.null(pi) && pi > 0L)
    ) {
        "warn"
    } else {
        "pass"
    }

    summary_obj <- NULL
    if (!is.null(qa_json)) {
        if (is.character(qa_json)) {
            txt <- state__nonempty_chr1(qa_json, default = NULL)
            if (!is.null(txt)) {
                parsed <- tryCatch(
                    jsonlite::fromJSON(txt, simplifyVector = FALSE),
                    error = function(e) NULL
                )
                if (is.list(parsed) && !is.null(names(parsed))) {
                    summary_obj <- parsed
                }
            }
        } else if (is.list(qa_json) && !is.null(names(qa_json))) {
            summary_obj <- unclass(qa_json)
        }
    }

    list(
        status = status,
        readback_verified = rb,
        warning_count = wc,
        abnormal_replaced = ar,
        physical_issues = pi,
        summary = summary_obj
    )
}
# }}}

# Map a raw access_method string or URL into lock.schema.json#/$defs/cmip6_replica
# protocol enum (`opendap`, `http`, `local`, `subset_blocks`, `unknown`).
# repro__normalize_protocol {{{
repro__normalize_protocol <- function(access_method = NULL, url = NULL) {
    am <- tolower(state__nonempty_chr1(access_method, default = ""))
    if (grepl("opendap|dap", am)) {
        return("opendap")
    }
    if (grepl("http", am)) {
        return("http")
    }
    if (grepl("subset", am)) {
        return("subset_blocks")
    }
    if (grepl("local", am)) {
        return("local")
    }
    u <- state__nonempty_chr1(url, default = "")
    if (grepl("^https?://", u, ignore.case = TRUE)) {
        if (grepl("dodsC|opendap", u, ignore.case = TRUE)) {
            return("opendap")
        }
        return("http")
    }
    if (nzchar(u)) {
        return("local")
    }
    "unknown"
}
# }}}

# Keep only remote http(s) URLs in cmip6_replica$url so local filesystem paths
# never leak into lock.json.
# repro__remote_url_or_null {{{
repro__remote_url_or_null <- function(url) {
    u <- state__nonempty_chr1(url, default = NULL)
    if (is.null(u)) {
        return(NULL)
    }
    u <- trimws(u)
    if (grepl("^https?://", u, ignore.case = TRUE)) u else NULL
}
# }}}

# Sanitize a CMIP6 replica data_node string so absolute filesystem paths or
# file:// URIs never leak into lock.json; derives host from remote URL when
# absent.
# repro__sanitize_replica_node {{{
repro__sanitize_replica_node <- function(data_node = NULL, url = NULL) {
    dn <- state__nonempty_chr1(data_node, default = NULL)
    remote_u <- repro__remote_url_or_null(url)
    host_u <- if (!is.null(remote_u)) {
        h <- tryCatch(
            query_result__url_host(remote_u),
            error = function(e) NA_character_
        )
        state__nonempty_chr1(h, default = NULL)
    } else {
        NULL
    }
    if (!is.null(dn)) {
        clean_dn <- gsub("\\\\", "/", trimws(dn))
        if (
            store_is_abs_path(clean_dn) ||
                grepl("^file:", clean_dn, ignore.case = TRUE)
        ) {
            return(state__coalesce(host_u, "local"))
        }
        return(trimws(dn))
    }
    host_u
}
# }}}

# Canonical CMIP6 replica candidate & `used_replica` builder shared across
# `future_epw` (including `subset_blocks`) and `extract_cmip6` (both
# `subset_blocks` and staged `extraction_plan` modes).
#
# Looks up sibling replicas in `esg_file` by `file_key`, `tracking_id`, and
# `master_id`, merges OPeNDAP `subset_candidates`, `subset_verified_replicas`,
# and `subset_blocks` when present, identifies the actual `used_replica` from
# `lineage_map` (`artifact$metadata_json$source_lineage`) or `subset_blocks`
# (never blindly marking `replicas[[1L]]` as used when lineage points elsewhere
# or multiple replicas are ambiguous), and strips any absolute filesystem paths
# from `data_node` and `url`.
#
# Returns a named list keyed by each row's `file_key` (or `source_key` when
# `file_key` is absent), with elements:
#   list(access_candidates = <json_array>, used_replica = <replica_or_null>)
# repro__build_cmip6_replicas {{{
repro__build_cmip6_replicas <- function(
    con,
    file_rows,
    lineage_map = NULL,
    subset_candidates_dt = NULL,
    subset_blocks_dt = NULL,
    subset_verified_dt = NULL
) {
    if (is.null(file_rows) || !is.data.frame(file_rows) || !nrow(file_rows)) {
        return(stats::setNames(list(), character()))
    }
    dt <- data.table::as.data.table(file_rows)
    dt_nms <- names(dt)
    key_col <- if ("file_key" %in% dt_nms) {
        "file_key"
    } else if ("source_key" %in% dt_nms) {
        "source_key"
    } else {
        cli::cli_abort(
            "{.arg file_rows} must contain a {.field file_key} or {.field source_key} column."
        )
    }

    n_files <- nrow(dt)
    row_keys <- as.character(dt[[key_col]])
    source_keys <- if ("source_key" %in% dt_nms) {
        as.character(dt$source_key)
    } else {
        row_keys
    }
    missing_sk <- is.na(source_keys) | !nzchar(source_keys)
    if (any(missing_sk)) {
        source_keys[missing_sk] <- row_keys[missing_sk]
    }

    nonempty_vec <- function(x) {
        vals <- collapse::na_rm(trimws(as.character(x)))
        collapse::funique(vals[nzchar(vals)], sort = FALSE)
    }

    col1_chr <- function(tbl, col) {
        if (col %in% names(tbl)) {
            state__nonempty_chr1(tbl[[col]][[1L]], default = NULL)
        } else {
            NULL
        }
    }

    col1_lgl <- function(tbl, col) {
        if (col %in% names(tbl)) {
            repro__bool_or_null(tbl[[col]][[1L]])
        } else {
            NULL
        }
    }

    esg_all <- data.table::data.table()
    tables <- if (!is.null(con)) {
        tryCatch(ddb_list_tables(con), error = function(e) character())
    } else {
        character()
    }

    if (!is.null(con) && "esg_file" %in% tables) {
        fkeys <- nonempty_vec(row_keys)
        tids <- if ("tracking_id" %in% dt_nms) {
            nonempty_vec(dt$tracking_id)
        } else {
            character()
        }
        mids_raw <- character()
        if ("master_id" %in% dt_nms) {
            mids_raw <- c(mids_raw, nonempty_vec(dt$master_id))
        }
        if ("logical_id" %in% dt_nms) {
            mids_raw <- c(mids_raw, nonempty_vec(dt$logical_id))
        }
        mids <- collapse::funique(mids_raw, sort = FALSE)

        esg_parts <- vector("list", 3L)
        n_esg_parts <- 0L
        if (length(fkeys)) {
            n_esg_parts <- n_esg_parts + 1L
            esg_parts[[n_esg_parts]] <- store_catalog__read_in(
                con,
                "esg_file",
                "file_key",
                fkeys
            )
        }
        if (length(tids)) {
            n_esg_parts <- n_esg_parts + 1L
            esg_parts[[n_esg_parts]] <- store_catalog__read_in(
                con,
                "esg_file",
                "tracking_id",
                tids
            )
        }
        if (length(mids)) {
            n_esg_parts <- n_esg_parts + 1L
            esg_parts[[n_esg_parts]] <- store_catalog__read_in(
                con,
                "esg_file",
                "master_id",
                mids
            )
        }
        if (n_esg_parts > 0L) {
            esg_all <- data.table::rbindlist(
                esg_parts[seq_len(n_esg_parts)],
                use.names = TRUE,
                fill = TRUE
            )
            if (nrow(esg_all) && "file_key" %in% names(esg_all)) {
                esg_all <- unique(esg_all, by = "file_key")
            } else if (nrow(esg_all)) {
                esg_all <- unique(esg_all)
            }
        }
    }

    all_sk <- nonempty_vec(c(source_keys, row_keys))
    if (
        is.null(subset_candidates_dt) &&
            !is.null(con) &&
            "subset_candidates" %in% tables &&
            length(all_sk)
    ) {
        subset_candidates_dt <- store_catalog__read_in(
            con,
            "subset_candidates",
            "source_key",
            all_sk
        )
    }
    if (
        is.null(subset_blocks_dt) &&
            !is.null(con) &&
            "subset_blocks" %in% tables &&
            length(all_sk)
    ) {
        subset_blocks_dt <- store_catalog__read_in(
            con,
            "subset_blocks",
            "source_key",
            all_sk
        )
    }
    if (
        is.null(subset_verified_dt) &&
            !is.null(con) &&
            "subset_verified_replicas" %in% tables &&
            length(all_sk)
    ) {
        subset_verified_dt <- store_catalog__read_in(
            con,
            "subset_verified_replicas",
            "source_key",
            all_sk
        )
    }

    as_dt_or_empty <- function(x) {
        if (is.data.frame(x) && nrow(x)) {
            data.table::as.data.table(x)
        } else {
            data.table::data.table()
        }
    }
    cand_dt <- as_dt_or_empty(subset_candidates_dt)
    blocks_dt <- as_dt_or_empty(subset_blocks_dt)
    verified_dt <- as_dt_or_empty(subset_verified_dt)

    out <- stats::setNames(vector("list", n_files), row_keys)

    for (i in seq_len(n_files)) {
        row <- dt[i]
        fk <- row_keys[[i]]
        sk_i <- source_keys[[i]]
        tid <- col1_chr(row, "tracking_id")
        mid <- state__coalesce(
            col1_chr(row, "master_id"),
            col1_chr(row, "logical_id")
        )
        ver <- col1_chr(row, "version")
        fnm <- col1_chr(row, "filename")

        # Sibling file rows from esg_file matching this climate file identity.
        replica_rows <- row
        if (nrow(esg_all)) {
            esg_nms <- names(esg_all)
            match_idx <- rep(FALSE, nrow(esg_all))
            if (!is.na(fk) && nzchar(fk) && "file_key" %in% esg_nms) {
                match_idx <- match_idx |
                    (as.character(esg_all$file_key) %in% fk)
            }
            if (!is.null(tid) && "tracking_id" %in% esg_nms) {
                match_idx <- match_idx |
                    (as.character(esg_all$tracking_id) %in% tid)
            }
            if (
                !is.null(mid) &&
                    !is.null(fnm) &&
                    all(c("master_id", "filename") %in% esg_nms)
            ) {
                same_mf <- (as.character(esg_all$master_id) %in% mid) &
                    (as.character(esg_all$filename) %in% fnm)
                if (!is.null(ver) && "version" %in% esg_nms) {
                    same_mf <- same_mf &
                        (as.character(esg_all$version) %in% ver)
                }
                match_idx <- match_idx | same_mf
            }
            if (any(match_idx)) {
                combined <- data.table::rbindlist(
                    list(row, esg_all[match_idx]),
                    use.names = TRUE,
                    fill = TRUE
                )
                replica_rows <- if ("file_key" %in% names(combined)) {
                    unique(combined, by = "file_key")
                } else {
                    unique(combined)
                }
            }
        }

        sk_match_set <- nonempty_vec(c(sk_i, fk))
        ca_rows <- if (nrow(cand_dt) && "source_key" %in% names(cand_dt)) {
            cand_dt[as.character(cand_dt$source_key) %in% sk_match_set]
        } else {
            data.table::data.table()
        }
        if (nrow(ca_rows) && "priority" %in% names(ca_rows)) {
            ca_rows <- ca_rows[order(ca_rows$priority, na.last = TRUE)]
        }
        b_rows <- if (nrow(blocks_dt) && "source_key" %in% names(blocks_dt)) {
            blocks_dt[as.character(blocks_dt$source_key) %in% sk_match_set]
        } else {
            data.table::data.table()
        }
        v_rows <- if (
            nrow(verified_dt) && "source_key" %in% names(verified_dt)
        ) {
            verified_dt[as.character(verified_dt$source_key) %in% sk_match_set]
        } else {
            data.table::data.table()
        }

        # Resolve observed usage evidence from source_lineage and/or subset_blocks.
        lin <- if (is.list(lineage_map)) {
            state__coalesce(lineage_map[[fk]], lineage_map[[sk_i]])
        } else {
            NULL
        }
        used_proto <- if (is.list(lin)) {
            repro__normalize_protocol(lin$access_method, lin$target)
        } else {
            NULL
        }
        used_url_raw <- if (is.list(lin)) {
            state__coalesce(
                if (is.list(lin$receipt)) lin$receipt$url else NULL,
                lin$target
            )
        } else {
            NULL
        }
        used_url <- repro__remote_url_or_null(used_url_raw)
        used_node <- if (is.list(lin)) {
            repro__sanitize_replica_node(lin$data_node, url = used_url)
        } else {
            NULL
        }

        block_urls_raw <- if (nrow(b_rows) && "url" %in% names(b_rows)) {
            nonempty_vec(b_rows$url)
        } else {
            character()
        }
        block_remote_urls <- block_urls_raw[grepl(
            "^https?://",
            block_urls_raw,
            ignore.case = TRUE
        )]
        acq_method <- col1_chr(row, "acquisition_method")
        if (is.null(used_proto) && nrow(b_rows)) {
            b_u0 <- col1_chr(b_rows, "url")
            used_url <- repro__remote_url_or_null(b_u0)
            used_proto <- if (identical(acq_method, "http")) {
                if (!is.null(used_url)) "http" else "local"
            } else if (!is.null(used_url)) {
                repro__normalize_protocol(NULL, used_url)
            } else {
                "local"
            }
            used_node <- repro__sanitize_replica_node(
                col1_chr(b_rows, "data_node"),
                url = used_url
            )
        }

        has_evidence <- !is.null(used_proto) || length(block_urls_raw) > 0L

        match_used <- function(proto, url, node) {
            if (!has_evidence) {
                return(NULL)
            }
            if (proto %in% c("opendap", "http")) {
                if (!is.null(url) && url %in% block_remote_urls) {
                    return(TRUE)
                }
                if (identical(used_proto, proto)) {
                    if (!is.null(used_url)) {
                        return(identical(url, used_url))
                    }
                    if (!is.null(used_node) && !is.null(node)) {
                        return(identical(node, used_node))
                    }
                    return(TRUE)
                }
                return(FALSE)
            }
            identical(used_proto, proto)
        }

        # Preallocate candidate buffer (zero c() growth inside loops).
        max_cand <- 3L *
            nrow(replica_rows) +
            nrow(ca_rows) +
            nrow(v_rows) +
            nrow(b_rows) +
            4L
        cand_buf <- vector("list", max_cand)
        seen_keys <- character(max_cand)
        n_cand <- 0L

        add_candidate <- function(cand) {
            key <- paste(
                cand$protocol,
                state__coalesce(cand$data_node, ""),
                state__coalesce(cand$url, ""),
                sep = "|"
            )
            if (n_cand > 0L) {
                hit <- match(key, seen_keys[seq_len(n_cand)], nomatch = 0L)
                if (hit > 0L) {
                    existing <- cand_buf[[hit]]
                    if (isTRUE(cand$used)) {
                        existing$used <- TRUE
                    }
                    if (is.null(existing$replica) && !is.null(cand$replica)) {
                        existing$replica <- cand$replica
                    }
                    if (is.null(existing$latest) && !is.null(cand$latest)) {
                        existing$latest <- cand$latest
                    }
                    if (
                        is.null(existing$retracted) &&
                            !is.null(cand$retracted)
                    ) {
                        existing$retracted <- cand$retracted
                    }
                    if (is.null(existing$priority) && !is.null(cand$priority)) {
                        existing$priority <- cand$priority
                    }
                    cand_buf[[hit]] <<- existing
                    return(invisible(NULL))
                }
            }
            n_cand <<- n_cand + 1L
            seen_keys[[n_cand]] <<- key
            cand_buf[[n_cand]] <<- cand
            invisible(NULL)
        }

        # 1. File catalog + sibling esg_file replicas
        prio <- 0L
        for (r in seq_len(nrow(replica_rows))) {
            rr <- replica_rows[r]
            dn_raw <- col1_chr(rr, "data_node")
            is_rep <- col1_lgl(rr, "replica")
            is_lat <- col1_lgl(rr, "latest")
            is_ret <- col1_lgl(rr, "retracted")

            u_dap_raw <- col1_chr(rr, "url_opendap")
            u_dap <- repro__remote_url_or_null(u_dap_raw)
            u_http_raw <- col1_chr(rr, "url_download")
            u_http <- repro__remote_url_or_null(u_http_raw)
            loc_p <- col1_chr(rr, "local_path")

            if (!is.null(u_dap)) {
                prio <- prio + 1L
                dn_dap <- repro__sanitize_replica_node(dn_raw, url = u_dap)
                add_candidate(list(
                    data_node = dn_dap,
                    protocol = "opendap",
                    url = u_dap,
                    replica = is_rep,
                    latest = is_lat,
                    retracted = is_ret,
                    priority = prio,
                    used = match_used("opendap", u_dap, dn_dap)
                ))
            }
            if (!is.null(u_http)) {
                prio <- prio + 1L
                dn_http <- repro__sanitize_replica_node(dn_raw, url = u_http)
                add_candidate(list(
                    data_node = dn_http,
                    protocol = "http",
                    url = u_http,
                    replica = is_rep,
                    latest = is_lat,
                    retracted = is_ret,
                    priority = prio,
                    used = match_used("http", u_http, dn_http)
                ))
            }
            if (
                !is.null(loc_p) ||
                    (!is.null(u_dap_raw) && is.null(u_dap)) ||
                    (!is.null(u_http_raw) && is.null(u_http)) ||
                    identical(used_proto, "local")
            ) {
                prio <- prio + 1L
                dn_loc <- repro__sanitize_replica_node(dn_raw, url = NULL)
                add_candidate(list(
                    data_node = dn_loc,
                    protocol = "local",
                    url = NULL,
                    replica = state__coalesce(is_rep, FALSE),
                    latest = is_lat,
                    retracted = is_ret,
                    priority = prio,
                    used = match_used("local", NULL, dn_loc)
                ))
            }
        }

        # 2. OPeNDAP subset_candidates replicas
        for (j in seq_len(nrow(ca_rows))) {
            ca <- ca_rows[j]
            u_raw <- col1_chr(ca, "url")
            u_rem <- repro__remote_url_or_null(u_raw)
            proto <- if (!is.null(u_rem)) "opendap" else "local"
            dn_ca <- repro__sanitize_replica_node(
                col1_chr(ca, "data_node"),
                url = u_rem
            )
            add_candidate(list(
                data_node = dn_ca,
                protocol = proto,
                url = u_rem,
                replica = NULL,
                latest = NULL,
                retracted = NULL,
                priority = repro__int_or_null(
                    if ("priority" %in% names(ca)) ca$priority[[1L]] else NULL
                ),
                used = match_used(proto, u_rem, dn_ca)
            ))
        }

        # 3. Verified replicas from subset_verified_replicas
        for (j in seq_len(nrow(v_rows))) {
            vr <- v_rows[j]
            u_raw <- col1_chr(vr, "url")
            u_rem <- repro__remote_url_or_null(u_raw)
            proto <- if (!is.null(u_rem)) "opendap" else "local"
            dn_vr <- repro__sanitize_replica_node(NULL, url = u_rem)
            add_candidate(list(
                data_node = dn_vr,
                protocol = proto,
                url = u_rem,
                replica = NULL,
                latest = NULL,
                retracted = NULL,
                priority = NULL,
                used = match_used(proto, u_rem, dn_vr)
            ))
        }

        # 4. Executed subset_blocks source replicas
        for (j in seq_len(nrow(b_rows))) {
            br <- b_rows[j]
            u_raw <- col1_chr(br, "url")
            u_rem <- repro__remote_url_or_null(u_raw)
            proto <- if (identical(acq_method, "http")) {
                if (!is.null(u_rem)) "http" else "local"
            } else if (!is.null(u_rem)) {
                repro__normalize_protocol(NULL, u_rem)
            } else {
                "local"
            }
            dn_br <- repro__sanitize_replica_node(
                col1_chr(br, "data_node"),
                url = u_rem
            )
            add_candidate(list(
                data_node = dn_br,
                protocol = proto,
                url = u_rem,
                replica = NULL,
                latest = NULL,
                retracted = NULL,
                priority = NULL,
                used = TRUE
            ))
        }

        # Resolve single `used_replica` from evidence (never blindly picking
        # candidates[[1L]] when multiple candidates exist without lineage).
        used_replica <- NULL
        for (k in seq_len(n_cand)) {
            if (isTRUE(cand_buf[[k]]$used)) {
                used_replica <- cand_buf[[k]]
                break
            }
        }
        if (is.null(used_replica) && !is.null(used_proto)) {
            used_replica <- list(
                data_node = state__coalesce(
                    used_node,
                    repro__sanitize_replica_node(
                        col1_chr(row, "data_node"),
                        url = used_url
                    )
                ),
                protocol = used_proto,
                url = used_url,
                replica = col1_lgl(row, "replica"),
                latest = col1_lgl(row, "latest"),
                retracted = col1_lgl(row, "retracted"),
                priority = NULL,
                used = TRUE
            )
            add_candidate(used_replica)
        } else if (is.null(used_replica) && !has_evidence && n_cand == 1L) {
            cand_buf[[1L]]$used <- TRUE
            used_replica <- cand_buf[[1L]]
        }

        candidates <- if (n_cand > 0L) cand_buf[seq_len(n_cand)] else list()
        out[[i]] <- list(
            access_candidates = repro__json_array(candidates),
            used_replica = used_replica
        )
    }

    out
}
# }}}

# Canonical reader for `reanalysis.duckdb` shared across `future_epw` (ERA5
# calibration) and `extract_era5`.
#
# Filters `reanalysis_series` by `product` and optional column filters in
# `series_filter`, then strictly filters `reanalysis_assets` by
# `sha256 %in% unique(series_dt$asset_sha256)` (plus matched geopotential asset
# digests, NEVER by `product` alone), decodes per-site spatial provenance from
# `grid_sources_json`, and returns a `lock.schema.json#/$defs/reanalysis_input`
# list (or NULL when the database is absent or no series rows match).
# repro__read_reanalysis_inputs {{{
repro__read_reanalysis_inputs <- function(
    reanalysis_db_path,
    product = NULL,
    series_filter = NULL,
    base_dir = NULL
) {
    db_path <- state__nonempty_chr1(reanalysis_db_path, default = NULL)
    if (is.null(db_path) || !file.exists(db_path)) {
        return(NULL)
    }

    norm_db <- store_normalize_path(db_path)
    re_root <- dirname(norm_db)
    effective_base <- state__coalesce(
        state__nonempty_chr1(base_dir, default = NULL),
        re_root
    )

    conn <- ddb_connect(norm_db, read_only = TRUE)
    on.exit(try(ddb_disconnect(conn), silent = TRUE), add = TRUE)
    tbls <- ddb_list_tables(conn)
    if (!"reanalysis_series" %in% tbls) {
        return(NULL)
    }

    series_dt <- data.table::as.data.table(ddb_read_table(
        conn,
        "reanalysis_series"
    ))
    if (!nrow(series_dt)) {
        return(NULL)
    }

    prod_req <- state__nonempty_chr1(product, default = NULL)
    if (!is.null(prod_req) && "product" %in% names(series_dt)) {
        series_dt <- series_dt[as.character(series_dt$product) %in% prod_req]
    }

    if (
        is.list(series_filter) &&
            length(series_filter) &&
            !is.null(names(series_filter))
    ) {
        for (col in names(series_filter)) {
            if (!nzchar(col) || !col %in% names(series_dt)) {
                next
            }
            fvals <- series_filter[[col]]
            if (is.null(fvals)) {
                next
            }
            if (!length(fvals)) {
                series_dt <- series_dt[0L]
                break
            }
            if (is.numeric(series_dt[[col]])) {
                series_dt <- series_dt[
                    as.numeric(series_dt[[col]]) %in% as.numeric(fvals)
                ]
            } else {
                series_dt <- series_dt[
                    as.character(series_dt[[col]]) %in% as.character(fvals)
                ]
            }
        }
    }

    if (!nrow(series_dt)) {
        return(NULL)
    }

    assets_dt <- if ("reanalysis_assets" %in% tbls) {
        data.table::as.data.table(ddb_read_table(conn, "reanalysis_assets"))
    } else {
        data.table::data.table()
    }
    geo_dt <- if ("reanalysis_geopotential" %in% tbls) {
        data.table::as.data.table(ddb_read_table(
            conn,
            "reanalysis_geopotential"
        ))
    } else {
        data.table::data.table()
    }

    resolved_product <- state__coalesce(
        state__coalesce(
            prod_req,
            if ("product" %in% names(series_dt)) {
                state__nonempty_chr1(series_dt$product[[1L]], default = NULL)
            } else {
                NULL
            }
        ),
        "single_levels"
    )

    valid_access <- c("auto", "arco", "cds", "local_netcdf", "local_bundle")
    raw_access <- if ("access" %in% names(series_dt)) {
        vals <- collapse::na_rm(trimws(as.character(series_dt$access)))
        vals <- vals[vals %in% valid_access]
        if (length(vals)) vals[[1L]] else NULL
    } else {
        NULL
    }
    resolved_access <- state__coalesce(raw_access, "auto")

    valid_ext <- c("nearest", "idw", "bilinear", "mean")
    resolved_ext <- if ("extraction_method" %in% names(series_dt)) {
        vals <- collapse::na_rm(trimws(as.character(
            series_dt$extraction_method
        )))
        vals <- vals[vals %in% valid_ext]
        if (length(vals)) vals[[1L]] else NULL
    } else {
        NULL
    }

    # Build per-site provenance (spatial from grid_sources_json + geopotential)
    site_ids <- if ("site_id" %in% names(series_dt)) {
        vals <- collapse::na_rm(trimws(as.character(series_dt$site_id)))
        vals <- collapse::funique(vals[nzchar(vals)], sort = FALSE)
        vals[order(vals, method = "radix")]
    } else {
        character()
    }

    n_sites <- length(site_ids)
    sites_out <- vector("list", n_sites)
    geo_shas <- character(n_sites)
    n_geo <- 0L

    for (idx in seq_len(n_sites)) {
        sid <- site_ids[[idx]]
        s_dt <- series_dt[as.character(series_dt$site_id) == sid]

        g_lon <- if ("grid_lon" %in% names(s_dt)) {
            repro__num_or_null(s_dt$grid_lon[[1L]])
        } else {
            NULL
        }
        g_lat <- if ("grid_lat" %in% names(s_dt)) {
            repro__num_or_null(s_dt$grid_lat[[1L]])
        } else {
            NULL
        }
        g_dist <- if ("grid_dist_km" %in% names(s_dt)) {
            repro__num_or_null(s_dt$grid_dist_km[[1L]])
        } else {
            NULL
        }

        gs_df <- NULL
        if ("grid_sources_json" %in% names(s_dt)) {
            gs_vals <- collapse::na_rm(as.character(s_dt$grid_sources_json))
            gs_vals <- gs_vals[nzchar(trimws(gs_vals))]
            if (length(gs_vals)) {
                gs_df <- reanalysis_store__decode_grid_sources(gs_vals[[1L]])
            }
        }

        spatial_obj <- NULL
        if (is.data.frame(gs_df) && nrow(gs_df)) {
            n_c <- nrow(gs_df)
            corners <- vector("list", n_c)
            for (k in seq_len(n_c)) {
                w_raw <- if ("weight" %in% names(gs_df)) {
                    repro__num_or_null(gs_df$weight[[k]])
                } else {
                    NULL
                }
                corners[[k]] <- list(
                    role = if ("role" %in% names(gs_df)) {
                        state__nonempty_chr1(
                            gs_df$role[[k]],
                            default = paste0("corner_", k)
                        )
                    } else {
                        paste0("corner_", k)
                    },
                    grid_lon = if ("grid_lon" %in% names(gs_df)) {
                        repro__num_or_null(gs_df$grid_lon[[k]])
                    } else {
                        NULL
                    },
                    grid_lat = if ("grid_lat" %in% names(gs_df)) {
                        repro__num_or_null(gs_df$grid_lat[[k]])
                    } else {
                        NULL
                    },
                    grid_dist_km = if ("grid_dist_km" %in% names(gs_df)) {
                        repro__num_or_null(gs_df$grid_dist_km[[k]])
                    } else {
                        NULL
                    },
                    weight = if (!is.null(w_raw)) {
                        max(0, min(1, w_raw))
                    } else {
                        NULL
                    }
                )
            }
            spatial_obj <- list(
                grid_lon = g_lon,
                grid_lat = g_lat,
                grid_dist_km = g_dist,
                corners = repro__json_array(corners)
            )
        } else if (!is.null(g_lon) || !is.null(g_lat)) {
            spatial_obj <- list(
                grid_lon = g_lon,
                grid_lat = g_lat,
                grid_dist_km = g_dist
            )
        }

        site_elev_src <- NULL
        site_elev_m <- NULL
        site_geo_sha <- NULL
        if (
            nrow(geo_dt) &&
                !is.null(g_lat) &&
                !is.null(g_lon) &&
                all(c("grid_lat", "grid_lon") %in% names(geo_dt))
        ) {
            geo_match <- abs(as.numeric(geo_dt$grid_lat) - g_lat) < 1e-6 &
                abs(as.numeric(geo_dt$grid_lon) - g_lon) < 1e-6
            if ("product" %in% names(geo_dt)) {
                geo_match <- geo_match &
                    as.character(geo_dt$product) == resolved_product
            }
            if (any(geo_match, na.rm = TRUE)) {
                g_row <- geo_dt[which(geo_match)[[1L]]]
                site_elev_m <- if ("elevation_m" %in% names(g_row)) {
                    repro__num_or_null(g_row$elevation_m[[1L]])
                } else {
                    NULL
                }
                site_geo_sha <- if ("asset_sha256" %in% names(g_row)) {
                    repro__sha256_or_null(g_row$asset_sha256[[1L]])
                } else {
                    NULL
                }
                if (!is.null(site_elev_m)) {
                    site_elev_src <- "era5_geopotential"
                }
                if (!is.null(site_geo_sha)) {
                    n_geo <- n_geo + 1L
                    geo_shas[[n_geo]] <- site_geo_sha
                }
            }
        }

        sites_out[[idx]] <- list(
            site_id = sid,
            elevation_source = site_elev_src,
            elevation_m = site_elev_m,
            geopotential_asset_sha256 = site_geo_sha,
            spatial = spatial_obj
        )
    }

    # Strictly filter reanalysis_assets by matched series asset_sha256 (plus
    # matched geopotential asset digests) — never by product alone.
    series_shas <- if ("asset_sha256" %in% names(series_dt)) {
        vals <- collapse::na_rm(tolower(trimws(as.character(
            series_dt$asset_sha256
        ))))
        vals[grepl("^[0-9a-f]{64}$", vals)]
    } else {
        character()
    }
    allowed_shas <- collapse::funique(
        c(series_shas, geo_shas[seq_len(n_geo)]),
        sort = FALSE
    )

    assets_out <- list()
    if (
        nrow(assets_dt) &&
            length(allowed_shas) &&
            "sha256" %in% names(assets_dt)
    ) {
        ast_shas <- tolower(trimws(as.character(assets_dt$sha256)))
        matched_ast <- assets_dt[ast_shas %in% allowed_shas]
        if (nrow(matched_ast)) {
            n_m <- nrow(matched_ast)
            ast_buf <- vector("list", n_m)
            ast_keys <- character(n_m)
            n_ast <- 0L
            for (i in seq_len(n_m)) {
                a <- matched_ast[i]
                sha_val <- repro__sha256_or_null(a$sha256[[1L]])
                if (is.null(sha_val)) {
                    next
                }
                var_id <- if ("variable_id" %in% names(a)) {
                    state__nonempty_chr1(a$variable_id[[1L]], default = "asset")
                } else {
                    "asset"
                }
                role_val <- paste0("reanalysis_", var_id)
                k <- paste(role_val, sha_val, sep = "|")
                if (n_ast > 0L && k %in% ast_keys[seq_len(n_ast)]) {
                    next
                }
                raw_p <- if ("path" %in% names(a)) {
                    state__nonempty_chr1(a$path[[1L]], default = NULL)
                } else {
                    NULL
                }
                abs_p <- if (!is.null(raw_p)) {
                    store_abs_path(raw_p, root = re_root)
                } else {
                    NULL
                }
                n_ast <- n_ast + 1L
                ast_keys[[n_ast]] <- k
                ast_buf[[n_ast]] <- list(
                    role = role_val,
                    filename_hint = repro__rel_path_hint(
                        abs_p,
                        base_dir = effective_base
                    ),
                    sha256 = sha_val,
                    bytes = if ("bytes" %in% names(a)) {
                        repro__int_or_null(a$bytes[[1L]], lower = 0L)
                    } else {
                        NULL
                    },
                    request_hash = if ("request_hash" %in% names(a)) {
                        state__nonempty_chr1(
                            a$request_hash[[1L]],
                            default = NULL
                        )
                    } else {
                        NULL
                    }
                )
            }
            if (n_ast > 0L) {
                ord_ast <- order(ast_keys[seq_len(n_ast)], method = "radix")
                assets_out <- ast_buf[seq_len(n_ast)][ord_ast]
            }
        }
    }

    # Summarize top-level scalar fields without collapsing multi-site details.
    if (n_sites == 1L) {
        top_elev_src <- sites_out[[1L]]$elevation_source
        top_elev_m <- sites_out[[1L]]$elevation_m
        top_geo_sha <- sites_out[[1L]]$geopotential_asset_sha256
        top_spatial <- sites_out[[1L]]$spatial
    } else {
        elev_srcs <- collapse::funique(
            collapse::na_rm(vapply(
                sites_out,
                function(s) {
                    state__coalesce(s$elevation_source, NA_character_)
                },
                character(1L)
            )),
            sort = FALSE
        )
        top_elev_src <- if (length(elev_srcs) == 1L) elev_srcs[[1L]] else NULL
        top_elev_m <- NULL
        geo_vals <- collapse::funique(
            collapse::na_rm(vapply(
                sites_out,
                function(s) {
                    state__coalesce(
                        s$geopotential_asset_sha256,
                        NA_character_
                    )
                },
                character(1L)
            )),
            sort = FALSE
        )
        top_geo_sha <- if (length(geo_vals) == 1L) geo_vals[[1L]] else NULL
        top_spatial <- NULL
    }

    list(
        product = resolved_product,
        access = resolved_access,
        dataset_id = NULL,
        extraction_method = resolved_ext,
        elevation_source = top_elev_src,
        elevation_m = top_elev_m,
        geopotential_asset_sha256 = top_geo_sha,
        spatial = top_spatial,
        sites = if (n_sites > 0L) repro__json_array(sites_out) else NULL,
        assets = repro__json_array(assets_out)
    )
}
# }}}

# Deduplicate a list of site spec objects by `id`, keeping first occurrence in
# original order and returning a JSON array.
# repro__dedup_sites {{{
repro__dedup_sites <- function(site_entries) {
    if (!is.list(site_entries) || !length(site_entries)) {
        return(list())
    }
    n <- length(site_entries)
    out <- vector("list", n)
    seen <- character(n)
    n_out <- 0L
    for (i in seq_len(n)) {
        entry <- site_entries[[i]]
        if (!is.list(entry)) {
            next
        }
        sid <- state__nonempty_chr1(entry$id, default = NULL)
        if (is.null(sid)) {
            next
        }
        if (n_out > 0L && sid %in% seen[seq_len(n_out)]) {
            next
        }
        n_out <- n_out + 1L
        seen[[n_out]] <- sid
        out[[n_out]] <- entry
    }
    if (!n_out) {
        return(list())
    }
    repro__json_array(out[seq_len(n_out)])
}
# }}}

# Parse `artifact_rows$metadata_json` `$source_lineage` into a named list keyed
# by `file_key` for extract artifacts. Optionally falls back to resolving
# `file_key` through `res_dt` (`artifact_id` -> `plan_id`) and `plans_dt`
# (`plan_id` -> `file_key`) when `artifact_rows` does not carry `file_key`.
# repro__extract_lineage_map {{{
repro__extract_lineage_map <- function(
    artifact_rows,
    res_dt = NULL,
    plans_dt = NULL
) {
    if (
        !is.data.frame(artifact_rows) ||
            !nrow(artifact_rows) ||
            !"metadata_json" %in% names(artifact_rows)
    ) {
        return(list())
    }
    dt <- data.table::as.data.table(artifact_rows)
    ext_arts <- if ("kind" %in% names(dt)) {
        dt[as.character(dt[["kind"]]) == "extract"]
    } else {
        dt
    }
    if (!nrow(ext_arts)) {
        return(list())
    }

    fk_by_art <- NULL
    if (
        is.data.frame(res_dt) &&
            nrow(res_dt) &&
            all(c("artifact_id", "plan_id") %in% names(res_dt)) &&
            is.data.frame(plans_dt) &&
            nrow(plans_dt) &&
            all(c("plan_id", "file_key") %in% names(plans_dt))
    ) {
        pos_p <- match(res_dt$plan_id, plans_dt$plan_id)
        fks <- as.character(plans_dt$file_key[pos_p])
        fk_by_art <- stats::setNames(fks, as.character(res_dt$artifact_id))
    }

    n_arts <- nrow(ext_arts)
    keys <- character(n_arts)
    vals <- vector("list", n_arts)
    n_found <- 0L
    has_fk <- "file_key" %in% names(ext_arts)
    has_aid <- "artifact_id" %in% names(ext_arts)

    for (i in seq_len(n_arts)) {
        fk <- if (has_fk) {
            state__nonempty_chr1(ext_arts$file_key[[i]], default = NULL)
        } else {
            NULL
        }
        if (is.null(fk) && !is.null(fk_by_art) && has_aid) {
            aid <- state__nonempty_chr1(
                ext_arts$artifact_id[[i]],
                default = NULL
            )
            if (!is.null(aid) && aid %in% names(fk_by_art)) {
                fk <- state__nonempty_chr1(fk_by_art[[aid]], default = NULL)
            }
        }
        if (is.null(fk)) {
            next
        }
        if (n_found > 0L && fk %in% keys[seq_len(n_found)]) {
            next
        }
        raw_md <- state__nonempty_chr1(
            ext_arts$metadata_json[[i]],
            default = NULL
        )
        if (is.null(raw_md)) {
            next
        }
        md <- tryCatch(
            jsonlite::fromJSON(raw_md, simplifyVector = FALSE),
            error = function(e) NULL
        )
        if (is.list(md) && is.list(md$source_lineage)) {
            n_found <- n_found + 1L
            keys[[n_found]] <- fk
            vals[[n_found]] <- md$source_lineage
        }
    }

    if (!n_found) {
        return(list())
    }
    stats::setNames(vals[seq_len(n_found)], keys[seq_len(n_found)])
}
# }}}

# Resolve existing receipt JSON paths (relative to `base_dir` when needed) and
# parse each cleanly via `jsonlite::fromJSON(..., simplifyVector = FALSE)`,
# attaching `__receipt_path` to each parsed receipt object.
# repro__load_receipt_files {{{
repro__load_receipt_files <- function(paths, base_dir = NULL) {
    if (is.null(paths) || !length(paths)) {
        return(list())
    }
    raw_paths <- collapse::na_rm(trimws(as.character(paths)))
    raw_paths <- collapse::funique(raw_paths[nzchar(raw_paths)], sort = FALSE)
    if (!length(raw_paths)) {
        return(list())
    }
    base <- state__nonempty_chr1(base_dir, default = NULL)
    n_raw <- length(raw_paths)
    resolved <- character(n_raw)
    n_res <- 0L
    for (i in seq_len(n_raw)) {
        p <- raw_paths[[i]]
        hit <- NULL
        if (!file.exists(p) && !is.null(base)) {
            cand <- file.path(base, p)
            if (file.exists(cand)) {
                hit <- normalizePath(cand, winslash = "/", mustWork = TRUE)
            }
        } else if (file.exists(p)) {
            hit <- normalizePath(p, winslash = "/", mustWork = TRUE)
        }
        if (!is.null(hit)) {
            n_res <- n_res + 1L
            resolved[[n_res]] <- hit
        }
    }
    if (!n_res) {
        return(list())
    }
    uniq_paths <- collapse::funique(resolved[seq_len(n_res)], sort = FALSE)
    n_uniq <- length(uniq_paths)
    receipts <- vector("list", n_uniq)
    for (i in seq_len(n_uniq)) {
        p <- uniq_paths[[i]]
        rec <- jsonlite::fromJSON(p, simplifyVector = FALSE)
        rec[["__receipt_path"]] <- p
        receipts[[i]] <- rec
    }
    receipts
}
# }}}

# Convert a receipt's persisted QA fields (`qa_status`, `readback_verified`,
# `qa_json`) and acquisition status (plus optional diagnostic warning flag) into
# `list(qa = <output_qa_or_null>, usability_status = <character(1)>)`.
# Honestly returns `qa = NULL` and `"not_evaluated"` (or `"unusable"` when
# acquisition is not complete) when QA fields are absent.
# repro__receipt_qa_to_lock {{{
repro__receipt_qa_to_lock <- function(rec, acq_status, extra_warn = FALSE) {
    rec <- if (is.list(rec)) rec else list()
    qa_status <- state__nonempty_chr1(rec$qa_status, default = NULL)
    rb_verified <- repro__bool_or_null(rec$readback_verified)
    qa_json <- state__nonempty_chr1(rec$qa_json, default = NULL)
    qa_lock <- if (
        is.null(qa_status) && is.null(rb_verified) && is.null(qa_json)
    ) {
        NULL
    } else {
        scalars <- morph_writer__qa_scalars(
            if (!is.null(qa_json)) qa_json else NA_character_
        )
        repro__qa_to_lock(
            qa_status = state__coalesce(qa_status, "ok"),
            readback_verified = state__coalesce(rb_verified, TRUE),
            warning_count = scalars$qa_warning_count[[1L]],
            abnormal_replaced = scalars$qa_abnormal_replaced[[1L]],
            physical_issues = scalars$qa_physical_issues[[1L]],
            qa_json = qa_json
        )
    }

    usability_status <- if (!identical(acq_status, "complete")) {
        "unusable"
    } else if (is.null(qa_lock)) {
        "not_evaluated"
    } else if (
        identical(qa_lock$status, "fail") ||
            !isTRUE(qa_lock$readback_verified)
    ) {
        "unusable"
    } else if (identical(qa_lock$status, "warn") || isTRUE(extra_warn)) {
        "usable_with_warnings"
    } else {
        "usable"
    }

    list(qa = qa_lock, usability_status = usability_status)
}
# }}}

# Format `selected_years` and `selected_months` identically across built-in
# (`future_epw`) and standalone (`aggregate_epw`) multi-year EPW aggregation.
# Always keys both maps by `product_id` (identical shape for 1 and N outputs):
#   - `selected_years`: `{ "<product_id>": { "Jan": <int>, ..., "Dec": <int> } }`
#   - `selected_months`: `{ "<product_id>": [ { "month": 1, "source_year": <int|null>, ... }, ... ] }`
# repro__format_aggregate_selection {{{
repro__format_aggregate_selection <- function(receipts_by_pid) {
    empty_res <- list(selected_years = NULL, selected_months = NULL)
    if (
        !is.list(receipts_by_pid) ||
            !length(receipts_by_pid) ||
            is.null(names(receipts_by_pid))
    ) {
        return(empty_res)
    }

    raw_pids <- names(receipts_by_pid)
    valid_idx <- which(!is.na(raw_pids) & nzchar(trimws(raw_pids)))
    if (!length(valid_idx)) {
        return(empty_res)
    }
    pids <- trimws(raw_pids[valid_idx])
    keep_first <- !duplicated(pids)
    valid_idx <- valid_idx[keep_first]
    pids <- pids[keep_first]
    ord <- order(pids, method = "radix")
    valid_idx <- valid_idx[ord]
    pids <- pids[ord]

    n_pids <- length(pids)
    sy_keys <- character(n_pids)
    sy_vals <- vector("list", n_pids)
    n_sy <- 0L

    sm_keys <- character(n_pids)
    sm_vals <- vector("list", n_pids)
    n_sm <- 0L

    clean_month_entry <- function(entry, month_int) {
        raw <- unclass(entry)
        nms <- names(raw)
        if (is.null(nms)) {
            return(list(month = month_int))
        }
        keep_k <- !is.na(nms) & nzchar(nms)
        raw <- raw[keep_k]
        nms <- nms[keep_k]
        out <- vector("list", length(raw))
        names(out) <- nms
        for (k in seq_along(raw)) {
            nm <- nms[[k]]
            v <- raw[[k]]
            if (identical(nm, "month")) {
                out[[k]] <- month_int
            } else if (identical(nm, "source_year")) {
                out[[k]] <- repro__int_or_null(v)
            } else if (is.null(v) || !length(v)) {
                out[[k]] <- NULL
            } else if (is.atomic(v) && length(v) == 1L) {
                if (is.na(v) || (is.double(v) && !is.finite(v))) {
                    out[[k]] <- NULL
                } else {
                    out[[k]] <- unname(v)
                }
            } else {
                out[[k]] <- v
            }
        }
        repro__json_object(out)
    }

    for (idx in seq_len(n_pids)) {
        pid <- pids[[idx]]
        rec <- receipts_by_pid[[valid_idx[[idx]]]]
        if (!is.list(rec)) {
            next
        }

        sy_map <- stats::setNames(vector("list", 12L), month.abb)
        keep_y <- logical(12L)
        sm_recs <- vector("list", 12L)
        keep_m <- logical(12L)

        raw_sm <- rec$selected_months
        if (is.data.frame(raw_sm)) {
            raw_sm <- repro__json_array(raw_sm)
        }
        if (is.list(raw_sm) && length(raw_sm)) {
            for (entry in raw_sm) {
                if (!is.list(entry)) {
                    next
                }
                m <- repro__int_or_null(entry$month, lower = 1L)
                if (is.null(m) || m > 12L) {
                    next
                }
                m_int <- as.integer(m)
                sm_recs[[m_int]] <- clean_month_entry(entry, m_int)
                keep_m[[m_int]] <- TRUE
                yr <- repro__int_or_null(entry$source_year)
                if (!is.null(yr)) {
                    sy_map[[m_int]] <- as.integer(yr)
                    keep_y[[m_int]] <- TRUE
                }
            }
        }

        if (!any(keep_y) && !is.null(rec$selected_years)) {
            raw_sy <- rec$selected_years
            sy_nms <- names(raw_sy)
            if (!is.null(sy_nms)) {
                for (m_int in seq_len(12L)) {
                    abb <- month.abb[[m_int]]
                    if (abb %in% sy_nms) {
                        yr <- repro__int_or_null(raw_sy[[abb]])
                        if (!is.null(yr)) {
                            sy_map[[m_int]] <- as.integer(yr)
                            keep_y[[m_int]] <- TRUE
                        }
                    }
                }
            }
        }

        if (any(keep_y)) {
            n_sy <- n_sy + 1L
            sy_keys[[n_sy]] <- pid
            sy_vals[[n_sy]] <- repro__json_object(sy_map[keep_y])
        }
        if (any(keep_m)) {
            n_sm <- n_sm + 1L
            sm_keys[[n_sm]] <- pid
            sm_vals[[n_sm]] <- repro__json_array(sm_recs[keep_m])
        }
    }

    selected_years <- if (n_sy > 0L) {
        repro__json_object(stats::setNames(
            sy_vals[seq_len(n_sy)],
            sy_keys[seq_len(n_sy)]
        ))
    } else {
        NULL
    }
    selected_months <- if (n_sm > 0L) {
        repro__json_object(stats::setNames(
            sm_vals[seq_len(n_sm)],
            sm_keys[seq_len(n_sm)]
        ))
    } else {
        NULL
    }

    list(selected_years = selected_years, selected_months = selected_months)
}
# }}}

# Dispatch a supported input object to its owning reproducibility exporter
# module (`future`, `extract`, `reanalysis`, `aggregate`), or NULL if
# unsupported.
# repro__dispatch_pipeline {{{
repro__dispatch_pipeline <- function(x) {
    if (isTRUE(repro_future__handles(x))) {
        return("future")
    }
    if (isTRUE(repro_extract__handles(x))) {
        return("extract")
    }
    if (isTRUE(repro_reanalysis__handles(x))) {
        return("reanalysis")
    }
    if (isTRUE(repro_aggregate__handles(x))) {
        return("aggregate")
    }
    NULL
}
# }}}

#' Export a Reproducible Workflow Specification (`Spec`)
#'
#' Builds and validates a Draft 2020-12 JSON Schema compliant workflow
#' specification (`Spec`) capturing declarative study intent without
#' machine-specific absolute paths or credentials.
#'
#' @param x A workflow object, persisted identifier, or existing Spec JSON file
#'   path supported by `epwshiftr`: a `ShiftBatch`, `ShiftRun`, `ShiftPlan`,
#'   `ShiftOutputs`, `ShiftClimate`, reanalysis/aggregation output table or
#'   directory, an existing `.json` Spec file path, or a `character(1)` saved
#'   run/batch ID resolved via `shift_get()`.
#' @param path Optional file path to write the validated `Spec` JSON atomically.
#' @param store Optional path to the `epwshiftr` store directory used to resolve
#'   saved run/batch IDs or provenance metadata.
#' @param external_references Optional list or data frame of non-executable
#'   external reference metadata entries (`id`, `kind`, and optional `title`,
#'   `uri`, `version`, `sha256`, `description`, `metadata`).
#' @param overwrite Logical scalar. If `FALSE` (default), refuse to overwrite
#'   an existing file at `path`.
#'
#' @return An object of class `c("shift_spec", "list")` validated against the
#'   packaged `spec.schema.json`.
#' @export
# shift_spec {{{
shift_spec <- function(
    x,
    path = NULL,
    store = NULL,
    external_references = NULL,
    overwrite = FALSE
) {
    checkmate::assert_string(path, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(store, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_flag(overwrite)

    ext_refs <- repro__normalize_external_refs(external_references)

    if (repro__is_json_file_input(x)) {
        spec <- repro__read_json_file(x, label = "spec")
        if (!is.null(ext_refs)) {
            spec$external_references <- ext_refs
        }
    } else if (inherits(x, "shift_spec")) {
        spec <- unclass(x)
        if (!is.null(ext_refs)) {
            spec$external_references <- ext_refs
        }
    } else {
        target <- repro__dispatch_pipeline(x)
        spec <- switch(
            state__coalesce(target, ""),
            future = repro_future__build_spec(
                x,
                store = store,
                external_references = ext_refs
            ),
            extract = repro_extract__build_spec(
                x,
                store = store,
                external_references = ext_refs
            ),
            reanalysis = repro_reanalysis__build_spec(
                x,
                store = store,
                external_references = ext_refs
            ),
            aggregate = repro_aggregate__build_spec(
                x,
                store = store,
                external_references = ext_refs
            ),
            cli::cli_abort(
                "Unsupported input of class {.cls {class(x)}} for {.fn shift_spec}."
            )
        )
    }

    repro__assert_no_secrets(spec, context = "spec")
    schema__validate_spec(unclass(spec), mode = "assert", name = "spec")

    out <- structure(unclass(spec), class = c("shift_spec", "list"))
    if (!is.null(path)) {
        repro__write_json_atomic(out, path = path, overwrite = overwrite)
    }
    out
}
# }}}

#' Export a Reproducible Workflow Lock (`Lock`)
#'
#' Builds and validates a Draft 2020-12 JSON Schema compliant execution
#' provenance and artifact integrity record (`Lock`) paired with a canonical
#' `spec_sha256`, without serializing credentials or mandatory absolute paths.
#'
#' @param x An executed workflow object, persisted identifier, or existing Lock
#'   JSON file path supported by `epwshiftr`: a `ShiftBatch`, `ShiftRun`,
#'   `ShiftOutputs`, `ShiftClimate`, reanalysis/aggregation output table or
#'   directory, an existing `.json` Lock file path, or a `character(1)` saved
#'   run/batch ID resolved via `shift_get()`. Unexecuted `ShiftPlan` objects
#'   are rejected because execution evidence is required.
#' @param path Optional file path to write the validated `Lock` JSON atomically.
#' @param spec Optional pre-built `shift_spec` (or validated plain list) to pair
#'   with the lock. When `NULL`, derived automatically via `shift_spec()`.
#' @param spec_path Optional file path to write the paired `Spec` JSON
#'   atomically alongside the lock.
#' @param store Optional path to the `epwshiftr` store directory.
#' @param output_dir Optional base directory used to relativize `path_hint`
#'   entries in `outputs`.
#' @param external_references Optional list or data frame of non-executable
#'   external reference metadata entries.
#' @param parent_lock_sha256 Optional 64-character lowercase SHA-256 hex digest
#'   of a parent Lock file superseded by this lock (used by upgrade replay
#'   provenance chains).
#' @param overwrite Logical scalar. If `FALSE` (default), refuse to overwrite
#'   existing files at `path` or `spec_path`.
#'
#' @return An object of class `c("shift_lock", "list")` validated against the
#'   packaged `lock.schema.json`.
#' @export
# shift_lock {{{
shift_lock <- function(
    x,
    path = NULL,
    spec = NULL,
    spec_path = NULL,
    store = NULL,
    output_dir = NULL,
    external_references = NULL,
    parent_lock_sha256 = NULL,
    overwrite = FALSE
) {
    checkmate::assert_string(path, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(spec_path, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(store, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(output_dir, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_flag(overwrite)

    parent_sha <- NULL
    if (!is.null(parent_lock_sha256)) {
        if (
            !is.character(parent_lock_sha256) ||
                length(parent_lock_sha256) != 1L ||
                is.na(parent_lock_sha256)
        ) {
            cli::cli_abort(
                "{.arg parent_lock_sha256} must be a 64-character lowercase SHA-256 hex digest."
            )
        }
        parent_sha <- repro__sha256_or_null(parent_lock_sha256)
        if (is.null(parent_sha) || !identical(parent_sha, parent_lock_sha256)) {
            cli::cli_abort(
                "{.arg parent_lock_sha256} must be a 64-character lowercase SHA-256 hex digest."
            )
        }
    }

    if (!isTRUE(overwrite)) {
        if (!is.null(path) && file.exists(path)) {
            cli::cli_abort(
                "Output file already exists: {.path {path}}. Set {.arg overwrite = TRUE} to replace it."
            )
        }
        if (!is.null(spec_path) && file.exists(spec_path)) {
            cli::cli_abort(
                "Output file already exists: {.path {spec_path}}. Set {.arg overwrite = TRUE} to replace it."
            )
        }
    }

    if (repro__is_json_file_input(x) || inherits(x, "shift_lock")) {
        lock <- if (inherits(x, "shift_lock")) {
            unclass(x)
        } else {
            repro__read_json_file(x, label = "lock")
        }
        if (!is.null(parent_sha)) {
            lock$parent_lock_sha256 <- parent_sha
        }
        repro__assert_no_secrets(lock, context = "lock")
        schema__validate_lock(unclass(lock), mode = "assert", name = "lock")
        out <- structure(unclass(lock), class = c("shift_lock", "list"))
        if (!is.null(path)) {
            repro__write_json_atomic(out, path = path, overwrite = overwrite)
        }
        return(out)
    }

    target <- repro__dispatch_pipeline(x)
    if (is.null(target)) {
        cli::cli_abort(
            "Unsupported input of class {.cls {class(x)}} for {.fn shift_lock}."
        )
    }

    if (identical(target, "future") && S7::S7_inherits(x, ShiftPlan)) {
        cli::cli_abort(
            "{.fn shift_lock} requires an executed workflow, not an unexecuted {.cls ShiftPlan}. Run {.fn shift_run} first or use {.fn shift_spec} to export the declarative specification."
        )
    }

    ext_refs <- repro__normalize_external_refs(external_references)

    if (is.null(spec)) {
        spec <- shift_spec(
            x,
            path = NULL,
            store = store,
            external_references = ext_refs
        )
    } else {
        if (!is.list(spec)) {
            cli::cli_abort(
                "{.arg spec} must be NULL, a {.cls shift_spec}, or a named list."
            )
        }
        repro__assert_no_secrets(spec, context = "spec")
        schema__validate_spec(unclass(spec), mode = "assert", name = "spec")
        spec <- structure(unclass(spec), class = c("shift_spec", "list"))
    }

    lock <- switch(
        target,
        future = repro_future__build_lock(
            x,
            spec = spec,
            store = store,
            output_dir = output_dir,
            external_references = ext_refs
        ),
        extract = repro_extract__build_lock(
            x,
            spec = spec,
            store = store,
            output_dir = output_dir,
            external_references = ext_refs
        ),
        reanalysis = repro_reanalysis__build_lock(
            x,
            spec = spec,
            store = store,
            output_dir = output_dir,
            external_references = ext_refs
        ),
        aggregate = repro_aggregate__build_lock(
            x,
            spec = spec,
            store = store,
            output_dir = output_dir,
            external_references = ext_refs
        )
    )

    lock$spec_sha256 <- repro__canonical_sha256(spec)
    if (!is.null(parent_sha)) {
        lock$parent_lock_sha256 <- parent_sha
    }
    repro__assert_no_secrets(lock, context = "lock")
    schema__validate_lock(unclass(lock), mode = "assert", name = "lock")

    out <- structure(unclass(lock), class = c("shift_lock", "list"))
    if (!is.null(spec_path)) {
        repro__write_json_atomic(spec, path = spec_path, overwrite = overwrite)
    }
    if (!is.null(path)) {
        repro__write_json_atomic(out, path = path, overwrite = overwrite)
    }
    out
}
# }}}

#' @rdname shift_spec
#' @param n Maximum number of rows to preview in tabular sections. Use `Inf` or
#'   `NULL` to show all rows. Default: `5L`.
#' @param width Optional console width override in characters. Default: `NULL`.
#' @param verbose Whether to display full 64-character SHA-256 digests and
#'   expanded detail bullets. Default: `FALSE`.
#' @param ... Ignored.
#' @export
# print.shift_spec {{{
print.shift_spec <- function(
    x,
    n = 5L,
    width = NULL,
    verbose = FALSE,
    ...
) {
    if (is.null(n)) {
        n <- Inf
    }
    checkmate::assert_number(n, lower = 1, finite = FALSE)
    checkmate::assert_integerish(width, lower = 40L, len = 1L, null.ok = TRUE)
    checkmate::assert_flag(verbose)

    pipeline <- state__nonempty_chr1(x$pipeline, default = "unknown")
    ver <- state__nonempty_chr1(x$schema_version, default = "unknown")
    spec_sha_full <- tryCatch(
        repro__canonical_sha256(x),
        error = function(e) NA_character_
    )
    spec_sha <- if (is.na(spec_sha_full)) {
        NULL
    } else if (isTRUE(verbose)) {
        spec_sha_full
    } else {
        substr(spec_sha_full, 1L, 12L)
    }

    site_ids <- if (is.list(x$sites) && length(x$sites)) {
        vapply(
            x$sites,
            function(s) state__nonempty_chr1(s$id, default = "site"),
            character(1L)
        )
    } else {
        character()
    }
    sites_lbl <- if (!length(site_ids)) {
        "0"
    } else if (length(site_ids) <= 4L || isTRUE(verbose)) {
        sprintf("%d (%s)", length(site_ids), paste(site_ids, collapse = ", "))
    } else {
        sprintf(
            "%d (%s, ...)",
            length(site_ids),
            paste(site_ids[1:3], collapse = ", ")
        )
    }

    fmt_years <- function(vals) {
        if (is.null(vals) || !length(vals)) {
            return(NULL)
        }
        raw <- unlist(vals, use.names = FALSE)
        yrs <- suppressWarnings(as.integer(raw))
        if (
            length(yrs) &&
                all(!is.na(yrs)) &&
                all(as.character(yrs) == trimws(as.character(raw)))
        ) {
            if (
                length(yrs) > 2L &&
                    identical(yrs, seq.int(min(yrs), max(yrs)))
            ) {
                return(sprintf("%d:%d", min(yrs), max(yrs)))
            }
            return(paste(yrs, collapse = ", "))
        }
        paste(as.character(raw), collapse = ", ")
    }

    source_parts <- character()
    if (is.list(x$sources)) {
        if (is.list(x$sources$cmip6)) {
            cm <- x$sources$cmip6
            bits <- c("CMIP6")
            if (!is.null(cm$model)) {
                bits <- c(bits, paste(unlist(cm$model), collapse = ", "))
            }
            if (!is.null(cm$scenarios)) {
                bits <- c(bits, paste(unlist(cm$scenarios), collapse = ", "))
            }
            if (!is.null(cm$member)) {
                bits <- c(bits, paste(unlist(cm$member), collapse = ", "))
            }
            if (!is.null(cm$frequency)) {
                bits <- c(bits, paste(unlist(cm$frequency), collapse = ", "))
            }
            source_parts <- c(source_parts, paste(bits, collapse = " \u00b7 "))
        }
        if (is.list(x$sources$reanalysis)) {
            re <- x$sources$reanalysis
            ds <- toupper(state__nonempty_chr1(re$dataset, default = "ERA5"))
            var_lbl <- if (
                is.list(re$variables) || is.character(re$variables)
            ) {
                nv <- length(unlist(re$variables, use.names = FALSE))
                if (nv > 0L) sprintf("%d vars", nv) else NULL
            } else {
                NULL
            }
            bits <- c(
                ds,
                state__nonempty_chr1(re$product, default = NULL),
                state__nonempty_chr1(re$access, default = NULL),
                var_lbl
            )
            bits <- bits[!vapply(bits, is.null, logical(1L))]
            source_parts <- c(source_parts, paste(bits, collapse = " \u00b7 "))
        }
        if (is.list(x$sources$input_epws) && length(x$sources$input_epws)) {
            source_parts <- c(
                source_parts,
                sprintf("input_epws (%d files)", length(x$sources$input_epws))
            )
        }
    }

    periods_lbl <- if (is.list(x$periods) && length(x$periods)) {
        p_nms <- names(x$periods)
        if (is.null(p_nms) || !any(nzchar(p_nms))) {
            fmt_years(x$periods)
        } else {
            p_vals <- vapply(
                seq_along(x$periods),
                function(i) {
                    nm <- if (nzchar(p_nms[[i]])) {
                        p_nms[[i]]
                    } else {
                        as.character(i)
                    }
                    val_s <- state__coalesce(fmt_years(x$periods[[i]]), "-")
                    sprintf("%s (%s)", nm, val_s)
                },
                character(1L)
            )
            paste(p_vals, collapse = ", ")
        }
    } else {
        NULL
    }

    transforms_lbl <- if (is.list(x$transforms) && length(x$transforms)) {
        tr_vals <- vapply(
            x$transforms,
            function(tr) {
                sc <- state__nonempty_chr1(tr$scale, default = NULL)
                md <- state__nonempty_chr1(
                    tr$method,
                    default = state__nonempty_chr1(tr$name, default = "custom")
                )
                if (!is.null(sc)) paste0(sc, "/", md) else md
            },
            character(1L)
        )
        paste(tr_vals, collapse = ", ")
    } else {
        NULL
    }

    ref_lbl <- if (is.list(x$reference) && length(x$reference)) {
        rk <- state__nonempty_chr1(
            x$reference$mode,
            default = state__nonempty_chr1(
                x$reference$kind,
                default = state__nonempty_chr1(
                    x$reference$experiment,
                    default = "reference"
                )
            )
        )
        ry <- fmt_years(
            if (!is.null(x$reference$years)) {
                x$reference$years
            } else {
                x$reference$periods
            }
        )
        if (!is.null(ry) && nzchar(ry)) sprintf("%s (%s)", rk, ry) else rk
    } else {
        NULL
    }

    agg_lbl <- if (is.list(x$aggregate) && length(x$aggregate)) {
        am <- state__nonempty_chr1(x$aggregate$method, default = "enabled")
        sm <- x$aggregate$boundary_smoothing_hours
        if (!is.null(sm)) {
            sprintf("%s (smoothing = %sh)", am, as.character(sm))
        } else {
            am
        }
    } else {
        NULL
    }

    ext_lbl <- if (
        is.list(x$external_references) && length(x$external_references)
    ) {
        ids <- vapply(
            x$external_references,
            function(r) state__nonempty_chr1(r$id, default = "ref"),
            character(1L)
        )
        sprintf("%d (%s)", length(ids), paste(ids, collapse = ", "))
    } else {
        NULL
    }

    facts <- list(
        "Schema" = ver,
        "Spec SHA-256" = spec_sha,
        "Sites" = sites_lbl,
        "Sources" = if (length(source_parts)) {
            paste(source_parts, collapse = " ; ")
        } else {
            NULL
        },
        "Periods" = periods_lbl,
        "Transforms" = transforms_lbl,
        "Reference" = ref_lbl,
        "Aggregate" = agg_lbl,
        "External refs" = ext_lbl
    )

    term__use_width(width)
    lines <- cli::cli_fmt({
        esg__print_header(sprintf("Workflow Spec [%s]", pipeline))
        esg__print_facts(facts)
    })
    cat(lines, sep = "\n")
    invisible(x)
}
# }}}

#' @rdname shift_lock
#' @param n Maximum number of rows to preview in each tabular section
#'   (`Baselines`, `CMIP6 Files`, `Outputs`). Use `Inf` or `NULL` to show all
#'   rows. Default: `5L`.
#' @param width Optional console width override in characters. Default: `NULL`.
#' @param verbose Whether to display full 64-character SHA-256 digests, package
#'   dependency versions, and all rows in every section. Default: `FALSE`.
#' @param ... Ignored.
#' @export
# print.shift_lock {{{
print.shift_lock <- function(
    x,
    n = 5L,
    width = NULL,
    verbose = FALSE,
    ...
) {
    if (is.null(n)) {
        n <- Inf
    }
    checkmate::assert_number(n, lower = 1, finite = FALSE)
    checkmate::assert_integerish(width, lower = 40L, len = 1L, null.ok = TRUE)
    checkmate::assert_flag(verbose)

    pipeline <- state__nonempty_chr1(x$pipeline, default = "unknown")
    ver <- state__nonempty_chr1(x$schema_version, default = "unknown")
    created <- state__nonempty_chr1(x$created_at, default = NULL)

    fmt_sha <- function(s) {
        val <- state__nonempty_chr1(s, default = NULL)
        if (is.null(val)) {
            return(NULL)
        }
        if (isTRUE(verbose)) val else substr(val, 1L, 12L)
    }

    env_obj <- if (is.list(x$environment)) x$environment else list()
    env_bits <- c(
        if (!is.null(env_obj$epwshiftr_version)) {
            paste("epwshiftr", env_obj$epwshiftr_version)
        },
        if (!is.null(env_obj$r_version)) paste("R", env_obj$r_version)
    )
    env_lbl <- if (length(env_bits)) {
        base_s <- paste(env_bits, collapse = " \u00b7 ")
        plat <- state__nonempty_chr1(env_obj$platform, default = NULL)
        if (!is.null(plat)) sprintf("%s (%s)", base_s, plat) else base_s
    } else {
        NULL
    }

    baselines <- if (is.list(x$inputs$baseline_epws)) {
        x$inputs$baseline_epws
    } else {
        list()
    }
    cmip6_files <- if (is.list(x$inputs$cmip6_files)) {
        x$inputs$cmip6_files
    } else {
        list()
    }
    reanalysis_in <- if (is.list(x$inputs$reanalysis)) {
        x$inputs$reanalysis
    } else {
        NULL
    }
    input_epws <- if (is.list(x$inputs$input_epws)) {
        x$inputs$input_epws
    } else {
        list()
    }
    outputs <- if (is.list(x$outputs)) x$outputs else list()

    reanalysis_lbl <- if (!is.null(reanalysis_in)) {
        n_assets <- if (is.list(reanalysis_in$assets)) {
            length(reanalysis_in$assets)
        } else {
            0L
        }
        bits <- c(
            state__nonempty_chr1(reanalysis_in$product, default = NULL),
            state__nonempty_chr1(reanalysis_in$access, default = NULL),
            if (n_assets > 0L) sprintf("%d assets", n_assets) else NULL
        )
        bits <- bits[!vapply(bits, is.null, logical(1L))]
        if (length(bits)) paste(bits, collapse = " \u00b7 ") else NULL
    } else {
        NULL
    }

    input_epws_lbl <- if (length(input_epws)) {
        yrs <- suppressWarnings(as.integer(vapply(
            input_epws,
            function(e) {
                v <- suppressWarnings(as.integer(e$year))
                if (length(v) == 1L && !is.na(v)) v else NA_integer_
            },
            integer(1L)
        )))
        yrs <- collapse::na_rm(yrs)
        if (length(yrs)) {
            yr_s <- if (
                length(yrs) > 2L &&
                    identical(yrs, seq.int(min(yrs), max(yrs)))
            ) {
                sprintf("%d:%d", min(yrs), max(yrs))
            } else {
                paste(yrs, collapse = ", ")
            }
            sprintf("%d files (%s)", length(input_epws), yr_s)
        } else {
            sprintf("%d files", length(input_epws))
        }
    } else {
        NULL
    }

    facts <- list(
        "Schema" = ver,
        "Created" = created,
        "Spec SHA-256" = fmt_sha(x$spec_sha256),
        "Parent lock" = fmt_sha(x$parent_lock_sha256),
        "Environment" = env_lbl,
        "Reanalysis" = reanalysis_lbl,
        "Input EPWs" = input_epws_lbl
    )
    if (
        isTRUE(verbose) &&
            is.list(env_obj$dependencies) &&
            length(env_obj$dependencies)
    ) {
        deps <- vapply(
            names(env_obj$dependencies),
            function(nm) {
                sprintf("%s %s", nm, as.character(env_obj$dependencies[[nm]]))
            },
            character(1L)
        )
        facts[["Dependencies"]] <- paste(deps, collapse = ", ")
    }

    max_rows <- if (isTRUE(verbose) || is.infinite(n)) Inf else as.integer(n)

    term__use_width(width)
    lines <- cli::cli_fmt({
        esg__print_header(sprintf("Workflow Lock [%s]", pipeline))
        esg__print_facts(facts)

        if (length(baselines)) {
            cli::cli_rule(sprintf("Baselines (%d)", length(baselines)))
            n_show <- min(length(baselines), max_rows)
            b_rows <- baselines[seq_len(n_show)]
            b_df <- data.frame(
                site = vapply(
                    b_rows,
                    function(b) state__nonempty_chr1(b$site_id, default = "-"),
                    character(1L)
                ),
                path_hint = vapply(
                    b_rows,
                    function(b) {
                        state__nonempty_chr1(b$path_hint, default = "-")
                    },
                    character(1L)
                ),
                size = vapply(
                    b_rows,
                    function(b) {
                        v <- suppressWarnings(as.numeric(b$file_size))
                        if (length(v) == 1L && is.finite(v)) v else NA_real_
                    },
                    numeric(1L)
                ),
                sha256 = vapply(
                    b_rows,
                    function(b) {
                        s <- state__nonempty_chr1(b$sha256, default = "-")
                        if (!isTRUE(verbose) && nchar(s) > 12L) {
                            substr(s, 1L, 12L)
                        } else {
                            s
                        }
                    },
                    character(1L)
                ),
                stringsAsFactors = FALSE
            )
            term__render_table(
                b_df,
                max_rows = n_show,
                show_types = FALSE,
                more_hint = "pass n = Inf or verbose = TRUE for all rows.",
                hidden_hint = "Pass verbose = TRUE for all columns.",
                total_rows = length(baselines),
                width = width
            )
        }

        if (length(cmip6_files)) {
            cli::cli_rule(sprintf("CMIP6 Files (%d)", length(cmip6_files)))
            n_show <- min(length(cmip6_files), max_rows)
            c_rows <- cmip6_files[seq_len(n_show)]
            c_df <- data.frame(
                variable = vapply(
                    c_rows,
                    function(f) {
                        state__nonempty_chr1(f$variable_id, default = "-")
                    },
                    character(1L)
                ),
                experiment = vapply(
                    c_rows,
                    function(f) {
                        state__nonempty_chr1(f$experiment_id, default = "-")
                    },
                    character(1L)
                ),
                version = vapply(
                    c_rows,
                    function(f) state__nonempty_chr1(f$version, default = "-"),
                    character(1L)
                ),
                tracking_id = vapply(
                    c_rows,
                    function(f) {
                        state__nonempty_chr1(f$tracking_id, default = "-")
                    },
                    character(1L)
                ),
                protocol = vapply(
                    c_rows,
                    function(f) {
                        p <- if (is.list(f$used_replica)) {
                            state__nonempty_chr1(
                                f$used_replica$protocol,
                                default = NULL
                            )
                        } else {
                            NULL
                        }
                        state__coalesce(p, "-")
                    },
                    character(1L)
                ),
                stringsAsFactors = FALSE
            )
            term__render_table(
                c_df,
                max_rows = n_show,
                show_types = FALSE,
                more_hint = "pass n = Inf or verbose = TRUE for all rows.",
                hidden_hint = "Pass verbose = TRUE for all columns.",
                total_rows = length(cmip6_files),
                width = width
            )
        }

        cli::cli_rule(sprintf("Outputs (%d)", length(outputs)))
        if (!length(outputs)) {
            cli::cli_alert_info("No outputs recorded in lock.")
        } else {
            n_show <- min(length(outputs), max_rows)
            o_rows <- outputs[seq_len(n_show)]
            all_pids <- vapply(
                outputs,
                function(o) state__nonempty_chr1(o$product_id, default = "-"),
                character(1L)
            )
            status_vals <- vapply(
                o_rows,
                function(o) {
                    state__nonempty_chr1(o$usability_status, default = "-")
                },
                character(1L)
            )
            qa_vals <- vapply(
                o_rows,
                function(o) {
                    if (is.list(o$qa)) {
                        state__nonempty_chr1(o$qa$status, default = "-")
                    } else {
                        "-"
                    }
                },
                character(1L)
            )
            rb_vals <- vapply(
                o_rows,
                function(o) {
                    if (is.list(o$qa) && !is.null(o$qa$readback_verified)) {
                        isTRUE(o$qa$readback_verified)
                    } else {
                        NA
                    }
                },
                logical(1L)
            )
            has_qa <- any(qa_vals != "-") || any(!is.na(rb_vals))
            size_vals <- vapply(
                o_rows,
                function(o) {
                    v <- suppressWarnings(as.numeric(o$file_size))
                    if (length(v) == 1L && is.finite(v)) v else NA_real_
                },
                numeric(1L)
            )
            sib_df <- data.frame(
                size = size_vals,
                status = status_vals,
                stringsAsFactors = FALSE
            )
            if (has_qa) {
                sib_df$qa <- qa_vals
                sib_df$readback <- rb_vals
            }
            pid_max_w <- repro__product_id_width(sib_df, width = width)
            disp_pids <- repro__display_product_id(
                all_pids,
                pipeline = pipeline,
                max_width = pid_max_w
            )[seq_len(n_show)]
            o_df <- cbind(
                data.frame(
                    product_id = disp_pids,
                    stringsAsFactors = FALSE
                ),
                sib_df
            )
            term__render_table(
                o_df,
                max_rows = n_show,
                show_types = FALSE,
                more_hint = "pass n = Inf or verbose = TRUE for all rows.",
                hidden_hint = "Pass verbose = TRUE for all columns.",
                total_rows = length(outputs),
                width = width,
                column_max_widths = c(product_id = pid_max_w)
            )
        }
    })
    cat(lines, sep = "\n")
    invisible(x)
}
# }}}

# Return TRUE when `x` is a scalar path to an existing `.json` file on disk
# (distinct from directories and saved store run/batch identifiers).
# repro__is_json_file_input {{{
repro__is_json_file_input <- function(x) {
    is.character(x) &&
        length(x) == 1L &&
        !is.na(x) &&
        nzchar(trimws(x)) &&
        !dir.exists(x) &&
        file.exists(x) &&
        grepl("\\.json$", x, ignore.case = TRUE)
}
# }}}

# Parse a JSON file with structured error reporting for `shift_spec()` and
# `shift_lock()`.
# repro__read_json_file {{{
repro__read_json_file <- function(path, label = "JSON") {
    norm <- store_normalize_path(path)
    tryCatch(
        jsonlite::fromJSON(norm, simplifyVector = FALSE),
        error = function(e) {
            err_msg <- conditionMessage(e)
            cli::cli_abort(
                c(
                    "Failed to parse {label} JSON file {.path {norm}}.",
                    "x" = "{err_msg}"
                ),
                parent = e
            )
        }
    )
}
# }}}

# Compute responsive display width for `product_id` by delegating boxed table
# geometry accounting to `term__flex_column_width()`.
# repro__product_id_width {{{
repro__product_id_width <- function(
    siblings,
    width = NULL,
    min_width = 24L,
    max_width = 56L,
    terminal = NULL
) {
    term__flex_column_width(
        siblings = siblings,
        width = width,
        min_width = min_width,
        max_width = max_width,
        terminal = terminal
    )
}
# }}}

# Shorten product_id values for compact console receipt tables by stripping any
# redundant `<pipeline>--` prefix (already shown in the receipt header) and,
# when entries still exceed `max_width`, keeping distinguishing segments (plus
# the trailing short content hash) or collapsing middle `--` segments cleanly
# without splitting individual tokens.
# repro__display_product_id {{{
repro__display_product_id <- function(pid, pipeline = NULL, max_width = 26L) {
    vals <- as.character(pid)
    if (!length(vals)) {
        return(character())
    }
    out <- vals
    pipe <- state__nonempty_chr1(pipeline, default = NULL)
    if (!is.null(pipe)) {
        prefix <- paste0(pipe, "--")
        hit <- !is.na(out) & startsWith(out, prefix)
        if (any(hit)) {
            out[hit] <- substring(out[hit], nchar(prefix) + 1L)
        }
        if (identical(pipe, "aggregate_epw")) {
            agg_pfx <- "aggregated_epw--"
            hit_agg <- !is.na(out) & startsWith(out, agg_pfx)
            if (any(hit_agg)) {
                out[hit_agg] <- substring(out[hit_agg], nchar(agg_pfx) + 1L)
            }
        }
    }
    max_w <- max(16L, as.integer(max_width[[1L]]))
    ok <- !is.na(out) & nzchar(out)
    if (any(ok & nchar(out) > max_w)) {
        parts_list <- strsplit(out[ok], "--", fixed = TRUE)
        lens <- lengths(parts_list)
        if (
            length(parts_list) > 1L &&
                length(unique(lens)) == 1L &&
                lens[[1L]] >= 4L
        ) {
            k <- lens[[1L]]
            mat <- do.call(rbind, parts_list)
            varies <- vapply(
                seq_len(k),
                function(j) length(unique(mat[, j])) > 1L,
                logical(1L)
            )
            keep_cols <- sort(unique(c(1L, which(varies), k)))
            shortened <- vapply(
                seq_len(nrow(mat)),
                function(i) {
                    toks <- mat[i, keep_cols]
                    last <- toks[[length(toks)]]
                    if (grepl("^[0-9a-f]{12}$", last)) {
                        toks[[length(toks)]] <- substr(last, 1L, 6L)
                    }
                    paste(toks, collapse = "--")
                },
                character(1L)
            )
            over_ok <- nchar(out[ok]) > max_w
            out[which(ok)[over_ok]] <- shortened[over_ok]
        }
    }
    long <- !is.na(out) & nchar(out) > max_w
    if (any(long)) {
        out[long] <- vapply(
            out[long],
            function(s) {
                toks <- strsplit(s, "--", fixed = TRUE)[[1L]]
                k <- length(toks)
                if (k < 2L) {
                    return(s)
                }
                if (grepl("^[0-9a-f]{12}$", toks[[k]])) {
                    toks[[k]] <- substr(toks[[k]], 1L, 6L)
                }
                joined <- paste(toks, collapse = "--")
                if (nchar(joined) <= max_w || k < 4L) {
                    return(joined)
                }
                build <- function(l, r) {
                    paste(
                        c(toks[seq_len(l)], "...", toks[seq.int(r, k)]),
                        collapse = "--"
                    )
                }
                left <- 1L
                right <- k
                best <- build(left, right)
                if (nchar(best) > max_w) {
                    return(joined)
                }
                while (left + 1L < right) {
                    step_order <- if (left < 2L) {
                        c("left", "right")
                    } else {
                        c("right", "left")
                    }
                    moved <- FALSE
                    for (side in step_order) {
                        cand <- if (identical(side, "left")) {
                            build(left + 1L, right)
                        } else {
                            build(left, right - 1L)
                        }
                        if (nchar(cand) <= max_w) {
                            if (identical(side, "left")) {
                                left <- left + 1L
                            } else {
                                right <- right - 1L
                            }
                            best <- cand
                            moved <- TRUE
                            break
                        }
                    }
                    if (!moved) {
                        break
                    }
                }
                best
            },
            character(1L),
            USE.NAMES = FALSE
        )
    }
    long <- !is.na(out) & nchar(out) > max_w
    if (any(long)) {
        tail_n <- min(10L, max(6L, floor((max_w - 3L) / 2L)))
        head_n <- max(4L, max_w - tail_n - 3L)
        out[long] <- paste0(
            substr(out[long], 1L, head_n),
            "...",
            substr(out[long], nchar(out[long]) - tail_n + 1L, nchar(out[long]))
        )
    }
    out[is.na(out) | !nzchar(out)] <- "-"
    out
}
# }}}

# vim: fdm=marker :
