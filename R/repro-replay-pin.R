#' @include repro-core.R
NULL

# CMIP6 strict pinning, cross-node replica matching, and local input/baseline
# path rebinding for `shift_replay()`.

# Strip ESGF `|<data_node>` suffix from a dataset_id or file id so locked
# climate file identities match replicas hosted on any healthy data node.
# repro_replay__strip_node_suffix {{{
repro_replay__strip_node_suffix <- function(x) {
    if (is.null(x) || !length(x)) {
        return(character())
    }
    val <- as.character(x)
    out <- val
    ok <- !is.na(val) & nzchar(val)
    if (any(ok)) {
        out[ok] <- sub("\\|.*$", "", trimws(val[ok]))
    }
    out
}
# }}}

# Normalize a CMIP6 version token for exact comparison across numeric and
# v-prefixed forms (e.g., 20200101 and "v20200101" both become "20200101").
# When ESGF File Solr records report a file-level revision counter (e.g. "1")
# instead of the 8-digit dataset publication version, fall back to the
# `.vYYYYMMDD` segment embedded in `dataset_id` or `instance_id` so strict
# pinning matches replicas identically across ORNL, DKRZ, IPSL, CEDA, and LLNL.
# repro_replay__norm_version {{{
repro_replay__norm_version <- function(
    x,
    dataset_id = NULL,
    instance_id = NULL
) {
    n <- max(length(x), length(dataset_id), length(instance_id))
    if (!n) {
        return(character())
    }
    extract_ds_ver <- function(ids) {
        res <- rep(NA_character_, n)
        if (is.null(ids) || !length(ids)) {
            return(res)
        }
        vals <- repro_replay__strip_node_suffix(as.character(ids))
        if (length(vals) == 1L && n > 1L) {
            vals <- rep(vals, n)
        }
        m <- regexec("\\.v([0-9]{8})(?:\\.|$)", vals, perl = TRUE)
        hits <- regmatches(vals, m)
        for (k in seq_len(min(length(hits), n))) {
            if (length(hits[[k]]) >= 2L && nzchar(hits[[k]][[2L]])) {
                res[[k]] <- hits[[k]][[2L]]
            }
        }
        res
    }
    val <- if (is.null(x) || !length(x)) {
        rep(NA_character_, n)
    } else {
        v <- as.character(x)
        if (length(v) == 1L && n > 1L) rep(v, n) else v
    }
    out <- rep(NA_character_, n)
    ok <- !is.na(val) & nzchar(trimws(val))
    if (any(ok)) {
        out[ok] <- sub("^[vV]", "", trimws(val[ok]))
    }
    # Replace missing or short file-revision counters (e.g. "1") with the
    # authoritative 8-digit dataset version from dataset_id / instance_id.
    needs_ds_ver <- is.na(out) | !grepl("^[0-9]{8}$", out)
    if (any(needs_ds_ver)) {
        ds_ver <- extract_ds_ver(dataset_id)
        miss_ds <- needs_ds_ver & is.na(ds_ver)
        if (any(miss_ds)) {
            inst_ver <- extract_ds_ver(instance_id)
            ds_ver[miss_ds] <- inst_ver[miss_ds]
        }
        use_ds <- needs_ds_ver & !is.na(ds_ver)
        if (any(use_ds)) {
            out[use_ds] <- ds_ver[use_ds]
        }
    }
    out
}
# }}}

# Build a CMIP6 pin specification object for `shift_run__with_scope()`.
# repro_replay__make_cmip6_pin {{{
repro_replay__make_cmip6_pin <- function(lock, require_opendap = FALSE) {
    checkmate::assert_flag(require_opendap)
    locked_files <- if (is.list(lock$inputs)) lock$inputs$cmip6_files else NULL
    if (!is.list(locked_files) || !length(locked_files)) {
        return(NULL)
    }
    list(
        locked_files = locked_files,
        require_opendap = isTRUE(require_opendap)
    )
}
# }}}

# Extract a character column from a catalog data.frame/data.table, returning
# NA_character_ when absent or NULL.
# repro_replay__doc_chr_col {{{
repro_replay__doc_chr_col <- function(docs, col, fallback = NULL) {
    n <- nrow(docs)
    if (!n) {
        return(character())
    }
    extract_one <- function(name) {
        if (!name %in% names(docs)) {
            return(rep(NA_character_, n))
        }
        raw <- docs[[name]]
        if (is.list(raw)) {
            vapply(
                raw,
                function(el) {
                    if (is.null(el) || !length(el)) {
                        return(NA_character_)
                    }
                    v <- as.character(el[[1L]])
                    if (is.na(v) || !nzchar(trimws(v))) NA_character_ else v
                },
                character(1L)
            )
        } else {
            v <- as.character(raw)
            v[is.na(v) | !nzchar(trimws(v))] <- NA_character_
            v
        }
    }
    out <- extract_one(col)
    if (!is.null(fallback) && anyNA(out)) {
        fb <- extract_one(fallback)
        miss <- is.na(out) & !is.na(fb)
        if (any(miss)) {
            out[miss] <- fb[miss]
        }
    }
    out
}
# }}}

# Extract a logical flag column from a catalog table, treating missing/NULL as FALSE.
# repro_replay__doc_flag_col {{{
repro_replay__doc_flag_col <- function(docs, col) {
    n <- nrow(docs)
    if (!n || !col %in% names(docs)) {
        return(rep(FALSE, n))
    }
    raw <- docs[[col]]
    if (is.list(raw)) {
        vapply(
            raw,
            function(el) {
                if (is.null(el) || !length(el)) {
                    return(FALSE)
                }
                isTRUE(as.logical(el[[1L]]))
            },
            logical(1L)
        )
    } else {
        as.logical(raw) %in% TRUE
    }
}
# }}}

# Determine whether each catalog row exposes a non-empty OPeNDAP service URL.
# Handles both parsed `url_opendap` columns and raw ESGF `url` list columns.
# repro_replay__doc_has_opendap {{{
repro_replay__doc_has_opendap <- function(docs) {
    n <- nrow(docs)
    if (!n) {
        return(logical())
    }
    has_od <- rep(FALSE, n)
    if ("url_opendap" %in% names(docs)) {
        u <- repro_replay__doc_chr_col(docs, "url_opendap")
        has_od <- has_od | (!is.na(u) & nzchar(trimws(u)))
    }
    if ("url" %in% names(docs)) {
        raw_url <- docs[["url"]]
        if (is.list(raw_url)) {
            for (i in seq_len(n)) {
                if (has_od[[i]]) {
                    next
                }
                entry <- raw_url[[i]]
                if (is.null(entry)) {
                    next
                }
                if (is.data.frame(entry)) {
                    if (all(c("service", "url") %in% names(entry))) {
                        svc <- tolower(as.character(entry$service))
                        u_val <- as.character(entry$url)
                        if (
                            any(
                                svc == "opendap" &
                                    !is.na(u_val) &
                                    nzchar(trimws(u_val))
                            )
                        ) {
                            has_od[[i]] <- TRUE
                        }
                    }
                } else if (is.character(entry)) {
                    for (s in entry) {
                        if (is.na(s) || !nzchar(s)) {
                            next
                        }
                        parts <- strsplit(s, "|", fixed = TRUE)[[1L]]
                        if (
                            length(parts) >= 3L &&
                                identical(
                                    tolower(trimws(parts[[3L]])),
                                    "opendap"
                                ) &&
                                nzchar(trimws(parts[[1L]]))
                        ) {
                            has_od[[i]] <- TRUE
                            break
                        }
                    }
                }
            }
        } else if (is.character(raw_url)) {
            has_od <- has_od | grepl("\\|OPENDAP$", raw_url, ignore.case = TRUE)
        }
    }
    has_od
}
# }}}

# Narrow the list of locked CMIP6 files to those relevant for a scoped catalog
# query (e.g. a future-only or historical-only `shift_collect()` call).
# repro_replay__filter_expected_locked {{{
repro_replay__filter_expected_locked <- function(
    locked_files,
    scope_filters = NULL
) {
    if (!is.list(locked_files) || !length(locked_files)) {
        return(list())
    }
    if (!is.list(scope_filters) || !length(scope_filters)) {
        return(locked_files)
    }
    field_map <- c(
        experiment_id = "experiment_id",
        variable_id = "variable_id",
        table_id = "table_id",
        source_id = "source_id",
        variant_label = "variant_label",
        grid_label = "grid_label",
        frequency = "frequency"
    )
    n <- length(locked_files)
    keep <- rep(TRUE, n)
    for (sf_name in intersect(names(scope_filters), names(field_map))) {
        allowed <- as.character(unlist(
            scope_filters[[sf_name]],
            use.names = FALSE
        ))
        allowed <- allowed[!is.na(allowed) & nzchar(allowed)]
        if (!length(allowed)) {
            next
        }
        lf_field <- field_map[[sf_name]]
        for (i in seq_len(n)) {
            if (!keep[[i]]) {
                next
            }
            val <- state__nonempty_chr1(
                locked_files[[i]][[lf_field]],
                default = NULL
            )
            if (!is.null(val) && !(val %in% allowed)) {
                keep[[i]] <- FALSE
            }
        }
    }
    locked_files[keep]
}
# }}}

# Filter a collected CMIP6 File catalog against locked file identities across
# ANY healthy data node, enforcing exact non-null field matches, non-retracted
# status, and optional OPeNDAP availability. Aborts with classed error
# `epwshiftr_replay_pinned_file_unavailable` attaching `missing_files` if any
# expected locked file has 0 valid replicas.
# repro_replay__pin_cmip6_catalog {{{
repro_replay__pin_cmip6_catalog <- function(
    docs,
    locked_files,
    require_opendap = FALSE,
    scope_filters = NULL
) {
    checkmate::assert_flag(require_opendap)
    docs_dt <- data.table::as.data.table(docs)
    n_docs <- nrow(docs_dt)

    expected <- repro_replay__filter_expected_locked(
        locked_files,
        scope_filters = scope_filters
    )
    n_exp <- length(expected)
    if (!n_exp) {
        return(list(
            keep_idx = integer(),
            docs = docs_dt[integer()],
            missing_files = repro_replay__empty_missing_files()
        ))
    }

    doc_var <- repro_replay__doc_chr_col(docs_dt, "variable_id")
    doc_tbl <- repro_replay__doc_chr_col(docs_dt, "table_id")
    doc_src <- repro_replay__doc_chr_col(docs_dt, "source_id")
    doc_exp <- repro_replay__doc_chr_col(docs_dt, "experiment_id")
    doc_mem <- repro_replay__doc_chr_col(
        docs_dt,
        "variant_label",
        fallback = "member_id"
    )
    doc_grd <- repro_replay__doc_chr_col(docs_dt, "grid_label")
    doc_ds_base <- repro_replay__strip_node_suffix(
        repro_replay__doc_chr_col(docs_dt, "dataset_id")
    )
    doc_inst <- repro_replay__strip_node_suffix(
        repro_replay__doc_chr_col(docs_dt, "instance_id")
    )
    doc_master <- repro_replay__strip_node_suffix(
        repro_replay__doc_chr_col(docs_dt, "master_id")
    )
    doc_title <- repro_replay__doc_chr_col(docs_dt, "title")
    doc_ver <- repro_replay__norm_version(
        repro_replay__doc_chr_col(docs_dt, "version"),
        dataset_id = doc_ds_base,
        instance_id = doc_inst
    )
    doc_track <- repro_replay__doc_chr_col(docs_dt, "tracking_id")
    doc_csum <- tolower(repro_replay__doc_chr_col(docs_dt, "checksum"))
    doc_ctype <- tolower(repro_replay__doc_chr_col(docs_dt, "checksum_type"))
    doc_size <- if ("size" %in% names(docs_dt) && n_docs > 0L) {
        suppressWarnings(as.numeric(docs_dt[["size"]]))
    } else {
        rep(NA_real_, n_docs)
    }
    doc_retracted <- repro_replay__doc_flag_col(docs_dt, "retracted")
    doc_deprecated <- repro_replay__doc_flag_col(docs_dt, "deprecated")
    doc_has_od <- repro_replay__doc_has_opendap(docs_dt)

    matched_mask <- rep(FALSE, n_docs)
    miss_rows <- vector("list", n_exp)
    n_miss <- 0L

    match_opt_chr <- function(doc_vec, target) {
        if (is.null(target) || is.na(target) || !nzchar(target)) {
            return(rep(TRUE, n_docs))
        }
        !is.na(doc_vec) & doc_vec == target
    }

    for (i in seq_len(n_exp)) {
        lf <- expected[[i]]
        lf_key <- state__nonempty_chr1(lf$file_key, default = NA_character_)
        lf_var <- state__nonempty_chr1(lf$variable_id, default = NULL)
        lf_tbl <- state__nonempty_chr1(lf$table_id, default = NULL)
        lf_src <- state__nonempty_chr1(lf$source_id, default = NULL)
        lf_exp <- state__nonempty_chr1(lf$experiment_id, default = NULL)
        lf_mem <- state__nonempty_chr1(lf$variant_label, default = NULL)
        lf_grd <- state__nonempty_chr1(lf$grid_label, default = NULL)
        lf_ds_raw <- state__nonempty_chr1(lf$dataset_id, default = NULL)
        lf_ds_base <- if (!is.null(lf_ds_raw)) {
            repro_replay__strip_node_suffix(lf_ds_raw)
        } else {
            NULL
        }
        lf_inst <- state__nonempty_chr1(lf$instance_id, default = NULL)
        lf_inst_base <- if (!is.null(lf_inst)) {
            repro_replay__strip_node_suffix(lf_inst)
        } else {
            NULL
        }
        lf_master <- state__nonempty_chr1(lf$master_id, default = NULL)
        lf_master_base <- if (!is.null(lf_master)) {
            repro_replay__strip_node_suffix(lf_master)
        } else {
            NULL
        }
        lf_fname <- state__nonempty_chr1(lf$filename, default = NULL)
        lf_ver_raw <- state__nonempty_chr1(lf$version, default = NULL)
        lf_ver <- if (
            !is.null(lf_ver_raw) ||
                !is.null(lf_ds_base) ||
                !is.null(lf_inst_base)
        ) {
            v <- repro_replay__norm_version(
                state__coalesce(lf_ver_raw, NA_character_),
                dataset_id = lf_ds_base,
                instance_id = lf_inst_base
            )
            if (length(v) && !is.na(v[[1L]])) v[[1L]] else NULL
        } else {
            NULL
        }
        lf_track <- state__nonempty_chr1(lf[["tracking_id"]], default = NULL)
        lf_csum <- state__nonempty_chr1(lf[["checksum"]], default = NULL)
        lf_csum_lo <- if (!is.null(lf_csum)) tolower(lf_csum) else NULL
        lf_ctype <- state__nonempty_chr1(lf[["checksum_type"]], default = NULL)
        lf_ctype_lo <- if (!is.null(lf_ctype)) tolower(lf_ctype) else NULL
        lf_size <- if (!is.null(lf$size)) {
            suppressWarnings(as.numeric(lf$size))
        } else {
            NA_real_
        }

        record_missing <- function(reason) {
            n_miss <<- n_miss + 1L
            miss_rows[[n_miss]] <<- list(
                file_key = state__coalesce(lf_key, NA_character_),
                dataset_id = state__coalesce(lf_ds_raw, NA_character_),
                version = state__coalesce(lf_ver_raw, NA_character_),
                tracking_id = state__coalesce(lf_track, NA_character_),
                checksum = state__coalesce(lf_csum, NA_character_),
                variable_id = state__coalesce(lf_var, NA_character_),
                reason = reason
            )
        }

        if (!n_docs) {
            record_missing("missing_from_catalog")
            next
        }

        # Stage 1: Base scientific identity (never filter by data_node!).
        sci_mask <- match_opt_chr(doc_var, lf_var) &
            match_opt_chr(doc_tbl, lf_tbl) &
            match_opt_chr(doc_src, lf_src) &
            match_opt_chr(doc_exp, lf_exp) &
            match_opt_chr(doc_mem, lf_mem) &
            match_opt_chr(doc_grd, lf_grd)

        # Narrow multi-chunk datasets to the same logical file slot (using
        # version-independent master_id or filename/title when available) so
        # diagnostics accurately report version_not_found / retracted /
        # checksum_mismatch for the exact locked file chunk.
        slot_mask <- sci_mask
        if (any(slot_mask)) {
            has_master <- !is.null(lf_master_base) &&
                any(!is.na(doc_master[slot_mask]))
            has_fname <- !is.null(lf_fname) && any(!is.na(doc_title[slot_mask]))
            if (has_master) {
                m_mask <- slot_mask &
                    !is.na(doc_master) &
                    doc_master == lf_master_base
                if (any(m_mask)) {
                    slot_mask <- m_mask
                } else if (has_fname) {
                    f_mask <- slot_mask &
                        !is.na(doc_title) &
                        doc_title == lf_fname
                    slot_mask <- if (any(f_mask)) f_mask else rep(FALSE, n_docs)
                } else {
                    slot_mask <- rep(FALSE, n_docs)
                }
            } else if (has_fname) {
                f_mask <- slot_mask & !is.na(doc_title) & doc_title == lf_fname
                if (any(f_mask)) {
                    slot_mask <- f_mask
                } else {
                    # Allow fallback match on tracking_id or dataset_id when
                    # filename was absent or reformatted across replicas.
                    alt_mask <- rep(FALSE, n_docs)
                    if (!is.null(lf_track)) {
                        alt_mask <- alt_mask |
                            (slot_mask &
                                !is.na(doc_track) &
                                doc_track == lf_track)
                    }
                    if (!is.null(lf_ds_base)) {
                        alt_mask <- alt_mask |
                            (slot_mask &
                                !is.na(doc_ds_base) &
                                doc_ds_base == lf_ds_base)
                    }
                    slot_mask <- alt_mask
                }
            }
        }

        if (!any(slot_mask)) {
            record_missing("missing_from_catalog")
            next
        }

        # Stage 2: Exact pinned version + node-independent dataset_id/instance_id.
        ver_mask <- slot_mask
        if (!is.null(lf_ver)) {
            ver_mask <- ver_mask & !is.na(doc_ver) & doc_ver == lf_ver
        }
        if (!is.null(lf_ds_base) && any(!is.na(doc_ds_base[slot_mask]))) {
            ver_mask <- ver_mask &
                !is.na(doc_ds_base) &
                doc_ds_base == lf_ds_base
        }
        if (!is.null(lf_inst_base) && any(!is.na(doc_inst[slot_mask]))) {
            ver_mask <- ver_mask &
                !is.na(doc_inst) &
                doc_inst == lf_inst_base
        }
        if (!any(ver_mask)) {
            record_missing("version_not_found")
            next
        }

        # Stage 3: Reject retracted or deprecated replicas.
        live_mask <- ver_mask & !doc_retracted & !doc_deprecated
        if (!any(live_mask)) {
            record_missing("retracted")
            next
        }

        # Stage 4: Exact content identity (tracking_id, checksum, size).
        content_mask <- live_mask
        if (!is.null(lf_track)) {
            content_mask <- content_mask &
                !is.na(doc_track) &
                doc_track == lf_track
        }
        if (!is.null(lf_csum_lo)) {
            cs_ok <- !is.na(doc_csum) & doc_csum == lf_csum_lo
            if (!is.null(lf_ctype_lo)) {
                # Require compatible checksum_type whenever both are present.
                ct_ok <- is.na(doc_ctype) | doc_ctype == lf_ctype_lo
                cs_ok <- cs_ok & ct_ok
            }
            content_mask <- content_mask & cs_ok
        }
        if (is.finite(lf_size)) {
            content_mask <- content_mask &
                is.finite(doc_size) &
                doc_size == lf_size
        }
        if (!any(content_mask)) {
            record_missing("checksum_mismatch")
            next
        }

        # Stage 5: Enforce OPeNDAP boundary (never silent HTTP fallback).
        proto_mask <- if (isTRUE(require_opendap)) {
            content_mask & doc_has_od
        } else {
            content_mask
        }
        if (!any(proto_mask)) {
            record_missing("no_opendap_replica")
            next
        }

        matched_mask <- matched_mask | proto_mask
    }

    if (n_miss > 0L) {
        missing_dt <- data.table::rbindlist(
            miss_rows[seq_len(n_miss)],
            use.names = TRUE
        )
        repro_replay__abort_pinned_unavailable(missing_dt)
    }

    keep_idx <- which(matched_mask)
    list(
        keep_idx = keep_idx,
        docs = docs_dt[keep_idx],
        missing_files = repro_replay__empty_missing_files()
    )
}
# }}}

# Typed 0-row missing_files table for pinned CMIP6 diagnostics.
# repro_replay__empty_missing_files {{{
repro_replay__empty_missing_files <- function() {
    data.table::data.table(
        file_key = character(),
        dataset_id = character(),
        version = character(),
        tracking_id = character(),
        checksum = character(),
        variable_id = character(),
        reason = character()
    )
}
# }}}

# Raise a classed error reporting all unavailable locked CMIP6 files.
# repro_replay__abort_pinned_unavailable {{{
repro_replay__abort_pinned_unavailable <- function(missing_files) {
    n <- nrow(missing_files)
    max_show <- min(n, 8L)
    lines <- vapply(
        seq_len(max_show),
        function(i) {
            id_lbl <- state__coalesce(
                state__nonempty_chr1(
                    missing_files$dataset_id[[i]],
                    default = NULL
                ),
                state__nonempty_chr1(
                    missing_files$file_key[[i]],
                    default = "unknown"
                )
            )
            ver_lbl <- state__nonempty_chr1(
                missing_files$version[[i]],
                default = "NA"
            )
            sprintf(
                "[%s] %s (var=%s, version=%s)",
                missing_files$reason[[i]],
                id_lbl,
                state__coalesce(missing_files$variable_id[[i]], "NA"),
                ver_lbl
            )
        },
        character(1L)
    )
    bullets <- stats::setNames(
        sprintf("{lines[[%d]]}", seq_along(lines)),
        rep("x", length(lines))
    )
    if (n > max_show) {
        n_more <- n - max_show
        bullets <- c(
            bullets,
            "i" = "... and {n_more} more unavailable locked CMIP6 file(s)."
        )
    }
    bullets <- c(
        bullets,
        "i" = "Run `shift_replay(..., mode = \"upgrade\")` to re-resolve against current ESGF versions and generate a drift attribution report."
    )
    cli::cli_abort(
        c(
            "Strict replay aborted: {n} locked CMIP6 climate file(s) are unavailable.",
            bullets
        ),
        class = "epwshiftr_replay_pinned_file_unavailable",
        missing_files = missing_files
    )
}
# }}}

# Apply CMIP6 pinning directly to an `EsgResultFile` object inside scoped
# catalog collection (`shift_collect` / `shift_run__cmip6_collect_files`).
# Preserves all matching cross-node replicas and clears `latest = FALSE` on
# already-verified non-latest pinned records so downstream eligibility checks
# never silently drop a valid pinned version.
# repro_replay__pin_esg_result {{{
repro_replay__pin_esg_result <- function(result, pin, scope_filters = NULL) {
    if (is.null(pin) || is.null(result)) {
        return(result)
    }
    st <- query_result__state(result)
    raw_docs <- st$docs()
    pinned <- repro_replay__pin_cmip6_catalog(
        docs = raw_docs,
        locked_files = pin$locked_files,
        require_opendap = isTRUE(pin$require_opendap),
        scope_filters = scope_filters
    )
    keep_idx <- pinned$keep_idx
    if (!length(keep_idx)) {
        return(result$slice(integer()))
    }
    sliced <- result$slice(keep_idx)
    sliced_st <- query_result__state(sliced)
    sliced_docs <- sliced_st$docs()
    # Non-latest pinned versions have already been verified against version,
    # tracking_id, checksum, size, and !retracted. Neutralize `latest = FALSE`
    # to NA so `eligibility__file_catalog()` accepts verified pinned versions.
    if ("latest" %in% names(sliced_docs) && nrow(sliced_docs) > 0L) {
        lat_vals <- sliced_docs[["latest"]]
        has_false <- if (is.list(lat_vals)) {
            any(vapply(
                lat_vals,
                function(el) length(el) > 0L && isFALSE(as.logical(el[[1L]])),
                logical(1L)
            ))
        } else {
            any(as.logical(lat_vals) %in% FALSE)
        }
        if (isTRUE(has_false)) {
            dt <- data.table::copy(data.table::as.data.table(sliced_docs))
            data.table::set(dt, j = "latest", value = rep(NA, nrow(dt)))
            resp <- shift_run__solr_response_envelope(dt)
            sliced <- query_result__new(
                EsgResultFile,
                index_node = sliced_st$index_node,
                params = sliced_st$parameter,
                result = resp,
                context = sliced_st$context
            )
        }
    }
    sliced
}
# }}}

# Format one or more local paths for user-facing error messages via
# `shift_print__display_path()` without altering structured condition fields
# or expanding relative caller paths.
# repro_replay__display_paths {{{
repro_replay__display_paths <- function(paths) {
    vapply(
        as.character(paths),
        function(p) {
            v <- state__nonempty_chr1(p, default = NULL)
            if (is.null(v) || !isTRUE(store_is_abs_path(v))) {
                return(p)
            }
            state__coalesce(shift_print__display_path(v), v)
        },
        character(1L),
        USE.NAMES = FALSE
    )
}
# }}}

# Scan candidate files under a directory or character path pool and compute
# SHA-256 digests once for deterministic path rebinding.
# repro_replay__scan_local_files {{{
repro_replay__scan_local_files <- function(paths, pattern) {
    found <- character()
    if (length(paths) == 1L && dir.exists(path.expand(paths))) {
        found <- sort(list.files(
            path.expand(paths),
            pattern = pattern,
            ignore.case = TRUE,
            recursive = TRUE,
            full.names = TRUE
        ))
    } else {
        exp_p <- path.expand(paths)
        found <- exp_p[file.exists(exp_p) & !dir.exists(exp_p)]
    }
    n <- length(found)
    if (!n) {
        return(data.table::data.table(
            path = character(),
            basename = character(),
            sha256 = character()
        ))
    }
    norm_p <- vapply(found, store_normalize_path, character(1L))
    shas <- vapply(norm_p, repro__sha256_file, character(1L))
    data.table::data.table(
        path = unname(norm_p),
        basename = basename(unname(norm_p)),
        sha256 = tolower(unname(shas))
    )
}
# }}}

# Rebind local baseline EPWs for `future_epw` replay and CLI Spec resolution.
# Supports directory scan, named character vector (`site_id -> path`),
# unnamed character paths, `data.frame(site_id, path)`, or `NULL` (resolved
# relative to `base_dir`, `lock_dir`, or `getwd()`).
# Works with `lock = NULL` (using `spec$sites` + `epw_hint`/`epw_sha256`).
# When `strict = TRUE`, missing baselines abort with
# `epwshiftr_replay_baseline_missing`; when `strict = FALSE`, unresolved sites
# return `NA_character_`. In `mode = "strict"`, enforces exact SHA-256 match
# for every locked site; in `mode = "upgrade"`, matches by SHA-256 first, then
# direct hint path, basename, site_id stem, or unambiguous single EPW.
# repro_replay__rebind_baselines {{{
repro_replay__rebind_baselines <- function(
    spec,
    lock = NULL,
    baselines = NULL,
    mode = c("strict", "upgrade"),
    lock_dir = NULL,
    base_dir = NULL,
    strict = TRUE
) {
    mode <- match.arg(mode)
    checkmate::assert_flag(strict)
    resolved_base_dir <- state__coalesce(
        base_dir,
        state__coalesce(lock_dir, getwd())
    )

    locked_bases <- if (is.list(lock) && is.list(lock$inputs)) {
        lock$inputs$baseline_epws
    } else {
        list()
    }
    spec_sites <- if (is.list(spec$sites)) spec$sites else list()

    # Build canonical site target table combining locked baselines and spec sites.
    n_lb <- length(locked_bases)
    locked_map <- stats::setNames(
        vector("list", n_lb),
        vapply(
            locked_bases,
            function(b) state__nonempty_chr1(b$site_id, default = ""),
            character(1L)
        )
    )
    for (i in seq_len(n_lb)) {
        locked_map[[i]] <- locked_bases[[i]]
    }

    site_ids <- vapply(
        spec_sites,
        function(s) state__nonempty_chr1(s$id, default = ""),
        character(1L)
    )
    site_ids <- unique(c(
        names(locked_map)[nzchar(names(locked_map))],
        site_ids[nzchar(site_ids)]
    ))
    n_sites <- length(site_ids)
    if (!n_sites) {
        return(stats::setNames(character(), character()))
    }

    spec_site_map <- stats::setNames(
        spec_sites,
        vapply(
            spec_sites,
            function(s) state__nonempty_chr1(s$id, default = ""),
            character(1L)
        )
    )

    # Parse explicit `baselines` mapping or build candidate pool.
    explicit_map <- NULL
    pool <- NULL
    pool_dir <- NULL
    if (is.data.frame(baselines)) {
        sid_col <- intersect(c("site_id", "site", "id"), names(baselines))
        p_col <- intersect(c("path", "epw", "file"), names(baselines))
        if (!length(sid_col) || !length(p_col)) {
            cli::cli_abort(
                "{.arg baselines} data.frame must contain {.field site_id} and {.field path} columns."
            )
        }
        s_vals <- as.character(baselines[[sid_col[[1L]]]])
        p_vals <- as.character(baselines[[p_col[[1L]]]])
        if (anyNA(s_vals) || any(!nzchar(s_vals)) || anyDuplicated(s_vals)) {
            cli::cli_abort(
                "{.arg baselines} site identifiers must be unique and non-empty."
            )
        }
        explicit_map <- stats::setNames(p_vals, s_vals)
    } else if (is.character(baselines)) {
        if (!length(baselines) || anyNA(baselines) || any(!nzchar(baselines))) {
            cli::cli_abort(
                "{.arg baselines} must be a non-empty directory path, named site vector, or data.frame."
            )
        }
        if (!is.null(names(baselines)) && all(nzchar(names(baselines)))) {
            if (anyDuplicated(names(baselines))) {
                cli::cli_abort(
                    "Named {.arg baselines} vector must have unique site names."
                )
            }
            explicit_map <- baselines
        } else {
            if (
                length(baselines) == 1L && !file.exists(path.expand(baselines))
            ) {
                disp_base <- repro_replay__display_paths(baselines)
                cli::cli_abort(
                    "Baseline directory or file does not exist: {.path {disp_base}}.",
                    class = "epwshiftr_replay_baseline_missing"
                )
            }
            if (length(baselines) == 1L && dir.exists(path.expand(baselines))) {
                pool_dir <- store_normalize_path(path.expand(baselines))
            }
            pool <- repro_replay__scan_local_files(baselines, "\\.epw$")
        }
    } else if (!is.null(baselines)) {
        cli::cli_abort(
            "{.arg baselines} must be NULL, a directory path, a named character vector, or a data.frame(site_id, path)."
        )
    }

    resolved <- stats::setNames(rep(NA_character_, n_sites), site_ids)
    actual_shas <- stats::setNames(rep(NA_character_, n_sites), site_ids)

    for (i in seq_len(n_sites)) {
        sid <- site_ids[[i]]
        lb <- locked_map[[sid]]
        sp_s <- spec_site_map[[sid]]
        exp_sha_raw <- state__coalesce(
            if (is.list(lb)) {
                state__nonempty_chr1(lb$sha256, default = NULL)
            } else {
                NULL
            },
            if (is.list(sp_s)) {
                state__nonempty_chr1(sp_s$epw_sha256, default = NULL)
            } else {
                NULL
            }
        )
        exp_sha <- if (!is.null(exp_sha_raw)) tolower(exp_sha_raw) else ""
        hint <- state__coalesce(
            if (is.list(lb)) {
                state__nonempty_chr1(lb$path_hint, default = NULL)
            } else {
                NULL
            },
            if (is.list(sp_s)) {
                state__nonempty_chr1(sp_s$epw_hint, default = NULL)
            } else {
                NULL
            }
        )

        cand_path <- NA_character_
        cand_sha <- NA_character_

        if (!is.null(explicit_map)) {
            if (sid %in% names(explicit_map)) {
                p_raw <- path.expand(explicit_map[[sid]])
                if (file.exists(p_raw) && !dir.exists(p_raw)) {
                    cand_path <- store_normalize_path(p_raw)
                    cand_sha <- tolower(repro__sha256_file(cand_path))
                }
            }
        } else if (!is.null(pool)) {
            # 1. Exact SHA-256 match first (both strict and upgrade).
            if (nzchar(exp_sha) && nrow(pool) > 0L) {
                hit <- which(pool$sha256 == exp_sha)
                if (length(hit) >= 1L) {
                    cand_path <- pool$path[[hit[[1L]]]]
                    cand_sha <- pool$sha256[[hit[[1L]]]]
                }
            }
            # 2. Direct relative path under `pool_dir` when `hint` matches.
            if (is.na(cand_path) && !is.null(pool_dir) && !is.null(hint)) {
                direct <- file.path(pool_dir, hint)
                if (file.exists(direct) && !dir.exists(direct)) {
                    cand_path <- store_normalize_path(direct)
                    cand_sha <- tolower(repro__sha256_file(cand_path))
                }
            }
            # 3. Fallback by basename(path_hint), site_id stem, or unambiguous
            # single EPW (used in upgrade, and in strict to distinguish
            # baseline_mismatch vs baseline_missing).
            if (is.na(cand_path) && nrow(pool) > 0L) {
                hit <- integer()
                if (!is.null(hint)) {
                    base_h <- basename(hint)
                    hit <- which(pool$basename == base_h)
                    if (!length(hit)) {
                        hit <- which(tolower(pool$basename) == tolower(base_h))
                    }
                }
                if (!length(hit)) {
                    stems <- tolower(tools::file_path_sans_ext(pool$basename))
                    hit <- which(stems == tolower(sid))
                }
                if (!length(hit) && n_sites == 1L && nrow(pool) == 1L) {
                    hit <- 1L
                }
                if (length(hit) == 1L) {
                    cand_path <- pool$path[[hit[[1L]]]]
                    cand_sha <- pool$sha256[[hit[[1L]]]]
                }
            }
        } else {
            # NULL baselines -> resolve hint relative to base_dir/lock_dir/getwd().
            if (!is.null(hint)) {
                p_try <- file.path(resolved_base_dir, hint)
                if (file.exists(p_try) && !dir.exists(p_try)) {
                    cand_path <- store_normalize_path(p_try)
                    cand_sha <- tolower(repro__sha256_file(cand_path))
                } else {
                    p_exp <- path.expand(hint)
                    if (file.exists(p_exp) && !dir.exists(p_exp)) {
                        cand_path <- store_normalize_path(p_exp)
                        cand_sha <- tolower(repro__sha256_file(cand_path))
                    }
                }
            }
        }

        if (is.na(cand_path)) {
            if (isTRUE(strict)) {
                cli::cli_abort(
                    c(
                        "Baseline EPW missing for site {.val {sid}}.",
                        "i" = "Supply local baseline paths via {.arg baselines} (a directory, named vector, or data.frame(site_id, path))."
                    ),
                    class = "epwshiftr_replay_baseline_missing",
                    site_id = sid
                )
            }
            next
        }

        if (
            identical(mode, "strict") &&
                nzchar(exp_sha) &&
                !identical(cand_sha, exp_sha)
        ) {
            disp_path <- repro_replay__display_paths(cand_path)
            cli::cli_abort(
                c(
                    "Strict replay aborted: baseline EPW SHA-256 mismatch for site {.val {sid}}.",
                    "x" = "Expected: {.val {exp_sha}}",
                    "x" = "Actual:   {.val {cand_sha}} ({.path {disp_path}})",
                    "i" = "Provide the exact baseline EPW locked in `lock.json`, or run with `mode = \"upgrade\"`."
                ),
                class = "epwshiftr_replay_baseline_mismatch",
                site_id = sid,
                expected_sha256 = exp_sha,
                actual_sha256 = cand_sha,
                path = cand_path
            )
        }

        resolved[[i]] <- cand_path
        actual_shas[[i]] <- cand_sha
    }

    attr(resolved, "sha256") <- actual_shas
    resolved
}
# }}}

# Rebind local annual input EPWs for `aggregate_epw` replay.
# Returns a data.table(site_id, year, epw, sha256) accepted by
# `shift_epw_aggregate()`.
# repro_replay__rebind_input_epws {{{
repro_replay__rebind_input_epws <- function(
    spec,
    lock,
    inputs = NULL,
    mode = c("strict", "upgrade"),
    lock_dir = NULL
) {
    mode <- match.arg(mode)
    base_dir <- state__coalesce(lock_dir, getwd())

    locked_in <- if (is.list(lock$inputs)) lock$inputs$input_epws else list()
    spec_in <- if (is.list(spec$sources)) spec$sources$input_epws else list()

    # In upgrade mode, if caller passed a data.frame(site_id, year, path) or
    # explicit paths that intentionally differ in year set, bind directly.
    if (identical(mode, "upgrade") && is.data.frame(inputs)) {
        p_col <- intersect(c("path", "epw", "file"), names(inputs))
        if (!length(p_col)) {
            cli::cli_abort(
                "{.arg inputs} data.frame for `aggregate_epw` must contain a {.field path} (or {.field epw}) column."
            )
        }
        sid_col <- intersect(c("site_id", "site", "id"), names(inputs))
        default_sid <- if (length(spec$sites)) {
            state__nonempty_chr1(spec$sites[[1L]]$id, default = "site")
        } else {
            "site"
        }
        raw_paths <- path.expand(as.character(inputs[[p_col[[1L]]]]))
        missing_p <- raw_paths[!file.exists(raw_paths) | dir.exists(raw_paths)]
        if (length(missing_p)) {
            disp_missing <- repro_replay__display_paths(missing_p)
            cli::cli_abort(
                "Input EPW file(s) not found: {.path {disp_missing}}.",
                class = "epwshiftr_replay_input_missing"
            )
        }
        norm_p <- vapply(raw_paths, store_normalize_path, character(1L))
        sids <- if (length(sid_col)) {
            as.character(inputs[[sid_col[[1L]]]])
        } else {
            rep(default_sid, length(norm_p))
        }
        yrs <- if ("year" %in% names(inputs)) {
            as.integer(inputs[["year"]])
        } else {
            rep(NA_integer_, length(norm_p))
        }
        shas <- vapply(norm_p, repro__sha256_file, character(1L))
        return(data.table::data.table(
            site_id = sids,
            year = yrs,
            epw = unname(norm_p),
            sha256 = tolower(unname(shas))
        ))
    }

    target_entries <- if (length(locked_in)) locked_in else spec_in
    n_t <- length(target_entries)
    if (!n_t) {
        cli::cli_abort(
            "No annual input EPWs recorded in `lock` or `spec` for `aggregate_epw` replay.",
            class = "epwshiftr_replay_input_missing"
        )
    }

    # Build lookup map or candidate pool from `inputs`.
    df_map <- NULL
    pool <- NULL
    if (is.data.frame(inputs)) {
        p_col <- intersect(c("path", "epw", "file"), names(inputs))
        if (!length(p_col) || !"year" %in% names(inputs)) {
            cli::cli_abort(
                "{.arg inputs} data.frame for `aggregate_epw` must contain {.field year} and {.field path} columns."
            )
        }
        sid_col <- intersect(c("site_id", "site", "id"), names(inputs))
        default_sid <- state__nonempty_chr1(
            target_entries[[1L]]$site_id,
            default = "site"
        )
        df_map <- data.table::data.table(
            site_id = if (length(sid_col)) {
                as.character(inputs[[sid_col[[1L]]]])
            } else {
                rep(default_sid, nrow(inputs))
            },
            year = as.integer(inputs[["year"]]),
            path = as.character(inputs[[p_col[[1L]]]])
        )
    } else if (is.character(inputs)) {
        if (!length(inputs) || anyNA(inputs) || any(!nzchar(inputs))) {
            cli::cli_abort(
                "{.arg inputs} must be a directory path, character vector of EPW paths, or data.frame(site_id, year, path)."
            )
        }
        if (length(inputs) == 1L && !file.exists(path.expand(inputs))) {
            disp_inputs <- repro_replay__display_paths(inputs)
            cli::cli_abort(
                "Input EPW directory or file does not exist: {.path {disp_inputs}}.",
                class = "epwshiftr_replay_input_missing"
            )
        }
        pool <- repro_replay__scan_local_files(inputs, "\\.epw$")
    } else if (!is.null(inputs)) {
        cli::cli_abort(
            "{.arg inputs} for `aggregate_epw` must be NULL, a directory path, a character vector of EPW paths, or a data.frame(site_id, year, path)."
        )
    }

    out_site <- character(n_t)
    out_year <- integer(n_t)
    out_epw <- character(n_t)
    out_sha <- character(n_t)
    used_pool <- if (!is.null(pool)) rep(FALSE, nrow(pool)) else logical()

    for (i in seq_len(n_t)) {
        ent <- target_entries[[i]]
        sid <- state__nonempty_chr1(ent$site_id, default = "site")
        yr <- as.integer(ent$year)
        exp_sha <- tolower(state__nonempty_chr1(ent$sha256, default = ""))
        hint <- state__coalesce(
            state__nonempty_chr1(ent$filename_hint, default = NULL),
            state__nonempty_chr1(ent$path_hint, default = NULL)
        )

        cand_path <- NA_character_
        cand_sha <- NA_character_

        if (!is.null(df_map)) {
            hit <- which(df_map$site_id == sid & df_map$year == yr)
            if (length(hit) >= 1L) {
                p_raw <- path.expand(df_map$path[[hit[[1L]]]])
                if (file.exists(p_raw) && !dir.exists(p_raw)) {
                    cand_path <- store_normalize_path(p_raw)
                    cand_sha <- tolower(repro__sha256_file(cand_path))
                }
            }
        } else if (!is.null(pool) && nrow(pool) > 0L) {
            hit <- integer()
            if (nzchar(exp_sha)) {
                hit <- which(!used_pool & pool$sha256 == exp_sha)
            }
            if (!length(hit) && !is.null(hint)) {
                hit <- which(
                    !used_pool &
                        tolower(pool$basename) == tolower(basename(hint))
                )
            }
            if (!length(hit)) {
                yr_pat <- sprintf("(^|[^0-9])%04d([^0-9]|$)", yr)
                hit <- which(!used_pool & grepl(yr_pat, pool$basename))
                if (length(hit) > 1L) {
                    sid_hit <- hit[grepl(
                        tolower(sid),
                        tolower(pool$basename[hit]),
                        fixed = TRUE
                    )]
                    if (length(sid_hit) == 1L) {
                        hit <- sid_hit
                    }
                }
            }
            if (length(hit) >= 1L) {
                idx <- hit[[1L]]
                used_pool[[idx]] <- TRUE
                cand_path <- pool$path[[idx]]
                cand_sha <- pool$sha256[[idx]]
            }
        } else if (!is.null(hint)) {
            p_try <- file.path(base_dir, hint)
            if (file.exists(p_try) && !dir.exists(p_try)) {
                cand_path <- store_normalize_path(p_try)
                cand_sha <- tolower(repro__sha256_file(cand_path))
            }
        }

        if (is.na(cand_path)) {
            cli::cli_abort(
                c(
                    "Annual input EPW missing for site {.val {sid}} year {.val {yr}}.",
                    "i" = "Supply local annual EPW paths via {.arg inputs} (directory, path vector, or data.frame(site_id, year, path))."
                ),
                class = "epwshiftr_replay_input_missing",
                site_id = sid,
                year = yr
            )
        }

        if (
            identical(mode, "strict") &&
                nzchar(exp_sha) &&
                !identical(cand_sha, exp_sha)
        ) {
            disp_path <- repro_replay__display_paths(cand_path)
            cli::cli_abort(
                c(
                    "Strict replay aborted: input EPW SHA-256 mismatch for site {.val {sid}} year {.val {yr}}.",
                    "x" = "Expected: {.val {exp_sha}}",
                    "x" = "Actual:   {.val {cand_sha}} ({.path {disp_path}})",
                    "i" = "Provide the exact annual EPW locked in `lock.json`, or run with `mode = \"upgrade\"`."
                ),
                class = "epwshiftr_replay_input_mismatch",
                site_id = sid,
                year = yr,
                expected_sha256 = exp_sha,
                actual_sha256 = cand_sha,
                path = cand_path
            )
        }

        out_site[[i]] <- sid
        out_year[[i]] <- yr
        out_epw[[i]] <- cand_path
        out_sha[[i]] <- cand_sha
    }

    data.table::data.table(
        site_id = out_site,
        year = out_year,
        epw = out_epw,
        sha256 = out_sha
    )
}
# }}}

# Verify that every locked reanalysis asset SHA-256 exists in a local
# reanalysis store's `reanalysis.duckdb` (`reanalysis_assets`) and matches the
# corresponding file on disk.
# repro_replay__verify_reanalysis_store {{{
repro_replay__verify_reanalysis_store <- function(
    dir_norm,
    re_db_path,
    locked_shas
) {
    if (!length(locked_shas)) {
        return(invisible(character()))
    }
    disp_dir <- repro_replay__display_paths(dir_norm)
    if (is.null(re_db_path) || !file.exists(re_db_path)) {
        cli::cli_abort(
            c(
                "Strict replay aborted: local reanalysis store is missing {.file reanalysis.duckdb}.",
                "x" = "Store path: {.path {disp_dir}}",
                "i" = "Provide a reanalysis store containing the locked ERA5 assets, or run with `mode = \"upgrade\"`."
            ),
            class = "epwshiftr_replay_input_missing",
            expected_sha256 = locked_shas
        )
    }

    disp_db <- repro_replay__display_paths(re_db_path)
    conn <- ddb_connect(re_db_path, read_only = TRUE)
    on.exit(try(ddb_disconnect(conn), silent = TRUE), add = TRUE)
    tbls <- ddb_list_tables(conn)
    if (!"reanalysis_assets" %in% tbls) {
        cli::cli_abort(
            c(
                "Strict replay aborted: reanalysis store catalog lacks {.field reanalysis_assets}.",
                "x" = "Catalog: {.path {disp_db}}"
            ),
            class = "epwshiftr_replay_input_missing",
            expected_sha256 = locked_shas
        )
    }

    assets_dt <- data.table::as.data.table(ddb_read_table(
        conn,
        "reanalysis_assets"
    ))
    if (!nrow(assets_dt) || !"sha256" %in% names(assets_dt)) {
        cli::cli_abort(
            c(
                "Strict replay aborted: reanalysis store contains no recorded assets.",
                "x" = "Catalog: {.path {disp_db}}"
            ),
            class = "epwshiftr_replay_input_missing",
            expected_sha256 = locked_shas
        )
    }

    ast_shas <- tolower(trimws(as.character(assets_dt$sha256)))
    valid_ast_shas <- unique(ast_shas[!is.na(ast_shas) & nzchar(ast_shas)])
    missing_shas <- setdiff(locked_shas, valid_ast_shas)
    if (length(missing_shas)) {
        err_cls <- if (length(valid_ast_shas)) {
            "epwshiftr_replay_input_mismatch"
        } else {
            "epwshiftr_replay_input_missing"
        }
        cli::cli_abort(
            c(
                "Strict replay aborted: local reanalysis store does not contain all locked asset SHA-256 digests.",
                "x" = "Expected locked asset SHA-256 not found: {.val {missing_shas[[1L]]}}",
                "x" = "Store asset SHA-256(s): {.val {valid_ast_shas}}",
                "i" = "Provide the reanalysis store containing the exact locked ERA5 assets, or run with `mode = \"upgrade\"`."
            ),
            class = err_cls,
            expected_sha256 = missing_shas,
            actual_sha256 = valid_ast_shas
        )
    }

    re_root <- dirname(store_normalize_path(re_db_path))
    has_path_col <- "path" %in% names(assets_dt)
    for (req_sha in locked_shas) {
        matched <- assets_dt[!is.na(ast_shas) & ast_shas == req_sha]
        raw_paths <- if (has_path_col) {
            unique(trimws(as.character(matched$path)))
        } else {
            character()
        }
        raw_paths <- raw_paths[!is.na(raw_paths) & nzchar(raw_paths)]

        verified <- FALSE
        mismatched_path <- NULL
        mismatched_sha <- NULL

        for (p in raw_paths) {
            cands <- store_abs_path(p, root = re_root)
            if (!identical(re_root, dir_norm)) {
                cands <- unique(c(cands, store_abs_path(p, root = dir_norm)))
            }
            existing <- cands[file.exists(cands) & !dir.exists(cands)]
            if (!length(existing)) {
                next
            }
            f_path <- existing[[1L]]
            disk_sha <- tolower(repro__sha256_file(f_path))
            if (identical(disk_sha, req_sha)) {
                verified <- TRUE
                break
            }
            if (is.null(mismatched_path)) {
                mismatched_path <- f_path
                mismatched_sha <- disk_sha
            }
        }

        if (!verified) {
            if (!is.null(mismatched_path)) {
                disp_mismatch <- repro_replay__display_paths(mismatched_path)
                cli::cli_abort(
                    c(
                        "Strict replay aborted: local reanalysis store asset SHA-256 mismatch on disk.",
                        "x" = "Expected: {.val {req_sha}}",
                        "x" = "Actual:   {.val {mismatched_sha}} ({.path {disp_mismatch}})",
                        "i" = "Restore the unmodified locked ERA5 asset in the store, or run with `mode = \"upgrade\"`."
                    ),
                    class = "epwshiftr_replay_input_mismatch",
                    expected_sha256 = req_sha,
                    actual_sha256 = mismatched_sha,
                    path = mismatched_path
                )
            }
            cli::cli_abort(
                c(
                    "Strict replay aborted: locked reanalysis store asset is missing on disk.",
                    "x" = "Missing asset SHA-256: {.val {req_sha}}",
                    "x" = "Store path: {.path {disp_dir}}",
                    "i" = "Supply the locked local ERA5 asset(s) or complete reanalysis store via {.arg inputs}, or run with `mode = \"upgrade\"`."
                ),
                class = "epwshiftr_replay_input_missing",
                expected_sha256 = req_sha
            )
        }
    }

    invisible(locked_shas)
}
# }}}

# Rebind local reanalysis inputs for `reanalysis_epw`, `extract_era5`, and
# ERA5-calibrated `future_epw` replays.
# Supports NULL, pre-extracted bundle list, named list by site_id, local NetCDF
# file path(s), directory of NetCDF files, or existing reanalysis store dir.
# In `strict`, enforces local availability when `lock$inputs$reanalysis$access`
# is `"local_netcdf"` or `"local_bundle"` (never falling back to remote
# CDS/ARCO) and verifies local NetCDF / store asset SHA-256 digests against
# `lock$inputs$reanalysis$assets`.
# repro_replay__rebind_reanalysis_inputs {{{
repro_replay__rebind_reanalysis_inputs <- function(
    spec,
    lock,
    inputs = NULL,
    mode = c("strict", "upgrade"),
    lock_dir = NULL
) {
    mode <- match.arg(mode)
    re_lock <- if (is.list(lock) && is.list(lock$inputs)) {
        lock$inputs$reanalysis
    } else {
        NULL
    }
    locked_assets <- if (is.list(re_lock) && is.list(re_lock$assets)) {
        re_lock$assets
    } else {
        list()
    }
    locked_shas <- unique(tolower(vapply(
        locked_assets,
        function(a) state__nonempty_chr1(a$sha256, default = ""),
        character(1L)
    )))
    locked_shas <- locked_shas[nzchar(locked_shas)]

    verify_local_nc_paths <- function(paths) {
        norm_p <- vapply(
            path.expand(paths),
            store_normalize_path,
            character(1L)
        )
        bad <- norm_p[!file.exists(norm_p) | dir.exists(norm_p)]
        if (length(bad)) {
            disp_bad <- repro_replay__display_paths(bad)
            cli::cli_abort(
                "Local reanalysis input file(s) not found: {.path {disp_bad}}.",
                class = "epwshiftr_replay_input_missing"
            )
        }
        shas <- tolower(vapply(norm_p, repro__sha256_file, character(1L)))
        if (identical(mode, "strict") && length(locked_shas)) {
            missing_shas <- setdiff(locked_shas, unname(shas))
            if (length(missing_shas)) {
                cli::cli_abort(
                    c(
                        "Strict replay aborted: local reanalysis input SHA-256 mismatch.",
                        "x" = "Expected locked asset SHA-256 not satisfied: {.val {missing_shas[[1L]]}}",
                        "x" = "Actual local asset SHA-256: {.val {unique(unname(shas))}}",
                        "i" = "Provide the exact local ERA5 NetCDF asset(s) locked in `lock.json`, or run with `mode = \"upgrade\"`."
                    ),
                    class = "epwshiftr_replay_input_mismatch",
                    expected_sha256 = missing_shas,
                    actual_sha256 = unname(shas)
                )
            }
        }
        list(paths = unname(norm_p), sha256 = unname(shas))
    }

    if (is.null(inputs)) {
        re_access <- if (is.list(re_lock)) {
            state__nonempty_chr1(re_lock$access, default = "")
        } else {
            ""
        }
        # Check if lock recorded local NetCDF filenames relative to lock_dir.
        if (
            !is.null(lock_dir) &&
                identical(re_access, "local_netcdf") &&
                length(locked_assets)
        ) {
            hints <- vapply(
                locked_assets,
                function(a) state__nonempty_chr1(a$filename_hint, default = ""),
                character(1L)
            )
            hints <- unique(hints[nzchar(hints)])
            if (length(hints)) {
                cands <- file.path(lock_dir, hints)
                if (all(file.exists(cands) & !dir.exists(cands))) {
                    chk <- verify_local_nc_paths(cands)
                    return(list(
                        kind = "netcdf",
                        data = chk$paths,
                        source_store = NULL,
                        sha256 = chk$sha256
                    ))
                }
            }
        }
        if (
            identical(mode, "strict") &&
                re_access %in% c("local_netcdf", "local_bundle")
        ) {
            cli::cli_abort(
                c(
                    "Strict replay aborted: locked local reanalysis input ({.val {re_access}}) is missing.",
                    "i" = "Supply local reanalysis NetCDF file(s), a pre-extracted bundle, or a local reanalysis store via {.arg inputs}, or run with `mode = \"upgrade\"`."
                ),
                class = "epwshiftr_replay_input_missing",
                expected_sha256 = locked_shas
            )
        }
        return(list(
            kind = "none",
            data = NULL,
            source_store = NULL,
            sha256 = character()
        ))
    }

    # Pre-extracted bundle list (`data` arg of `shift_epw_reanalysis()`).
    if (is.list(inputs) && is.data.frame(inputs$data)) {
        return(list(
            kind = "bundle",
            data = inputs,
            source_store = NULL,
            sha256 = character()
        ))
    }

    # Named list keyed by site_id (each value is character NetCDF path(s) or bundle).
    if (
        is.list(inputs) && !is.null(names(inputs)) && all(nzchar(names(inputs)))
    ) {
        all_nc <- unlist(
            lapply(inputs, function(el) {
                if (is.character(el)) el else character()
            }),
            use.names = FALSE
        )
        shas <- if (length(all_nc)) {
            verify_local_nc_paths(all_nc)$sha256
        } else {
            character()
        }
        out_list <- lapply(inputs, function(el) {
            if (is.character(el)) {
                unname(vapply(
                    path.expand(el),
                    store_normalize_path,
                    character(1L)
                ))
            } else {
                el
            }
        })
        return(list(
            kind = "site_map",
            data = out_list,
            source_store = NULL,
            sha256 = shas
        ))
    }

    if (is.character(inputs)) {
        if (!length(inputs) || anyNA(inputs) || any(!nzchar(inputs))) {
            cli::cli_abort(
                "{.arg inputs} for reanalysis replay must be non-empty file path(s), a directory, a bundle, or a site-keyed list."
            )
        }
        if (length(inputs) == 1L && dir.exists(path.expand(inputs))) {
            dir_norm <- store_normalize_path(path.expand(inputs))
            re_db_nested <- file.path(
                dir_norm,
                "reanalysis",
                "reanalysis.duckdb"
            )
            re_db_direct <- file.path(dir_norm, "reanalysis.duckdb")
            re_db_path <- if (file.exists(re_db_nested)) {
                re_db_nested
            } else if (file.exists(re_db_direct)) {
                re_db_direct
            } else {
                NULL
            }
            is_re_store <- !is.null(re_db_path) ||
                file.exists(file.path(dir_norm, "manifest.duckdb")) ||
                file.exists(file.path(
                    dir_norm,
                    "reanalysis",
                    "manifest.duckdb"
                ))
            if (is_re_store) {
                verified_shas <- if (
                    identical(mode, "strict") && length(locked_shas)
                ) {
                    repro_replay__verify_reanalysis_store(
                        dir_norm = dir_norm,
                        re_db_path = re_db_path,
                        locked_shas = locked_shas
                    )
                } else {
                    character()
                }
                return(list(
                    kind = "store",
                    data = NULL,
                    source_store = dir_norm,
                    sha256 = verified_shas
                ))
            }
            nc_pool <- repro_replay__scan_local_files(dir_norm, "\\.nc4?$")
            if (!nrow(nc_pool)) {
                disp_dir <- repro_replay__display_paths(dir_norm)
                cli::cli_abort(
                    "No local NetCDF files or reanalysis store found in {.path {disp_dir}}.",
                    class = "epwshiftr_replay_input_missing"
                )
            }
            chk <- verify_local_nc_paths(nc_pool$path)
            return(list(
                kind = "netcdf",
                data = chk$paths,
                source_store = NULL,
                sha256 = chk$sha256
            ))
        }
        chk <- verify_local_nc_paths(inputs)
        return(list(
            kind = "netcdf",
            data = chk$paths,
            source_store = NULL,
            sha256 = chk$sha256
        ))
    }

    cli::cli_abort(
        "Unsupported {.arg inputs} of class {.cls {class(inputs)}} for reanalysis replay."
    )
}
# }}}

# vim: fdm=marker :
