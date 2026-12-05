# Verify a native/artifact file's existence, optional byte length, and digest.
# Reuses a precomputed SHA-256 when verifying a SHA-256 publisher checksum.
# source_recovery__file_ok {{{
source_recovery__file_ok <- function(
    path,
    checksum,
    algo = "sha256",
    bytes = NULL,
    sha256 = NULL,
    ignore_case = FALSE
) {
    if (!file.exists(path)) {
        return(FALSE)
    }
    if (!is.null(bytes)) {
        size <- as.double(file.info(path)$size)
        expected <- as.double(bytes)
        if (
            length(size) != 1L ||
                is.na(size) ||
                length(expected) != 1L ||
                is.na(expected) ||
                !identical(size, expected)
        ) {
            return(FALSE)
        }
    }
    actual <- if (identical(algo, "sha256") && !is.null(sha256)) {
        sha256
    } else {
        checksum_file(path, algo)
    }
    if (isTRUE(ignore_case)) {
        identical(tolower(actual), tolower(checksum))
    } else {
        identical(actual, checksum)
    }
}
# }}}

# Wrap a validated HTTPServer transfer receipt in the canonical lineage envelope
# expected by source_recovery__check().
# source_recovery__receipt_lineage {{{
source_recovery__receipt_lineage <- function(receipt) {
    list(
        schema = "epwshiftr-source-lineage-v1",
        request = receipt$request,
        receipt = receipt,
        access_method = "HTTPServer",
        target = receipt$path
    )
}
# }}}

# Describe a selected climate file independently of extraction mode. Publisher
# content evidence can identify replicas; weak records retain their full HTTP
# request and catalogue identity, including resource-selecting query strings.
# source_recovery__describe {{{
source_recovery__describe <- function(file) {
    fields <- c(
        "source_id",
        "experiment_id",
        "variant_label",
        "grid_label",
        "table_id",
        "variable_id",
        "frequency",
        "title",
        "version",
        "tracking_id"
    )
    identity <- stats::setNames(
        lapply(fields, function(name) {
            state__chr1(file[[name]])
        }),
        fields
    )
    algorithm <- tolower(state__chr1(file$checksum_type))
    checksum <- tolower(state__chr1(file$checksum))
    supported <- algorithm %in% c("md5", "sha256") && source__has_text(checksum)
    list(
        schema = "epwshiftr-source-request-v1",
        identity = identity,
        file_key = state__chr1(file$file_key),
        endpoint = state__chr1(file$url_download),
        filename = state__chr1(file$filename),
        checksum_type = if (supported) algorithm else NA_character_,
        checksum = if (supported) checksum else NA_character_
    )
}
# }}}

# Use exactly the same identity for reader exclusion and recovery location. A
# tracking identifier alone cannot certify bytes from another HTTP resource.
# source_recovery__key {{{
source_recovery__key <- function(request) {
    identity <- list(
        identity = request$identity,
        filename = request$filename,
        checksum_type = request$checksum_type,
        checksum = request$checksum
    )
    if (is.na(request$checksum) || is.na(request$identity$version)) {
        identity$file_key <- request$file_key
        identity$endpoint <- request$endpoint
    }
    checksum_bytes(serialize(identity, NULL))
}
# }}}

# Compare known scientific fields before considering record or replica evidence.
# Missing source fields cannot establish cross-resource version equivalence.
# source_recovery__compatible {{{
source_recovery__compatible <- function(request, owner) {
    if (!identical(request$filename, owner$filename)) {
        return(FALSE)
    }
    # Empty or missing metadata cannot establish a source identity claim.
    for (name in names(request$identity)) {
        wanted <- request$identity[[name]]
        saved <- owner$identity[[name]]
        if (
            source__has_text(wanted) &&
                source__has_text(saved) &&
                !identical(wanted, saved)
        ) {
            return(FALSE)
        }
    }
    # A stable catalogue key and endpoint cannot override contradictory content
    # expectations saved for that resource's earlier acquisition. Different
    # algorithms must instead be resolved against saved byte evidence.
    if (
        source__has_text(request$checksum) &&
            source__has_text(owner$checksum) &&
            identical(request$checksum_type, owner$checksum_type) &&
            !identical(request$checksum, owner$checksum)
    ) {
        return(FALSE)
    }
    same_resource <- identical(request$file_key, owner$file_key) &&
        identical(request$endpoint, owner$endpoint)
    if (same_resource) {
        return(TRUE)
    }
    if (
        !source__has_text(request$checksum) ||
            !source__has_text(owner$checksum) ||
            !identical(request$checksum_type, owner$checksum_type) ||
            !identical(request$checksum, owner$checksum) ||
            !source__has_text(request$identity$version) ||
            !source__has_text(owner$identity$version)
    ) {
        return(FALSE)
    }
    all(vapply(
        names(request$identity),
        function(name) {
            wanted <- request$identity[[name]]
            !source__has_text(wanted) ||
                identical(wanted, owner$identity[[name]])
        },
        logical(1L)
    ))
}
# }}}

# Keep the original task owner beside its Downloader manifest. Atomic JSON
# publication is independent of transport metadata and never relabels bytes.
# source_recovery__owner_path {{{
source_recovery__owner_path <- function(manifest, task_id) {
    file.path(dirname(manifest), "source-owners", paste0(task_id, ".json"))
}
# }}}

# Reconstruct only evidence actually present in an old task. Standard DRS names
# encode field/model/member identity; version-bearing saved IDs encode version.
# Unrecorded legacy metadata remains missing instead of inheriting new claims.
# source_recovery__legacy_owner {{{
source_recovery__legacy_owner <- function(task, request) {
    owner <- request
    owner$identity[] <- NA_character_
    owner$identity$title <- state__chr1(task$filename)
    filename <- store__drs_file_name(task$filename)
    if (!is.na(filename)) {
        pieces <- strsplit(filename, "_", fixed = TRUE)[[1L]]
        fields <- c(
            "variable_id",
            "table_id",
            "source_id",
            "experiment_id",
            "variant_label",
            "grid_label"
        )
        owner$identity[fields] <- as.list(pieces[seq_along(fields)])
    }
    ids <- c(state__chr1(task$dataset_id), state__chr1(task$esgf_id))
    versions <- ids[!is.na(ids) & grepl("[.]v[0-9]+([.]|[|]|$)", ids)]
    versions <- unique(sub("^.*[.]v([0-9]+)([.]|[|]|$).*$", "\\1", versions))
    if (length(versions) == 1L) {
        owner$identity$version <- versions[[1L]]
    }
    for (name in intersect(names(owner$identity), names(task))) {
        value <- state__chr1(task[[name]])
        if (!is.na(value)) owner$identity[[name]] <- value
    }
    owner
}
# }}}

# A candidate URL and saved task identifiers must corroborate the owner record.
# Legacy tasks with no receipt are adopted only from their original record and
# endpoint; DRS names or matching directory names alone never grant ownership.
# source_recovery__select {{{
source_recovery__select <- function(
    downloader,
    request,
    file,
    overwrite = FALSE,
    target = NULL
) {
    tasks <- data.table::as.data.table(downloader$tasks())
    # A registered local artifact can only adopt the task that produced its
    # exact physical path; another eligible task cannot relabel those bytes.
    if (!is.null(target) && nrow(tasks)) {
        paths <- vapply(tasks$target_path, store_normalize_path, character(1L))
        tasks <- tasks[paths == store_normalize_path(target)]
    }
    if (!nrow(tasks)) {
        return(NULL)
    }
    candidates <- priv(downloader)$read_table("download_candidate")
    for (index in rev(seq_len(nrow(tasks)))) {
        task <- tasks[index]
        urls <- candidates$url[candidates$task_id == task$task_id[[1L]]]
        urls <- unique(urls[!is.na(urls) & nzchar(urls)])
        if (
            !length(urls) ||
                !identical(state__chr1(task$filename), request$filename)
        ) {
            next
        }
        owner_path <- source_recovery__owner_path(
            downloader$manifest,
            task$task_id[[1L]]
        )
        owner <- source__read_json_or_null(owner_path)
        if (!is.null(owner)) {
            # JSON nulls represent missing source evidence, not a distinct
            # identity. Restore the descriptor's scalar missing-value contract.
            owner$request <- source_recovery__normalize(owner$request)

            if (
                !identical(owner$task_id, task$task_id[[1L]]) ||
                    !identical(owner$session_id, task$session_id[[1L]]) ||
                    !source_recovery__compatible(request, owner$request)
            ) {
                next
            }
            original <- owner$request
            # Every actual candidate must belong to the saved request. Verified
            # replicas may be selected through their identical publisher hash.
            if (is.na(original$checksum) && !all(urls == original$endpoint)) {
                next
            }
        } else {
            selected <- state__chr1(task$selected_url)
            if (
                !identical(state__chr1(task$file_key), request$file_key) ||
                    !all(urls == request$endpoint) ||
                    (!is.na(selected) &&
                        !identical(selected, request$endpoint)) ||
                    !identical(
                        state__chr1(task$dataset_id),
                        state__chr1(file$dataset_id)
                    )
            ) {
                next
            }
            saved_id <- state__chr1(task$esgf_id)
            if (
                !is.na(saved_id) &&
                    !identical(saved_id, state__chr1(file$esgf_id))
            ) {
                next
            }
            original <- source_recovery__legacy_owner(task, request)
            if (!source_recovery__compatible(request, original)) next
        }
        # Legacy complete targets without a byte-producing receipt cannot be
        # certified by hashing them for the first time during adoption.
        if (
            is.na(request$checksum) &&
                file.exists(task$target_path[[1L]]) &&
                (is.na(state__chr1(task$transfer_sha256)) ||
                    !isTRUE(task$transfer_complete[[1L]]))
        ) {
            next
        }
        expected <- state__chr1(task$checksum)
        algorithm <- tolower(state__chr1(task$checksum_type))
        if (
            !is.na(request$checksum) &&
                (!identical(tolower(expected), request$checksum) ||
                    !identical(algorithm, request$checksum_type))
        ) {
            next
        }
        if (is.na(request$checksum) && !is.na(expected)) {
            next
        }
        # Reject an edited retained generation before Downloader can requeue an
        # error task and overwrite its target. Explicit recomputation instead
        # selects a fresh task/target, preserving old final bytes and evidence.
        task_target <- task$target_path[[1L]]
        if (file.exists(task_target)) {
            saved_hash <- state__chr1(task$transfer_sha256)
            intact <- if (!is.na(saved_hash)) {
                source_recovery__file_ok(
                    task_target,
                    saved_hash,
                    bytes = task$transfer_bytes[[1L]]
                )
            } else if (!is.na(request$checksum)) {
                source_recovery__file_ok(
                    task_target,
                    request$checksum,
                    request$checksum_type,
                    ignore_case = TRUE
                )
            } else {
                FALSE
            }
            if (!isTRUE(intact)) {
                if (isTRUE(overwrite)) {
                    next
                }
                source_recovery__error(
                    "source_changed: retained native source integrity failed",
                    task_target
                )
            }
        }
        return(list(task = task, owner = original))
    }
    NULL
}
# }}}

# Hold the source lifecycle lock from Downloader construction through disconnect.
# Network recovery and offline adoption share exclusion and connection lifetime.
# source_recovery__with_downloader {{{
source_recovery__with_downloader <- function(manifest, config, read) {
    dir.create(dirname(manifest), recursive = TRUE, showWarnings = FALSE)
    release <- manifest_acquire_lock(
        file.path(dirname(manifest), "source-transfer"),
        timeout = 5
    )
    downloader <- NULL
    on.exit(
        {
            if (!is.null(downloader)) {
                priv(downloader)$disconnect_manifest()
            }
            release()
        },
        add = TRUE
    )
    args <- if (file.exists(manifest)) {
        config[setdiff(names(config), c("dest", "temp"))]
    } else {
        config
    }
    args$manifest <- manifest
    downloader <- do.call(Downloader$new, args)
    read(downloader)
}
# }}}

# Build the same exact receipt from a completed actual task in either workflow.
# A local SHA remains separate from publisher verification; the caller validates
# the saved task's producer checkpoint before treating the receipt as reusable.
# source_recovery__task_receipt {{{
source_recovery__task_receipt <- function(file, task, manifest, path, owner) {
    task <- as.data.frame(task)
    request <- source_recovery__describe(file)
    local_sha256 <- checksum_file(path)
    publisher_verified <- !is.na(request$checksum) &&
        source_recovery__file_ok(
            path,
            request$checksum,
            request$checksum_type,
            sha256 = local_sha256,
            ignore_case = TRUE
        )
    if (!is.na(request$checksum) && !publisher_verified) {
        stop(
            "HTTPServer publisher checksum verification failed.",
            call. = FALSE
        )
    }
    list(
        schema = "epwshiftr-source-receipt-v1",
        request = request,
        owner = owner,
        manifest = store_normalize_path(manifest),
        session_id = state__chr1(task$session_id),
        task_id = state__chr1(task$task_id),
        source_url = state__chr1(task$selected_url),
        final_url = state__chr1(task$transfer_final_url),
        path = store_normalize_path(path),
        bytes = as.double(file.info(path)$size),
        local_sha256 = local_sha256,
        checksum_verified = publisher_verified,
        verification_method = if (publisher_verified) {
            "publisher-checksum"
        } else {
            "local-sha256"
        },
        task = as.list(task[1L, , drop = FALSE])
    )
}
# }}}

# Recover saved producer proof for generic Store downloads without any network
# access. Filename-only legacy artifacts remain insufficient when their exact
# Downloader task has no completed GET checkpoint or publisher content proof.
# source_recovery__downloaded_receipt {{{
source_recovery__downloaded_receipt <- function(
    store,
    file,
    path,
    metadata,
    context
) {
    manifest <- state__chr1(metadata$download_manifest)
    if (is.na(manifest)) {
        manifest <- file.path(
            store$path,
            "downloads",
            "_downloader",
            "manifest.duckdb"
        )
    }
    if (!file.exists(manifest)) {
        return(NULL)
    }
    request <- source_recovery__describe(file)
    source_recovery__with_downloader(
        manifest,
        list(),
        function(downloader) {
            selected <- source_recovery__select(
                downloader,
                request,
                file,
                target = path
            )
            if (
                is.null(selected) ||
                    !selected$task$status[[1L]] %in% c("done", "skipped")
            ) {
                return(NULL)
            }
            task <- selected$task
            for (field in c("session_id", "task_id")) {
                saved <- state__chr1(metadata[[paste0("download_", field)]])
                if (
                    !is.na(saved) &&
                        !identical(saved, state__chr1(task[[field]]))
                ) {
                    return(NULL)
                }
            }
            receipt <- source_recovery__task_receipt(
                file,
                task,
                manifest,
                path,
                selected$owner
            )
            source_recovery__check(
                source_recovery__receipt_lineage(receipt),
                file,
                context
            )
            receipt
        }
    )
}
# }}}

# Recover one exact task under a lock held from construction through connection
# close. The outer source lock is separate from Downloader's reentrant operation
# lock, so internal manifest writes retain their existing lock contract.
# source_recovery__download {{{
source_recovery__download <- function(
    file,
    config,
    overwrite = FALSE,
    reporter = NULL
) {
    request <- source_recovery__describe(file)
    if (is.na(request$endpoint)) {
        stop(
            "HTTPServer download URL is not available for this file record.",
            call. = FALSE
        )
    }
    legacy <- attr(config, "legacy_manifests", exact = TRUE)
    manifests <- unique(c(config$manifest, legacy))
    manifests <- c(manifests[file.exists(manifests)], config$manifest)
    manifests <- unique(manifests)
    # Each candidate is inspected and executed under its own lifetime lock;
    # returning NULL preserves ineligible history before trying another location.
    recover <- function(manifest, create) {
        source_recovery__with_downloader(
            manifest,
            config,
            function(downloader) {
                selected <- source_recovery__select(
                    downloader,
                    request,
                    file,
                    overwrite
                )
                if (is.null(selected) && !create) {
                    return(NULL)
                }
                if (is.null(selected)) {
                    plan <- store__download_plan_rows(file)
                    data.table::set(
                        plan,
                        j = "checksum",
                        value = request$checksum
                    )
                    data.table::set(
                        plan,
                        j = "checksum_type",
                        value = if (is.na(request$checksum_type)) {
                            "sha256"
                        } else {
                            request$checksum_type
                        }
                    )
                    # Both session and destination distinguish a fresh request from
                    # unrelated or unverifiable retained data, including orphan finals.
                    generation <- basename(tempfile("recovery-"))
                    data.table::set(
                        plan,
                        j = "subdir",
                        value = file.path(
                            "source-recovery",
                            source_recovery__key(request),
                            generation
                        )
                    )
                    session <- downloader$enqueue(
                        plan,
                        session_label = "source-http-fallback"
                    )
                    task <- data.table::as.data.table(downloader$tasks(
                        session_id = session
                    ))
                    selected <- list(task = task, owner = request)
                }
                task <- selected$task
                stopifnot(nrow(task) == 1L)
                owner_path <- source_recovery__owner_path(
                    manifest,
                    task$task_id[[1L]]
                )
                if (!file.exists(owner_path)) {
                    store_write_json_atomic(
                        list(
                            schema = "epwshiftr-source-owner-v1",
                            request = selected$owner,
                            session_id = task$session_id[[1L]],
                            task_id = task$task_id[[1L]]
                        ),
                        owner_path,
                        auto_unbox = TRUE,
                        na = "null",
                        null = "null"
                    )
                }
                # Workflow callbacks remain an adapter concern; execution still uses the
                # existing synchronous transport and only this selected task.
                unbind <- if (!is.null(reporter)) {
                    shift_run__download_reporter_bind(
                        downloader,
                        reporter,
                        role = "HTTP fallback",
                        variables = 1L,
                        nested = TRUE
                    )
                } else {
                    NULL
                }
                if (!is.null(unbind)) {
                    on.exit(unbind(), add = TRUE)
                }
                # The selected legacy manifest may use a different saved temp directory.
                # Announce only this exact transfer to the pool, without opening its
                # locked DuckDB manifest or exposing unrelated historical task growth.
                progress_path <- attr(config, "source_progress", exact = TRUE)
                if (!is.null(progress_path)) {
                    store_write_json_atomic(
                        list(
                            schema = "epwshiftr-source-progress-v1",
                            manifest = downloader$manifest,
                            temp = downloader$config$temp,
                            task_id = task$task_id[[1L]],
                            target_path = task$target_path[[1L]]
                        ),
                        progress_path,
                        auto_unbox = TRUE,
                        na = "null",
                        null = "null"
                    )
                }
                tasks <- downloader$resume(
                    session_id = task$session_id[[1L]],
                    task_id = task$task_id[[1L]],
                    progress = is.null(reporter) &&
                        isTRUE(attr(config, "progress")),
                    overwrite = overwrite,
                    resume = TRUE
                )
                stopifnot(
                    nrow(tasks) == 1L,
                    identical(tasks$task_id, task$task_id)
                )
                if (!tasks$status[[1L]] %in% c("done", "skipped")) {
                    stop(
                        paste(
                            "HTTPServer download failed:",
                            tasks$last_error[[1L]]
                        ),
                        call. = FALSE
                    )
                }
                verified <- downloader$verify(
                    session_id = task$session_id[[1L]],
                    task_id = task$task_id[[1L]]
                )
                if (
                    nrow(verified) != 1L || !isTRUE(verified$checksum_ok[[1L]])
                ) {
                    stop(
                        "HTTPServer publisher checksum verification failed.",
                        call. = FALSE
                    )
                }
                path <- tasks$target_path[[1L]]
                bytes <- as.double(file.info(path)$size)
                expected_size <- suppressWarnings(as.double(file$size[[1L]]))
                if (
                    length(expected_size) == 1L &&
                        !is.na(expected_size) &&
                        bytes != expected_size
                ) {
                    stop(
                        "HTTPServer source length verification failed.",
                        call. = FALSE
                    )
                }
                receipt <- source_recovery__task_receipt(
                    file,
                    tasks,
                    manifest,
                    path,
                    selected$owner
                )
                list(path = path, manifest = manifest, receipt = receipt)
            }
        )
    }
    # Inspect every existing candidate (canonical first, then legacy) before
    # creating a new task. Only create on the first pass when config$manifest is
    # the sole/last entry; otherwise fall back to creating after legacy checks.
    for (manifest in manifests) {
        result <- recover(
            manifest,
            create = identical(manifest, config$manifest) &&
                identical(manifest, tail(manifests, 1L))
        )
        if (!is.null(result)) return(result)
    }
    recover(config$manifest, create = TRUE)
}
# }}}

# A verified native transfer may satisfy several replica catalogue requests.
# Preserve its actual owner/task while attaching each caller's own descriptor.
# source_recovery__receipt_for {{{
source_recovery__receipt_for <- function(file, receipt) {
    request <- source_recovery__describe(file)
    if (!source_recovery__compatible(request, receipt$owner)) {
        stop(
            "Source receipt does not satisfy this catalogue request.",
            call. = FALSE
        )
    }
    receipt$request <- request
    receipt
}
# }}}

# Validate a reader's exact request receipt before linking its native file to
# this Store. Locally calculated hashes and publisher verification remain
# separate facts in the persisted source reference consumed on later readback.
# source_recovery__register {{{
source_recovery__register <- function(store, file, receipt) {
    request <- source_recovery__describe(file)
    if (
        !identical(request, receipt$request) ||
            !source_recovery__compatible(request, receipt$owner)
    ) {
        stop(
            "Source receipt does not belong to the requesting catalogue record.",
            call. = FALSE
        )
    }
    path <- receipt$path
    if (!source_recovery__file_ok(path, receipt$local_sha256)) {
        stop(
            "Source receipt local content hash does not match its native file.",
            call. = FALSE
        )
    }
    root <- store_normalize_path(store$path)
    inside <- startsWith(
        store_normalize_path(path),
        paste0(sub("/+$", "", root), "/")
    )
    # The small source reference is store-owned even for external shared bytes.
    reference <- list(
        schema = "epwshiftr-external-download-reference-v1",
        file_key = request$file_key,
        logical_file_id = receipt$task$logical_file_id[[1L]],
        source_url = receipt$source_url,
        checksum_type = request$checksum_type,
        checksum = request$checksum,
        checksum_verified_by_reader = receipt$checksum_verified,
        bytes = receipt$bytes,
        cache_path = receipt$path,
        cache_manifest = receipt$manifest,
        request = request,
        owner = receipt$owner,
        session_id = receipt$session_id,
        task_id = receipt$task_id,
        final_url = receipt$final_url,
        local_sha256 = receipt$local_sha256,
        verification_method = receipt$verification_method
    )
    # Address immutable source facts, excluding mutable task scheduling fields.
    reference_path <- file.path(
        root,
        "sources",
        paste0(
            "pool-download-",
            state__hash(request$file_key),
            "-",
            state__hash(reference),
            ".json"
        )
    )
    previous <- if (file.exists(reference_path)) {
        jsonlite::read_json(reference_path)
    } else {
        NULL
    }
    if (
        !identical(
            jsonlite::toJSON(
                previous,
                auto_unbox = TRUE,
                digits = NA,
                null = "null"
            ),
            jsonlite::toJSON(
                reference,
                auto_unbox = TRUE,
                digits = NA,
                na = "null",
                null = "null"
            )
        )
    ) {
        store_write_json_atomic(
            reference,
            reference_path,
            auto_unbox = TRUE,
            digits = NA,
            na = "null",
            null = "null"
        )
    }
    store$register_artifact(
        kind = "source",
        path = reference_path,
        role = "source",
        project = "CMIP6",
        query_id = file$query_id[[1L]],
        file_key = request$file_key,
        source_url = receipt$source_url,
        metadata = list(
            external_download_reference = !inside,
            source_receipt = receipt
        )
    )
    if (inside) {
        artifact_id <- store$register_artifact(
            kind = "netcdf",
            path = path,
            role = "download",
            project = "CMIP6",
            query_id = file$query_id[[1L]],
            file_key = request$file_key,
            source_url = receipt$source_url,
            checksum = receipt$local_sha256,
            checksum_type = "sha256",
            metadata = list(
                filename = request$filename,
                source_receipt = receipt
            )
        )
        row <- data.table::copy(file)
        data.table::set(
            row,
            j = "local_path",
            value = store_rel_path(path, root)
        )
        data.table::set(row, j = "local_artifact_id", value = artifact_id)
        store__replace_rows(
            store,
            "file_catalog",
            as.data.frame(row),
            "file_key"
        )
        store__sync_tracked_file_download(
            store,
            request$file_key,
            path,
            artifact_id
        )
    }
    invisible(reference)
}
# }}}

# Capture acquisition evidence before a payload can cross IPC or be published.
# A native local read is a new acquisition; downloaded bytes retain their exact
# task receipt rather than acquiring a fresh certificate from their pathname.
# source_recovery__attach {{{
source_recovery__attach <- function(value, file) {
    if (!is.null(value$payload$source_lineage)) {
        return(value)
    }
    opened <- value$opened
    receipt <- opened$download_receipt
    if (!is.null(receipt)) {
        receipt <- source_recovery__receipt_for(file, receipt)
    }
    # The exact transfer receipt already contains its native byte digest.
    local <- is.null(receipt) &&
        !is.null(opened$target) &&
        file.exists(opened$target)
    value$payload$source_lineage <- list(
        schema = "epwshiftr-source-lineage-v1",
        request = source_recovery__describe(file),
        access_method = opened$access_method,
        target = opened$target,
        receipt = receipt,
        native_sha256 = if (local) checksum_file(opened$target) else NULL,
        native_bytes = if (local) {
            as.double(file.info(opened$target)$size)
        } else {
            NULL
        }
    )
    value
}
# }}}

# JSON nulls are absence, with the same scalar contract as catalogue columns.
# source_recovery__normalize {{{
source_recovery__normalize <- function(request) {
    if (!is.list(request)) {
        return(NULL)
    }
    request$identity <- lapply(request$identity, state__chr1)
    for (name in c(
        "file_key",
        "endpoint",
        "filename",
        "checksum_type",
        "checksum"
    )) {
        request[[name]] <- state__chr1(request[[name]])
    }
    request
}
# }}}

# Fail only the touched request, retaining the artifact and identifying whether
# evidence is absent, contradicts ownership, or no longer matches saved bytes.
# source_recovery__error {{{
source_recovery__error <- function(reason, context) {
    cli::cli_abort(
        paste0(
            reason,
            ": ",
            context,
            ". Recompute this extraction with overwrite = TRUE after checking its source."
        ),
        class = "epwshiftr_source_lineage_error"
    )
}
# }}}

# Check the current publisher constraint against content evidence already bound
# to the saved acquisition. An algorithm absent from saved proof needs intact
# native bytes; checking it never changes historical publisher verification.
# source_recovery__current_content {{{
source_recovery__current_content <- function(wanted, proof, context) {
    if (is.na(wanted$checksum)) {
        return(invisible(TRUE))
    }
    sha256 <- state__chr1(proof$sha256)
    if (identical(wanted$checksum_type, "sha256") && !is.na(sha256)) {
        if (!identical(wanted$checksum, sha256)) {
            source_recovery__error(
                "source conflict with current publisher checksum",
                context
            )
        }
        return(invisible(TRUE))
    }
    if (
        isTRUE(proof$publisher_verified) &&
            identical(wanted$checksum_type, proof$checksum_type) &&
            identical(wanted$checksum, proof$checksum)
    ) {
        return(invisible(TRUE))
    }
    path <- state__chr1(proof$path)
    if (
        !is.na(sha256) &&
            !is.na(path) &&
            file.exists(path) &&
            !is.null(proof$bytes) &&
            !is.na(proof$bytes)
    ) {
        # A changed native file cannot validate the old extraction's values.
        if (!source_recovery__file_ok(path, sha256, bytes = proof$bytes)) {
            source_recovery__error(
                "source_changed: retained native content differs",
                context
            )
        }
        if (
            !source_recovery__file_ok(
                path,
                wanted$checksum,
                wanted$checksum_type,
                ignore_case = TRUE
            )
        ) {
            source_recovery__error(
                "source conflict with current publisher checksum",
                context
            )
        }
        return(invisible(TRUE))
    }
    source_recovery__error(
        "insufficient evidence for current publisher checksum",
        context
    )
}
# }}}

# Validate an immutable acquisition snapshot without requiring its native file
# or remote node to remain available. Artifact/cache integrity is checked by
# its caller, independently of the publisher content verification recorded here.
# source_recovery__check {{{
source_recovery__check <- function(lineage, file, context) {
    if (
        !is.list(lineage) ||
            !identical(lineage$schema, "epwshiftr-source-lineage-v1") ||
            is.null(lineage$request) ||
            is.null(lineage$access_method) ||
            is.null(lineage$target)
    ) {
        source_recovery__error("insufficient source lineage", context)
    }
    wanted <- source_recovery__describe(file)
    saved <- source_recovery__normalize(lineage$request)
    if (!source_recovery__compatible(wanted, saved)) {
        source_recovery__error("source conflict in saved lineage", context)
    }
    receipt <- lineage$receipt
    if (!is.null(receipt)) {
        owner <- source_recovery__normalize(receipt$owner)
        selected <- source_recovery__normalize(receipt$request)
        if (
            is.null(owner) ||
                is.null(selected) ||
                !source_recovery__compatible(wanted, owner) ||
                !source_recovery__compatible(wanted, selected)
        ) {
            source_recovery__error("source conflict in saved receipt", context)
        }
        # Publisher-qualified complete files can predate any GET. Leave their
        # unknown producer URL absent; GET-based proof still needs its actual URL.
        # The per-request descriptor may change when these bytes serve another
        # valid request. The owner retains the original publisher expectation.
        publisher <- isTRUE(receipt$checksum_verified) &&
            !is.na(owner$checksum) &&
            owner$checksum_type %in% c("sha256", "md5")
        required <- c("task_id", "session_id", "local_sha256")
        if (!publisher) {
            required <- c(required, "source_url")
        }
        known <- function(x) !is.na(state__chr1(x))
        if (
            !all(vapply(receipt[required], known, logical(1L))) ||
                is.null(receipt$bytes) ||
                is.na(receipt$bytes)
        ) {
            source_recovery__error(
                "insufficient source receipt evidence",
                context
            )
        }
        # A locally computed hash alone cannot certify a legacy final file.
        # New GET checkpoints and verified publisher checksums are byte-linked.
        transfer <- receipt$task
        bound <- isTRUE(transfer$transfer_complete) &&
            identical(
                state__chr1(transfer$transfer_sha256),
                receipt$local_sha256
            ) &&
            identical(
                as.double(transfer$transfer_bytes),
                as.double(receipt$bytes)
            )
        if (!publisher && !bound) {
            source_recovery__error(
                "insufficient saved producer evidence",
                context
            )
        }
        source_recovery__current_content(
            wanted,
            list(
                publisher_verified = publisher,
                checksum_type = owner$checksum_type,
                checksum = owner$checksum,
                sha256 = receipt$local_sha256,
                bytes = receipt$bytes,
                path = receipt$path
            ),
            context
        )
    } else if (!is.null(lineage$native_sha256)) {
        if (is.null(lineage$native_bytes) || is.na(lineage$native_bytes)) {
            source_recovery__error(
                "insufficient native source evidence",
                context
            )
        }
    } else if (!identical(lineage$access_method, "OPeNDAP")) {
        source_recovery__error("insufficient acquisition evidence", context)
    }
    # Native/OPeNDAP selection keeps its original acquisition semantics. A new
    # content constraint needs additional byte evidence; unchanged catalogue
    # expectations do not require fetching whole files for subset readers.
    changed_content <- !is.na(wanted$checksum) &&
        (is.na(saved$checksum) ||
            !identical(wanted$checksum_type, saved$checksum_type) ||
            !identical(wanted$checksum, saved$checksum))
    if (is.null(receipt) && changed_content) {
        source_recovery__current_content(
            wanted,
            list(
                publisher_verified = FALSE,
                checksum_type = saved$checksum_type,
                checksum = saved$checksum,
                sha256 = lineage$native_sha256,
                bytes = lineage$native_bytes,
                path = lineage$target
            ),
            context
        )
    }
    # DAP reads without publisher content identity retain the actual endpoint;
    # a current catalogue label cannot turn another endpoint into a replica.
    if (
        identical(lineage$access_method, "OPeNDAP") &&
            is.na(wanted$checksum) &&
            !identical(
                state__chr1(lineage$target),
                state__chr1(file$url_opendap)
            )
    ) {
        source_recovery__error("source conflict in OPeNDAP endpoint", context)
    }
    invisible(lineage)
}
# }}}

# Compare retained artifact bytes against their original saved digest and size.
# Never recompute an edited artifact into a replacement certificate on readback.
# source_recovery__artifact_check {{{
source_recovery__artifact_check <- function(artifact, path, context) {
    if (
        nrow(artifact) != 1L ||
            is.na(state__chr1(artifact$checksum)) ||
            !state__chr1(artifact$checksum_type) %in% c("md5", "sha256") ||
            is.na(artifact$size[[1L]])
    ) {
        source_recovery__error(
            "insufficient artifact integrity evidence",
            context
        )
    }
    if (
        !source_recovery__file_ok(
            path,
            artifact$checksum[[1L]],
            artifact$checksum_type[[1L]],
            bytes = artifact$size[[1L]],
            ignore_case = TRUE
        )
    ) {
        source_recovery__error(
            "source_changed: retained artifact bytes differ",
            context
        )
    }
    invisible(TRUE)
}
# }}}

# Add a contextual extraction gate while leaving generic subset-cache utilities
# usable for metadata and native windows. Explicit replacement preserves a copy
# of both the rejected cache and its old sidecar before generating new values.
# source_recovery__cache_read {{{
source_recovery__cache_read <- function(path, file, overwrite = FALSE) {
    if (!file.exists(path)) {
        return(NULL)
    }
    checked <- tryCatch(
        {
            sidecar <- paste0(path, ".json")
            integrity <- source__read_json_or_null(sidecar, simplify = FALSE)
            if (!is.list(integrity) || is.na(state__chr1(integrity$sha256))) {
                source_recovery__error(
                    "insufficient cache integrity evidence",
                    path
                )
            }
            payload <- store__extract_cache_read(path)
            if (is.null(payload)) {
                source_recovery__error(
                    "source_changed: invalid extraction cache",
                    path
                )
            }
            source_recovery__check(payload$source_lineage, file, path)
            payload
        },
        error = identity
    )
    if (!inherits(checked, "error")) {
        return(checked)
    }
    if (!isTRUE(overwrite)) {
        stop(checked)
    }
    retained <- paste0(path, ".retained-", checksum_file(path))
    if (!file.exists(retained)) {
        file.copy(path, retained)
    }
    sidecar <- paste0(path, ".json")
    if (file.exists(sidecar) && !file.exists(paste0(retained, ".json"))) {
        file.copy(sidecar, paste0(retained, ".json"))
    }
    NULL
}
# }}}

# A catalogued local path is a retained acquisition, not a new unverified read.
# Old records can be recovered with saved publisher content proof; absence of
# both a receipt and that proof requires recomputation, preserving the file.
# source_recovery__local_open {{{
source_recovery__local_open <- function(store, file, path) {
    artifacts <- store$query("SELECT * FROM artifact")
    artifact <- artifacts[
        artifacts$artifact_id %in% file$local_artifact_id,
        ,
        drop = FALSE
    ]
    context <- paste("file", state__chr1(file$file_key), "local source", path)
    source_recovery__artifact_check(artifact, path, context)
    if (
        !identical(artifact$file_key[[1L]], state__chr1(file$file_key)) ||
            !identical(
                store_abs_path(artifact$relative_path[[1L]], store$path),
                path
            )
    ) {
        source_recovery__error(
            "source conflict in local artifact association",
            context
        )
    }
    metadata <- tryCatch(
        jsonlite::fromJSON(
            artifact$metadata_json[[1L]],
            simplifyVector = FALSE
        ),
        error = function(e) NULL
    )
    # An available checkpoint cannot override contradictory artifact ownership.
    # Missing artifact metadata can still be reconstructed from that checkpoint.
    request <- source_recovery__describe(file)
    saved_endpoint <- state__chr1(artifact$source_url)
    if (
        is.na(request$checksum) &&
            !is.na(saved_endpoint) &&
            !identical(saved_endpoint, request$endpoint)
    ) {
        source_recovery__error(
            "source conflict in local source endpoint",
            context
        )
    }
    receipt <- metadata$source_receipt
    if (!is.list(receipt)) {
        receipt <- NULL
    }
    if (is.null(receipt)) {
        receipt <- source_recovery__downloaded_receipt(
            store,
            file,
            path,
            metadata,
            context
        )
    }
    if (is.null(receipt)) {
        if (
            is.na(request$checksum) ||
                !source_recovery__file_ok(
                    path,
                    request$checksum,
                    request$checksum_type,
                    ignore_case = TRUE
                ) ||
                !identical(state__chr1(artifact$source_url), request$endpoint)
        ) {
            source_recovery__error("insufficient local source lineage", context)
        }
    } else {
        source_recovery__check(
            source_recovery__receipt_lineage(receipt),
            file,
            context
        )
        if (
            !source_recovery__file_ok(
                path,
                receipt$local_sha256,
                bytes = receipt$bytes
            )
        ) {
            source_recovery__error(
                "source_changed: native receipt bytes differ",
                context
            )
        }
    }
    opened <- store__open_dataset(path, "local")
    opened$download_receipt <- receipt
    opened
}
# }}}

# Read the small sidecar at shared-prefetch gates without deserializing values.
# This is extraction-specific; arbitrary generic cache receipts stay valid.
# source_recovery__cache_available {{{
source_recovery__cache_available <- function(path, file) {
    if (!store__extract_cache_available(path)) {
        return(FALSE)
    }
    record <- source__read_json_or_null(paste0(path, ".json"))
    tryCatch(
        {
            source_recovery__check(record$source_lineage, file, path)
            TRUE
        },
        error = function(e) FALSE
    )
}
# }}}

# vim: fdm=marker :
