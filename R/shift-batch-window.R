# Divide one physical file's native axis at calendar-month boundaries. The
# next month's first instant closes the preceding window, which also includes
# day 30 of February in a 360-day calendar without inventing a POSIX date.
# shift_batch_window__windows {{{
shift_batch_window__windows <- function(axis, acquisition, consumer_count) {
    checkmate::assert_count(consumer_count, positive = TRUE)
    selected <- cf_time__range_indices(
        axis$values,
        axis$coordinates,
        c(acquisition$time_start[[1L]], acquisition$time_stop[[1L]])
    )
    if (!length(selected)) {
        return(data.table::data.table())
    }
    coordinates <- axis$coordinates[selected, , drop = FALSE]
    month <- as.integer(coordinates$cf_year) *
        12L +
        as.integer(coordinates$cf_month) -
        1L
    first <- which(!duplicated(month))
    last <- c(first[-1L] - 1L, length(selected))
    # Four distinct source cells per consumer is the worst supported spatial
    # method. Bound both output rows and the reader's 4096 source requests.
    worst_points <- 4L * consumer_count
    if (worst_points > 4096L) {
        cli::cli_abort(
            "The acquisition exceeds the bounded source-cell limit; split the site collection.",
            call = NULL
        )
    }
    max_steps <- max(
        1L,
        min(
            # The reader applies the shared value cap to each actual spatial
            # group. Do not limit single-cell reads to four-cell time lengths.
            DATASET_REQUEST_MAX_VALUES,
            200000L %/% consumer_count,
            max(1L, 250000L %/% worst_points) *
                max(1L, 4096L %/% worst_points)
        )
    )
    if (any(last - first + 1L > max_steps)) {
        cli::cli_abort(
            "One native month exceeds the bounded multi-site read; split the site collection.",
            call = NULL
        )
    }
    group <- integer(length(first))
    group_index <- 1L
    used <- 0L
    for (index in seq_along(first)) {
        count <- last[[index]] - first[[index]] + 1L
        if (used && used + count > max_steps) {
            group_index <- group_index + 1L
            used <- 0L
        }
        group[[index]] <- group_index
        used <- used + count
    }
    group_first <- which(!duplicated(group))
    group_last <- c(group_first[-1L] - 1L, length(group))
    start_month <- month[first[group_first]]
    next_month <- month[last[group_last]] + 1L
    start <- as.POSIXct(
        sprintf(
            "%04d-%02d-01",
            start_month %/% 12L,
            start_month %% 12L + 1L
        ),
        tz = "UTC"
    )
    stop <- as.POSIXct(
        sprintf(
            "%04d-%02d-01",
            next_month %/% 12L,
            next_month %% 12L + 1L
        ),
        tz = "UTC"
    )
    # Adjacent closed windows assign their shared boundary to the earlier
    # window. This prevents duplicate native timestamps after recovery.
    if (length(start) > 1L) {
        start[-1L] <- start[-1L] + 1
    }
    start <- pmax(start, acquisition$time_start[[1L]])
    stop <- pmin(stop, acquisition$time_stop[[1L]])
    windows <- data.table::data.table(
        time_start = start,
        time_stop = stop,
        first_index = selected[first[group_first]],
        last_index = selected[last[group_last]]
    )
    data.table::set(
        windows,
        j = "window_id",
        value = vapply(
            seq_len(nrow(windows)),
            function(index) {
                state__hash(
                    acquisition$acquisition_id[[1L]],
                    windows$first_index[[index]],
                    windows$last_index[[index]]
                )
            },
            character(1L)
        )
    )
    windows
}
# }}}

# Build the content-addressed filename for one consumer chunk in a window.
# shift_batch_window__chunk_filename {{{
shift_batch_window__chunk_filename <- function(identity, demand_id) {
    paste0(
        state__hash("shared-consumer-chunk-v1", identity, demand_id),
        ".rds"
    )
}
# }}}

# Keep each completed native window behind a SHA-256 receipt. A missing receipt
# is an interrupted write, while a checksum mismatch is an error that must not
# silently replace evidence or contaminate child extraction caches.
# shift_batch_window__window_read {{{
shift_batch_window__window_read <- function(path, identity, demand_ids) {
    receipt_path <- paste0(path, ".json")
    if (!file.exists(receipt_path)) {
        return(NULL)
    }
    receipt <- tryCatch(
        jsonlite::read_json(receipt_path, simplifyVector = FALSE),
        error = base::identity
    )
    if (
        inherits(receipt, "error") ||
            !is.list(receipt) ||
            !identical(receipt$identity, identity) ||
            !dir.exists(path) ||
            !is.list(receipt$chunks) ||
            anyDuplicated(vapply(
                receipt$chunks,
                `[[`,
                character(1L),
                "demand_id"
            )) >
                0L
    ) {
        cli::cli_abort(
            "A shared acquisition window has an invalid receipt or checksum.",
            class = "epwshiftr_shared_cache_error"
        )
    }
    receipt_ids <- vapply(
        receipt$chunks,
        `[[`,
        character(1L),
        "demand_id"
    )
    # A complete receipt for a larger group can serve a smaller set of
    # uncached consumers. Do not hash unrelated chunks on that recovery path.
    if (!all(as.character(demand_ids) %in% receipt_ids)) {
        return(NULL)
    }
    selected <- receipt$chunks[match(as.character(demand_ids), receipt_ids)]
    chunks <- stats::setNames(
        vapply(
            selected,
            function(chunk) {
                expected <- shift_batch_window__chunk_filename(
                    identity,
                    chunk$demand_id
                )
                file <- file.path(path, expected)
                if (
                    !identical(chunk$file, expected) ||
                        !file.exists(file) ||
                        !identical(
                            chunk$sha256,
                            store_hash_file(file, "sha256")
                        )
                ) {
                    cli::cli_abort(
                        "A shared acquisition window has an invalid receipt or checksum.",
                        class = "epwshiftr_shared_cache_error"
                    )
                }
                file
            },
            character(1L)
        ),
        as.character(demand_ids)
    )
    chunks
}
# }}}

# Split one bounded multi-site result once, then publish small per-consumer
# chunks. The receipt is written last so interrupted windows cannot seed any
# child cache, and reconstruction needs only one site's chunks in memory.
# shift_batch_window__window_write {{{
shift_batch_window__window_write <- function(
    path,
    identity,
    values,
    demand_ids
) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    if (dir.exists(path)) {
        # Preserve an interrupted publication for diagnosis. Completed
        # windows are verified and returned before this writer is called.
        interrupted <- tempfile(
            pattern = paste0(basename(path), "-interrupted-"),
            tmpdir = dirname(path)
        )
        if (!file.rename(path, interrupted)) {
            cli::cli_abort(
                "Could not preserve an interrupted shared window.",
                call = NULL
            )
        }
        receipt_path <- paste0(path, ".json")
        if (
            file.exists(receipt_path) &&
                !file.rename(receipt_path, paste0(interrupted, ".json"))
        ) {
            cli::cli_abort(
                "Could not preserve the previous shared receipt.",
                call = NULL
            )
        }
    }
    dir.create(path)
    value_groups <- split(values, by = "demand_id", keep.by = TRUE)
    sources <- attr(values, "grid_sources", exact = TRUE)
    source_groups <- split(sources, by = "demand_id", keep.by = TRUE)
    chunks <- lapply(as.character(demand_ids), function(demand_id) {
        filename <- shift_batch_window__chunk_filename(identity, demand_id)
        target <- file.path(path, filename)
        temporary <- tempfile(pattern = "chunk-", tmpdir = path)
        on.exit(if (file.exists(temporary)) unlink(temporary), add = TRUE)
        payload <- list(
            data = shift_stage__coalesce(value_groups[[demand_id]], values[0L]),
            grid_sources = shift_stage__coalesce(
                source_groups[[demand_id]],
                sources[0L]
            )
        )
        saveRDS(payload, temporary, version = 3L, compress = FALSE)
        sha <- store_hash_file(temporary, "sha256")
        if (!file.rename(temporary, target)) {
            cli::cli_abort(
                "Could not publish a shared consumer chunk.",
                call = NULL
            )
        }
        list(demand_id = demand_id, file = filename, sha256 = sha)
    })
    receipt_path <- paste0(path, ".json")
    state__write_json_atomic(
        list(identity = identity, chunks = chunks),
        receipt_path,
        auto_unbox = TRUE,
        allow_copy = FALSE,
        error_message = "Could not publish the shared acquisition receipt."
    )
    stats::setNames(
        file.path(path, vapply(chunks, `[[`, character(1L), "file")),
        vapply(chunks, `[[`, character(1L), "demand_id")
    )
}
# }}}

# Persist the small native-axis facts needed to assemble verified windows when
# the source service is temporarily unavailable. The identity and content hash
# prevent a different consumer group from reusing these counts or boundaries.
# shift_batch_window__source_metadata {{{
shift_batch_window__source_metadata <- function(
    axis,
    acquisition,
    consumers,
    identity,
    units
) {
    requested <- unique(consumers[,
        c("requested_start", "requested_stop"),
        with = FALSE
    ])
    counts <- vapply(
        seq_len(nrow(requested)),
        function(index) {
            length(cf_time__range_indices(
                axis$values,
                axis$coordinates,
                c(
                    requested$requested_start[[index]],
                    requested$requested_stop[[index]]
                )
            ))
        },
        integer(1L)
    )
    match_index <- match(
        paste(consumers$requested_start, consumers$requested_stop),
        paste(requested$requested_start, requested$requested_stop)
    )
    list(
        identity = identity,
        windows = shift_batch_window__windows(
            axis,
            acquisition,
            nrow(consumers)
        ),
        units = units,
        available_counts = stats::setNames(
            counts[match_index],
            as.character(consumers$demand_id)
        ),
        actual_start = min(axis$values, na.rm = TRUE),
        actual_end = max(axis$values, na.rm = TRUE)
    )
}
# }}}

# Read a group's metadata only when its complete content still matches the
# saved hash; a missing manifest merely requires opening the original source.
# shift_batch_window__metadata_read {{{
shift_batch_window__metadata_read <- function(path, identity, demand_ids) {
    if (!file.exists(path)) {
        return(NULL)
    }
    record <- tryCatch(
        jsonlite::read_json(path, simplifyVector = FALSE),
        error = base::identity
    )
    data <- if (
        !inherits(record, "error") &&
            is.list(record) &&
            identical(record$identity, identity) &&
            !is.null(record$data)
    ) {
        tryCatch(state__value_from_json(record$data), error = base::identity)
    } else {
        NULL
    }
    if (
        inherits(record, "error") ||
            inherits(data, "error") ||
            !is.list(data) ||
            !identical(record$sha256, state__hash(data)) ||
            !data.table::is.data.table(data$windows) ||
            !all(
                as.character(demand_ids) %in%
                    names(data$available_counts)
            )
    ) {
        cli::cli_abort(
            "A shared acquisition has invalid source metadata.",
            class = "epwshiftr_shared_cache_error"
        )
    }
    data
}
# }}}

# Atomically publish the native-axis summary before any source-value window.
# Existing valid metadata is left untouched across interrupted attempts.
# shift_batch_window__metadata_write {{{
shift_batch_window__metadata_write <- function(path, identity, data) {
    payload <- list(
        identity = identity,
        data = state__value_to_json(data),
        sha256 = state__hash(data)
    )
    state__write_json_atomic(
        payload,
        path,
        auto_unbox = TRUE,
        null = "null",
        na = "null",
        digits = NA,
        allow_copy = FALSE,
        error_message = "Could not publish shared source metadata."
    )
    invisible(path)
}
# }}}

# Materialize one consumer in the existing site-extraction cache format. Child
# stores can then use their ordinary extraction task, provenance and resume
# logic without knowing that another site shared the source read.
# shift_batch_window__seed_consumer {{{
shift_batch_window__seed_consumer <- function(
    acquisition,
    consumer,
    pieces,
    metadata
) {
    wanted_id <- as.character(consumer$demand_id[[1L]])
    pieces <- Filter(
        function(piece) {
            !is.null(piece) && !is.null(piece[[wanted_id]])
        },
        pieces
    )
    if (!length(pieces)) {
        cli::cli_abort(
            "No shared windows cover the consumer's requested time.",
            call = NULL
        )
    }
    chunks <- lapply(pieces, function(piece) {
        payload <- tryCatch(
            readRDS(piece[[wanted_id]]),
            error = base::identity
        )
        if (
            inherits(payload, "error") ||
                !is.list(payload) ||
                !data.table::is.data.table(payload$data) ||
                !data.table::is.data.table(payload$grid_sources)
        ) {
            cli::cli_abort(
                "A shared consumer chunk has an invalid payload.",
                class = "epwshiftr_shared_cache_error"
            )
        }
        payload
    })
    values <- data.table::rbindlist(
        lapply(chunks, `[[`, "data"),
        use.names = TRUE
    )
    if (anyDuplicated(values$time)) {
        cli::cli_abort(
            "A shared acquisition has duplicate native times for one consumer.",
            class = "epwshiftr_shared_cache_error"
        )
    }
    data.table::setorderv(values, "time")
    columns <- setdiff(
        names(values),
        c("consumer_id", "site_id", "demand_id", "child_key", "role")
    )
    values <- data.table::copy(values[, columns, with = FALSE])
    data.table::set(values, j = "units", value = metadata$units)
    sources <- unique(data.table::rbindlist(
        lapply(chunks, `[[`, "grid_sources"),
        use.names = TRUE
    ))
    source_columns <- setdiff(
        names(sources),
        c("consumer_id", "site_id", "demand_id", "child_key")
    )
    sources <- data.table::copy(sources[, source_columns, with = FALSE])
    payload <- list(
        data = values,
        grid_sources = sources,
        available_time_count = unname(metadata$available_counts[[wanted_id]]),
        actual_start = metadata$actual_start,
        actual_end = metadata$actual_end
    )
    payload <- source_recovery__attach(
        list(
            payload = payload,
            opened = list(
                access_method = "OPeNDAP",
                target = acquisition$url_opendap[[1L]]
            )
        ),
        acquisition
    )$payload
    path <- shift_batch_window__consumer_cache_path(consumer, acquisition)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    state__with_lock(
        path,
        {
            if (is.null(source_recovery__cache_read(path, acquisition))) {
                store__extract_cache_write(path, payload)
            }
        },
        timeout = 86400
    )
    invisible(path)
}
# }}}

# Visit each native window that overlaps at least one uncached consumer,
# sharing overlap selection and window path/identity derivation across cache
# inspection and source acquisition.
# shift_batch_window__walk_windows {{{
shift_batch_window__walk_windows <- function(
    windows,
    consumers,
    cached,
    directory,
    source_identity,
    visit,
    pieces = NULL
) {
    if (is.null(pieces)) {
        pieces <- vector("list", nrow(windows))
    }
    for (index in seq_len(nrow(windows))) {
        window <- windows[index]
        active <- consumers[
            !cached &
                consumers$time_start <= window$time_stop[[1L]] &
                consumers$time_stop >= window$time_start[[1L]]
        ]
        if (!nrow(active)) {
            next
        }
        window_id <- window$window_id[[1L]]
        pieces[index] <- list(visit(
            window = window,
            active = active,
            path = file.path(directory, window_id),
            identity = state__hash(source_identity, window_id),
            existing = pieces[[index]]
        ))
    }
    pieces
}
# }}}

# Resolve only the uncached consumers in every completed window. A missing
# receipt means a source read is still needed; an altered chunk remains an
# error instead of silently being regenerated.
# shift_batch_window__window_pieces {{{
shift_batch_window__window_pieces <- function(
    directory,
    identity,
    windows,
    consumers,
    cached
) {
    complete <- TRUE
    pieces <- shift_batch_window__walk_windows(
        windows = windows,
        consumers = consumers,
        cached = cached,
        directory = directory,
        source_identity = identity,
        visit = function(window, active, path, identity, existing) {
            piece <- state__with_lock(
                path,
                shift_batch_window__window_read(
                    path,
                    identity,
                    active$demand_id
                ),
                timeout = 86400
            )
            if (is.null(piece)) {
                complete <<- FALSE
            }
            piece
        }
    )
    list(pieces = pieces, complete = complete)
}
# }}}

# Rebuild only missing site caches after the required window chunks are
# verified, keeping a single consumer's data in memory at any one time.
# shift_batch_window__seed_pending {{{
shift_batch_window__seed_pending <- function(
    acquisition,
    consumers,
    cached,
    pieces,
    metadata
) {
    for (index in which(!cached)) {
        shift_batch_window__seed_consumer(
            acquisition,
            consumers[index],
            pieces,
            metadata
        )
    }
    invisible(NULL)
}
# }}}

# Resolve the ordinary extraction cache path for a single consumer demand.
# shift_batch_window__consumer_cache_path {{{
shift_batch_window__consumer_cache_path <- function(consumer, acquisition) {
    plan <- data.table::data.table(
        variable_id = consumer$variable_id[[1L]],
        lon = consumer$lon[[1L]],
        lat = consumer$lat[[1L]],
        method = consumer$spatial_method[[1L]],
        time_start = consumer$requested_start[[1L]],
        time_stop = consumer$requested_stop[[1L]]
    )
    store__extract_cache_path(plan, acquisition)
}
# }}}

# Use the ordinary cache identity for every demand, including optional inputs.
# shift_batch_window__cache_paths {{{
shift_batch_window__cache_paths <- function(acquisition, consumers) {
    vapply(
        seq_len(nrow(consumers)),
        function(index) {
            shift_batch_window__consumer_cache_path(
                consumers[index],
                acquisition
            )
        },
        character(1L)
    )
}
# }}}

# Open each physical file once, resume verified windows, and publish complete
# per-site payloads only after every native window succeeds. Failed reads leave
# earlier window receipts intact for the next batch resume.
# shift_batch_window__prefetch_acquisition {{{
shift_batch_window__prefetch_acquisition <- function(
    batch_root,
    acquisition,
    consumers,
    source = NULL,
    cached = NULL
) {
    if (is.null(source)) {
        source <- new.env(parent = emptyenv())
        source$dataset <- NULL
        on.exit(
            if (!is.null(source$dataset)) {
                try(source$dataset$close(), silent = TRUE)
            },
            add = TRUE
        )
    }
    cache_paths <- shift_batch_window__cache_paths(acquisition, consumers)
    # Several weather methods can ask for the same site, source and native
    # period. Their ordinary child cache key is identical, so read it once.
    keep <- !duplicated(cache_paths)
    consumers <- consumers[keep]
    cache_paths <- cache_paths[keep]
    cached <- if (is.null(cached)) {
        vapply(
            cache_paths,
            source_recovery__cache_available,
            logical(1L),
            file = acquisition
        )
    } else {
        cached[keep]
    }
    if (all(cached)) {
        return(invisible(0L))
    }
    # Split before opening the source. Recursive groups share this one lazy
    # connection, and verified groups need no connection at all.
    if (nrow(consumers) > 256L) {
        first <- seq.int(1L, nrow(consumers), by = 256L)
        windows <- integer(length(first))
        for (index in seq_along(first)) {
            rows <- seq.int(
                first[[index]],
                min(first[[index]] + 255L, nrow(consumers))
            )
            windows[[index]] <- shift_batch_window__prefetch_acquisition(
                batch_root,
                acquisition,
                consumers[rows],
                source,
                cached[rows]
            )
        }
        return(invisible(sum(windows)))
    }
    # A different time-window policy must not overwrite earlier window
    # receipts. Final site caches keep their unchanged extraction identities.
    source_identity <- state__hash(
        "shared-window-v2",
        acquisition$physical_file_id[[1L]],
        as.list(consumers)
    )
    directory <- file.path(
        batch_root,
        "shared-acquisitions",
        acquisition$acquisition_id[[1L]],
        source_identity
    )
    metadata_path <- file.path(directory, "source-metadata.json")
    metadata <- shift_batch_window__metadata_read(
        metadata_path,
        source_identity,
        consumers$demand_id
    )
    restored <- NULL
    if (!is.null(metadata)) {
        if (!nrow(metadata$windows)) {
            return(invisible(0L))
        }
        # Completed windows can seed missing site caches without reconnecting
        # to a source whose transport is currently unavailable.
        restored <- shift_batch_window__window_pieces(
            directory,
            source_identity,
            metadata$windows,
            consumers,
            cached
        )
        if (restored$complete) {
            shift_batch_window__seed_pending(
                acquisition,
                consumers,
                cached,
                restored$pieces,
                metadata
            )
            return(invisible(nrow(metadata$windows)))
        }
    }
    if (is.null(source$dataset)) {
        checksum <- state__chr1(acquisition$checksum)
        checksum_type <- tolower(state__chr1(acquisition$checksum_type))
        if (
            is.na(checksum) ||
                !nzchar(checksum) ||
                is.na(checksum_type) ||
                !checksum_type %in% c("md5", "sha256")
        ) {
            cli::cli_abort(
                "Shared reads require a cataloged source checksum; child extraction remains available.",
                class = "epwshiftr_shared_unavailable"
            )
        }
        endpoint <- acquisition$url_opendap[[1L]]
        if (is.na(endpoint) || !nzchar(endpoint)) {
            local <- acquisition$url_download[[1L]]
            if (is.na(local) || !file.exists(local)) {
                cli::cli_abort(
                    "Shared reads require an OPeNDAP endpoint or a local file; child extraction remains available.",
                    class = "epwshiftr_shared_unavailable"
                )
            }
            endpoint <- local
        }
        checkmate::assert_string(endpoint, min.chars = 1L)
        if (identical(cache__mode(), "offline") && !file.exists(endpoint)) {
            cli::cli_abort(
                "Offline shared reads require a local source file.",
                class = "epwshiftr_shared_unavailable"
            )
        }
        if (
            file.exists(endpoint) &&
                !identical(
                    tolower(store_hash_file(endpoint, checksum_type)),
                    tolower(checksum)
                )
        ) {
            cli::cli_abort(
                "The local source file does not match its catalog checksum.",
                class = "epwshiftr_shared_cache_error"
            )
        }
        dataset <- EsgDataset$new(endpoint)
        opened <- tryCatch(dataset$open(), error = base::identity)
        if (inherits(opened, "error")) {
            try(dataset$close(), silent = TRUE)
            stop(opened)
        }
        source$dataset <- dataset
        source$axis <- dataset__time_axis(dataset)
        source$units <- tryCatch(
            as.character(dataset$att_get(
                consumers$variable_id[[1L]],
                "units",
                index = 1L
            ))[[1L]],
            error = function(error) NA_character_
        )
        # Resolve this acquisition's bounds once, then subset them in each
        # value window. This avoids extra network round trips for long periods
        # while respecting the shared native-value limit for bounds requests.
        selected <- cf_time__range_indices(
            source$axis$values,
            source$axis$coordinates,
            c(acquisition$time_start[[1L]], acquisition$time_stop[[1L]])
        )
        dataset__prime_time_bounds(
            dataset,
            index = 1L,
            axis = source$axis,
            indices = selected
        )
    }
    dataset <- source$dataset
    axis <- source$axis
    if (is.null(metadata)) {
        metadata <- shift_batch_window__source_metadata(
            axis,
            acquisition,
            consumers,
            source_identity,
            source$units
        )
        shift_batch_window__metadata_write(
            metadata_path,
            source_identity,
            metadata
        )
    } else {
        observed <- shift_batch_window__source_metadata(
            axis,
            acquisition,
            consumers,
            source_identity,
            source$units
        )
        if (
            !identical(
                as.list(metadata$windows),
                as.list(observed$windows)
            ) ||
                !identical(
                    metadata$available_counts,
                    observed$available_counts
                ) ||
                !identical(metadata$units, observed$units) ||
                !identical(
                    as.numeric(metadata$actual_start),
                    as.numeric(observed$actual_start)
                ) ||
                !identical(
                    as.numeric(metadata$actual_end),
                    as.numeric(observed$actual_end)
                )
        ) {
            cli::cli_abort(
                "The source time axis or units changed after shared windows were saved.",
                class = "epwshiftr_shared_cache_error"
            )
        }
    }
    windows <- metadata$windows
    if (!nrow(windows)) {
        return(invisible(0L))
    }
    pieces <- shift_batch_window__walk_windows(
        windows = windows,
        consumers = consumers,
        cached = cached,
        directory = directory,
        source_identity = source_identity,
        pieces = if (is.null(restored)) NULL else restored$pieces,
        visit = function(window, active, path, identity, existing) {
            if (!is.null(existing)) {
                return(existing)
            }
            dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
            # The receipt check and source read share one lock so concurrent
            # resumes cannot replace each other's incomplete window directory.
            state__with_lock(
                path,
                {
                    cached_window <- shift_batch_window__window_read(
                        path,
                        identity,
                        active$demand_id
                    )
                    if (!is.null(cached_window)) {
                        cached_window
                    } else {
                        active <- data.table::copy(active)
                        data.table::set(
                            active,
                            j = "time_start",
                            value = pmax(
                                active$time_start,
                                window$time_start[[1L]]
                            )
                        )
                        data.table::set(
                            active,
                            j = "time_stop",
                            value = pmin(
                                active$time_stop,
                                window$time_stop[[1L]]
                            )
                        )
                        bounded <- data.table::copy(acquisition)
                        data.table::set(
                            bounded,
                            j = "time_start",
                            value = window$time_start
                        )
                        data.table::set(
                            bounded,
                            j = "time_stop",
                            value = window$time_stop
                        )
                        values <- shift_batch_read__read_acquisition(
                            dataset,
                            bounded,
                            active
                        )
                        shift_batch_window__window_write(
                            path,
                            identity,
                            values,
                            active$demand_id
                        )
                    }
                },
                timeout = 86400
            )
        }
    )
    shift_batch_window__seed_pending(
        acquisition,
        consumers,
        cached,
        pieces,
        metadata
    )
    invisible(nrow(windows))
}
# }}}

# Warm the existing extraction cache before child workflows start. A plan with
# unmatched source demands stays on the ordinary child path. A failed shared
# remote read blocks only its dependent children, without per-city retries.
# shift_batch_window__prefetch {{{
shift_batch_window__prefetch <- function(batch, reporter = NULL) {
    if (isTRUE(batch@meta$discovery$from_subset_store)) {
        return(invisible(0L))
    }
    shared <- batch@meta$shared_plan
    if (
        is.null(shared) ||
            !nrow(shared$acquisitions) ||
            identical(cache__mode(), "off")
    ) {
        return(invisible(0L))
    }
    statuses <- shift_batch__child_statuses(batch@meta$children)
    if (all(statuses == "completed")) {
        return(invisible(0L))
    }
    eligible <- names(batch@meta$children)[
        !statuses %in% SHIFT_BATCH_LIVE_STATUSES
    ]
    consumers <- shared$consumers[shared$consumers$child_key %in% eligible]
    if (!nrow(consumers)) {
        return(invisible(0L))
    }
    failures <- list()
    completed <- 0L
    skipped <- character(nrow(shared$acquisitions))
    skip_count <- 0L
    # Partition links once so each file can take its own consumer group without
    # rescanning the full table or paying for a join at every file boundary.
    links <- split(
        shared$consumers,
        by = "acquisition_id",
        keep.by = TRUE
    )
    jobs <- lapply(seq_len(nrow(shared$acquisitions)), function(index) {
        acquisition <- shared$acquisitions[index]
        consumers <- links[[acquisition$acquisition_id[[1L]]]]
        if (is.null(consumers) || !nrow(consumers)) {
            return(NULL)
        }
        needed <- consumers$child_key %in% eligible
        if (!any(needed)) {
            return(NULL)
        }
        # Keep the original group identity for saved windows. Inactive demand
        # keys are treated as satisfied, without reading or seeding their data.
        paths <- shift_batch_window__cache_paths(acquisition, consumers)
        unique_paths <- unique(paths[needed])
        available <- vapply(
            unique_paths,
            source_recovery__cache_available,
            logical(1L),
            file = acquisition
        )
        position <- match(paths, unique_paths)
        cached <- rep(TRUE, length(paths))
        cached[!is.na(position)] <- available[position[!is.na(position)]]
        if (all(cached)) {
            return(NULL)
        }
        list(
            root = batch@store_path,
            acquisition = acquisition,
            consumers = consumers,
            needed = unique(consumers$child_key[needed]),
            cached = cached
        )
    })
    source__apply(
        Filter(Negate(is.null), jobs),
        source__read_acquisition,
        reporter = reporter,
        on_error = function(job, error) {
            failures[[job$acquisition$acquisition_id[[1L]]]] <<- list(
                file = job$acquisition$filename[[1L]],
                message = conditionMessage(error),
                child_keys = job$needed,
                occurred_at = Sys.time()
            )
        },
        collect = function(job, outcome) {
            if (is.list(outcome) && !is.null(outcome$unavailable)) {
                skip_count <<- skip_count + 1L
                skipped[[skip_count]] <<- sprintf(
                    "%s: %s",
                    job$acquisition$filename[[1L]],
                    conditionMessage(outcome$unavailable)
                )
            } else {
                completed <<- completed + 1L
            }
        }
    )
    if (skip_count) {
        cli::cli_warn(c(
            "Shared reads are unavailable for {skip_count} source file(s); their children will use ordinary extraction.",
            "i" = skipped[[1L]]
        ))
    }
    attr(completed, "failures") <- failures
    invisible(completed)
}
# }}}

# Read one planned file for all linked consumers from a single open dataset.
# Consumer IDs remain distinct when methods reuse a site, while source cells
# and native time slices are shared.
# shift_batch_read__read_acquisition {{{
shift_batch_read__read_acquisition <- function(
    dataset,
    acquisition,
    consumers
) {
    checkmate::assert_data_table(acquisition, nrows = 1L)
    checkmate::assert_data_table(consumers, min.rows = 1L)
    required <- c(
        "acquisition_id",
        "demand_id",
        "child_key",
        "site_id",
        "role",
        "variable_id",
        "lon",
        "lat",
        "spatial_method",
        "time_start",
        "time_stop"
    )
    checkmate::assert_names(names(consumers), must.include = required)
    checkmate::assert_names(
        names(acquisition),
        must.include = c(
            "acquisition_id",
            "time_start",
            "time_stop",
            "url_opendap",
            "url_download"
        )
    )
    # An acquisition represents one physical file. Refuse to label values from
    # another open dataset with this file's consumer and source provenance.
    checkmate::assert_character(dataset$url, len = 1L, any.missing = FALSE)
    endpoints <- unlist(
        acquisition[1L, c("url_opendap", "url_download"), with = FALSE],
        use.names = FALSE
    )
    endpoints <- endpoints[!is.na(endpoints) & nzchar(endpoints)]
    if (!dataset$url[[1L]] %in% endpoints) {
        stop(
            "The open dataset does not match the acquisition source URL.",
            call. = FALSE
        )
    }
    if (
        anyNA(consumers$acquisition_id) ||
            !all(
                consumers$acquisition_id == acquisition$acquisition_id[[1L]]
            ) ||
            data.table::uniqueN(consumers$variable_id) != 1L
    ) {
        stop(
            "Consumers must reference one acquisition and one variable.",
            call. = FALSE
        )
    }

    # Positional read IDs distinguish repeated physical sites across methods
    # without changing their original site_id or demand_id provenance.
    read_id <- as.character(seq_len(nrow(consumers)))
    targets <- data.table::data.table(
        site_id = read_id,
        lon = consumers$lon,
        lat = consumers$lat,
        method = consumers$spatial_method,
        time_start = consumers$time_start,
        time_stop = consumers$time_stop
    )
    values <- dataset__read_regions(
        dataset,
        consumers$variable_id[[1L]],
        targets,
        time = c(acquisition$time_start[[1L]], acquisition$time_stop[[1L]])
    )
    sources <- attr(values, "grid_sources", exact = TRUE)
    slices <- attr(values, "read_slices", exact = TRUE)
    # The positional IDs are internal to this read; both value and provenance
    # tables must restore the same consumer columns, including on empty reads.
    restore_consumers <- function(table) {
        position <- match(table$site_id, read_id)
        data.table::setnames(table, "site_id", "consumer_id")
        for (column in c("site_id", "demand_id", "child_key")) {
            data.table::set(
                table,
                j = column,
                value = consumers[[column]][position]
            )
        }
        table
    }
    values <- restore_consumers(values)
    # The value table records the consumer's future/historical role. Grid
    # provenance retains its spatial role, such as nearest or a corner.
    data.table::set(
        values,
        j = "role",
        value = consumers$role[match(values$consumer_id, read_id)]
    )
    sources <- restore_consumers(sources)
    attr(values, "grid_sources") <- sources
    attr(values, "read_slices") <- slices
    values
}
# }}}

# Reclaim transient shared-acquisitions directories progressively once every
# dependent child of an acquisition reaches "completed", or remove the entire
# scratch directory once the full batch finishes cleanly.
# shift_batch_window__reclaim_completed {{{
shift_batch_window__reclaim_completed <- function(batch, statuses = NULL) {
    shared_dir <- file.path(batch@store_path, "shared-acquisitions")
    if (!dir.exists(shared_dir)) {
        return(invisible(character(0)))
    }
    rl_root <- Sys.readlink(shared_dir)
    if (!is.na(rl_root) && nzchar(rl_root)) {
        return(invisible(character(0)))
    }
    store_root <- shift_batch__root_from_batch_dir(
        batch@store_path,
        fallback = NULL
    )
    bid <- state__chr1(batch@ids$batch_id)
    if (!is.null(store_root) && !is.na(bid) && nzchar(bid)) {
        sh_rel <- paste0("batches/", bid, "/shared-acquisitions")
        if (
            !isTRUE(shift_prune__managed_root_ok(
                shared_dir,
                store_root,
                sh_rel
            ))
        ) {
            return(invisible(character(0)))
        }
        store_anchor <- store_root
        rel_anchor <- sh_rel
    } else {
        if (
            !isTRUE(shift_prune__managed_root_ok(
                shared_dir,
                batch@store_path,
                "shared-acquisitions"
            ))
        ) {
            return(invisible(character(0)))
        }
        store_anchor <- batch@store_path
        rel_anchor <- "shared-acquisitions"
    }
    safe_entry <- function(p) {
        rl <- Sys.readlink(p)
        if (!is.na(rl) && nzchar(rl)) {
            return(FALSE)
        }
        isTRUE(shift_prune__path_in_subtree(
            p,
            shared_dir,
            store_path = store_anchor,
            expected_rel = rel_anchor
        ))
    }
    children <- batch@meta$children %||% list()
    child_names <- names(children)
    if (is.null(statuses)) {
        statuses <- shift_batch__child_statuses(children)
    }
    all_completed <- length(statuses) > 0L &&
        all(statuses == "completed") &&
        is.null(batch@meta[["shared_failure"]])
    consumers <- batch@meta$shared_plan$consumers
    dep_map <- if (data.table::is.data.table(consumers) && nrow(consumers)) {
        split(
            as.character(consumers$child_key),
            as.character(consumers$acquisition_id)
        )
    } else {
        list()
    }
    acq_dirs <- list.dirs(shared_dir, full.names = FALSE, recursive = FALSE)
    removed <- character(length(acq_dirs))
    n_removed <- 0L
    for (acq_id in acq_dirs) {
        deps <- unique(dep_map[[acq_id]])
        ready <- if (length(deps)) {
            dep_statuses <- statuses[match(deps, child_names)]
            !anyNA(dep_statuses) && all(dep_statuses == "completed")
        } else {
            all_completed
        }
        if (ready) {
            target <- file.path(shared_dir, acq_id)
            if (safe_entry(target)) {
                unlink(target, recursive = TRUE, force = TRUE, expand = FALSE)
                if (!dir.exists(target)) {
                    n_removed <- n_removed + 1L
                    removed[[n_removed]] <- target
                }
            }
        }
    }
    if (all_completed) {
        rem <- list.files(
            shared_dir,
            all.files = TRUE,
            no.. = TRUE,
            full.names = TRUE
        )
        rem <- rem[vapply(rem, safe_entry, logical(1L), USE.NAMES = FALSE)]
        if (length(rem)) {
            unlink(rem, recursive = TRUE, force = TRUE, expand = FALSE)
        }
    }
    if (
        dir.exists(shared_dir) &&
            isTRUE(shift_prune__managed_root_ok(
                shared_dir,
                store_anchor,
                rel_anchor
            )) &&
            !length(list.files(shared_dir, all.files = TRUE, no.. = TRUE))
    ) {
        unlink(shared_dir, recursive = TRUE, force = TRUE, expand = FALSE)
    }
    invisible(removed[seq_len(n_removed)])
}
# }}}

# vim: fdm=marker :
