#' @include cds-adapter.R source-reanalysis.R
NULL

#' Plan independent hourly ERA5 point requests
#'
#' Build a credential-free request plan without downloading weather, requiring
#' an EPW template, or constructing a future-climate workflow. Supports explicit
#' ERA5 single-level ARCO and CDS hourly sources.
#' Unsupported products and access routes are rejected, never substituted.
#'
#' @param source A [shift_era5()] specification with explicit `variables`,
#'   `frequency = "hour"`, and `access = "arco"` or `"cds"`.
#' @param sites One [shift_site()], a `ShiftSites` collection, or a non-empty
#'   list of uniquely named sites (unique site IDs; list names are optional).
#'   Coordinates describe requested points; a plan cannot establish the
#'   coordinates actually returned by CDS. Arbitrary CDS coordinates are enclosed
#'   by the minimal 0.25-degree bounding box (`+-0.125` deg for `"nearest"`,
#'   `+-0.25` deg for spatial interpolation).
#' @param dates Optional vector of UTC dates (Date or ISO YYYY-MM-DD strings).
#'   Request exactly these full days, without additional padding. Dates must be
#'   within `source` years or their immediately adjacent boundary days. `NULL`
#'   retains complete years plus one UTC boundary day on each side. Callers
#'   selecting local source months must include their own UTC boundary coverage.
#' @param extraction_method Spatial extraction method controlling CDS bounding
#'   box sizing (`"nearest"` uses exact grid point for native 0.25-degree centres
#'   or `+-0.125` deg for arbitrary coordinates; `"idw"`, `"bilinear"`, and
#'   `"mean"` use `+-0.25` deg to enclose a complete 4-corner cell).
#' @return A list with `schema_version`, `status = "planned"`, `source`,
#'   `sites`, `variables`, `requests`, and `submitted = 0L`. `requests` is a
#'   data.table containing stable SHA-256 request IDs, dataset, raw variable,
#'   requested coordinates, inclusive UTC dates, expected hourly sample count,
#'   associated site IDs, provider request bodies, and `not_submitted` status.
#'   A full UTC boundary day is included on each side of each contiguous
#'   requested year range; intervening gap years are not silently acquired.
#'   `variables` records the raw dependencies of each requested variable.
#' @details
#' Planning performs no authentication, network access, or file writes. The
#' expected sample count describes the requested UTC interval, not a verified
#' download. Raw requests and normalized weather have separate identities;
#' this function does not read or normalize weather and does not enforce a
#' transfer budget. Independent retrieval, receipts and recovery are separate
#' execution work. No claim of completed data acquisition follows from a plan.
#' Equivalent longitude aliases and derived-variable dependencies share raw
#' requests. All associated site IDs remain recorded. Provider availability,
#' actual file coordinates, units and complete hourly coverage still require
#' validation when data are acquired.
#' CDS requests are split by calendar month and contiguous days, one raw field
#' per request, avoiding year/month/day Cartesian expansion and mixed step types.
#' Use `rsdsdiff` to request its raw dependencies SSRD and FDIR; this interface
#' does not calculate diffuse radiation. Cloud cover is normalized to percent.
#' @examples
#' source <- shift_era5(2001, variables = c("tas", "rsds"),
#'     frequency = "hour", access = "arco")
#' site <- shift_site("point", lon = 104, lat = 1.25)
#' plan <- shift_plan_reanalysis(source, site)
#' plan$requests[, c("variable_id", "expected_hours", "status")]
#' @keywords internal
#' @noRd
# shift_plan_reanalysis {{{
shift_plan_reanalysis <- function(
    source,
    sites,
    dates = NULL,
    extraction_method = c("nearest", "idw", "bilinear", "mean")
) {
    if (
        !S7::S7_inherits(source, ShiftReanalysisSpec) ||
            !identical(source@provider, "copernicus") ||
            !identical(source@dataset, "era5") ||
            !identical(source@product, "single_levels") ||
            !source@access %in% c("arco", "cds")
    ) {
        cli::cli_abort(
            "Independent planning requires ERA5 single_levels with explicit access = 'arco' or 'cds'."
        )
    }
    extraction_method <- match.arg(extraction_method)
    if (is.null(source@variables) || !identical(source@frequency, "hour")) {
        cli::cli_abort("Supply explicit variables and frequency = 'hour'.")
    }
    if (
        S7::S7_inherits(sites, ShiftSites) ||
            inherits(sites, "epwshiftr::ShiftSites")
    ) {
        sites <- sites@sites
    } else if (S7::S7_inherits(sites, ShiftSite)) {
        sites <- list(sites)
    }
    checkmate::assert_list(sites, min.len = 1L)
    site_rows <- lapply(sites, function(site) {
        if (!S7::S7_inherits(site, ShiftSite)) {
            cli::cli_abort("Each site must be a ShiftSite.")
        }
        checkmate::assert_string(site@id, min.chars = 1L)
        checkmate::assert_number(
            site@lat,
            lower = -90,
            upper = 90,
            finite = TRUE
        )
        checkmate::assert_number(
            site@lon,
            lower = -180,
            upper = 360,
            finite = TRUE
        )
        list(
            site_id = site@id,
            latitude = site@lat,
            longitude = reanalysis__longitude(site@lon)
        )
    })
    site_table <- data.table::rbindlist(site_rows)
    # +180 and -180 denote the same meridian. Canonicalize within this new
    # raw-request contract without changing legacy source normalization.
    data.table::set(
        site_table,
        j = "longitude",
        value = (site_table$longitude + 180) %% 360 - 180
    )
    if (anyDuplicated(site_table$site_id)) {
        cli::cli_abort("Sites must have unique IDs.")
    }
    dependencies <- lapply(
        source@variables,
        era5__source_variables,
        product = source@product
    )
    raw_variables <- sort(unique(unlist(dependencies, use.names = FALSE)))
    manifest <- era5__variable_manifest()
    supported <- manifest$variable_id[manifest$time_series_single_levels]
    if (source@access == "arco" && length(setdiff(raw_variables, supported))) {
        cli::cli_abort(
            "Requested variables are not available through ARCO; no CDS fallback is performed."
        )
    }
    dataset <- era5__dataset_id(source@product, source@access)
    years <- sort(source@years)
    ranges <- split(years, cumsum(c(TRUE, diff(years) != 1L)))
    explicit_dates <- !is.null(dates)
    if (explicit_dates || source@access == "cds") {
        days <- reanalysis_plan__dates(dates, ranges)
        group <- cumsum(c(TRUE, diff(days) != 1))
        # CDS dates are also separated by month to avoid Cartesian expansion.
        if (source@access == "cds") {
            group <- paste(format(days, "%Y-%m"), group)
        }
        ranges <- split(days, group)
    }
    rows <- vector(
        "list",
        length(sites) * length(raw_variables) * length(ranges)
    )
    cursor <- 0L
    # Each iteration creates one external request body, rather than processing
    # hourly weather values. Preallocation bounds the small request matrix.
    for (i in seq_along(sites)) {
        for (variable in raw_variables) {
            for (period_values in ranges) {
                # Never pass disjoint years to the existing min/max request builder:
                # each contiguous range gets its own explicitly identified padding.
                period <- shift_era5(
                    if (source@access == "cds") {
                        # Build only this month's base request, never allocate
                        # the full multi-decade calendar for every small job.
                        as.integer(format(period_values[1L], "%Y"))
                    } else if (explicit_dates) {
                        source@years
                    } else {
                        period_values
                    },
                    variables = source@variables,
                    frequency = "hour",
                    access = source@access
                )
                request <- era5__request(
                    period,
                    variable,
                    sites[[i]],
                    source@access
                )
                if (source@access == "arco") {
                    request$location$longitude <- site_table$longitude[[i]]
                    if (explicit_dates) {
                        request$date <- sprintf(
                            "%s/%s",
                            min(period_values),
                            max(period_values)
                        )
                    }
                    bounds <- as.Date(strsplit(
                        request$date,
                        "/",
                        fixed = TRUE
                    )[[1L]])
                } else {
                    attr(request, "requested_years") <- NULL
                    request$year <- format(period_values[1L], "%Y")
                    request$month <- format(period_values[1L], "%m")
                    request$day <- format(period_values, "%d")
                    # Preserve exact point boxes for native 0.25-degree centres
                    # under nearest extraction; enclose arbitrary coordinates
                    # with minimal +-0.125 (nearest) or +-0.25 (interpolated).
                    is_native_grid <- abs(
                        site_table$latitude[[i]] *
                            4 -
                            round(site_table$latitude[[i]] * 4)
                    ) <=
                        1e-8 &&
                        abs(
                            site_table$longitude[[i]] *
                                4 -
                                round(site_table$longitude[[i]] * 4)
                        ) <=
                            1e-8
                    request$area <- if (
                        identical(extraction_method, "nearest") &&
                            isTRUE(is_native_grid)
                    ) {
                        rep(
                            c(site_table$latitude[i], site_table$longitude[i]),
                            2L
                        )
                    } else {
                        reanalysis_store__cds_area(
                            lat = site_table$latitude[[i]],
                            lon = site_table$longitude[[i]],
                            product = source@product,
                            extraction_method = extraction_method
                        )
                    }
                    bounds <- range(period_values)
                }
                identity <- jsonlite::toJSON(
                    list(dataset = dataset, request = request),
                    auto_unbox = TRUE,
                    digits = NA
                )
                cursor <- cursor + 1L
                rows[[cursor]] <- list(
                    request_id = checksum_bytes(charToRaw(identity)),
                    dataset = dataset,
                    variable_id = variable,
                    latitude = site_table$latitude[[i]],
                    longitude = site_table$longitude[[i]],
                    date_start = bounds[[1L]],
                    date_end = bounds[[2L]],
                    expected_hours = as.integer(
                        bounds[[2L]] - bounds[[1L]] + 1L
                    ) *
                        24L,
                    site_ids = list(sites[[i]]@id),
                    request = list(request),
                    status = "not_submitted"
                )
            }
        }
    }
    requests <- data.table::rbindlist(rows)
    groups <- split(seq_len(nrow(requests)), requests$request_id)
    aliases <- lapply(groups, function(i) {
        sort(unique(unlist(requests$site_ids[i], use.names = FALSE)))
    })
    requests <- requests[match(names(groups), requests$request_id)]
    data.table::set(requests, j = "site_ids", value = unname(aliases))
    result <- list(
        schema_version = 1L,
        status = "planned",
        source = list(
            dataset = "era5",
            product = "single_levels",
            years = source@years,
            frequency = "hour",
            access = source@access
        ),
        sites = site_table,
        variables = data.table::data.table(
            variable_id = source@variables,
            source_variables = dependencies
        ),
        requests = requests,
        submitted = 0L
    )
    if (explicit_dates) {
        result$source$dates <- as.character(days)
    }
    if (!identical(extraction_method, "nearest")) {
        result$source$extraction_method <- extraction_method
    }
    result
}
# }}}

# Validate exact UTC days before splitting requests. ISO roundtrip validation
# prevents silent truncation, rollover and POSIX/local-time interpretation.
reanalysis_plan__dates <- function(dates, ranges) {
    permitted <- sort(unique(do.call(
        c,
        lapply(ranges, function(years) {
            seq(
                as.Date(sprintf("%d-01-01", min(years))) - 1L,
                as.Date(sprintf("%d-12-31", max(years))) + 1L,
                by = "day"
            )
        })
    )))
    if (is.null(dates)) {
        return(permitted)
    }
    if (!inherits(dates, "Date") && !is.character(dates)) {
        cli::cli_abort(
            "Supply UTC dates as Date values or ISO YYYY-MM-DD strings."
        )
    }
    if (is.character(dates)) {
        parsed <- as.Date(dates, format = "%Y-%m-%d")
        if (anyNA(parsed) || any(format(parsed, "%Y-%m-%d") != dates)) {
            cli::cli_abort("Dates must be valid ISO YYYY-MM-DD calendar dates.")
        }
        dates <- parsed
    }
    if (
        !length(dates) ||
            anyNA(dates) ||
            any(!is.finite(as.numeric(dates))) ||
            any(as.numeric(dates) != floor(as.numeric(dates))) ||
            any(!dates %in% permitted)
    ) {
        cli::cli_abort(
            "Dates must be nonempty whole UTC days within source years and boundary days."
        )
    }
    # Date and data.table IDate can carry integer or double day counts. Freeze
    # one representation so reconstruction from saved ISO dates is exact.
    as.Date(sort(unique(as.numeric(dates))), origin = "1970-01-01")
}

# Rebuild saved plans through their original planner before opening files or
# starting a transfer. Compare the full plan so editable request counts,
# dates, or hashes cannot replace the planner's credential-free contract.
# reanalysis_plan__validate {{{
reanalysis_plan__validate <- function(plan) {
    if (!is.list(plan) || !identical(plan$schema_version, 1L)) {
        cli::cli_abort("Supply an unchanged reanalysis plan.")
    }
    canonical <- shift_plan_reanalysis(
        shift_era5(
            plan$source$years,
            variables = plan$variables$variable_id,
            product = plan$source$product,
            frequency = plan$source$frequency,
            access = plan$source$access
        ),
        lapply(seq_len(nrow(plan$sites)), function(i) {
            shift_site(
                plan$sites$site_id[[i]],
                lat = plan$sites$latitude[[i]],
                lon = plan$sites$longitude[[i]]
            )
        }),
        dates = plan$source$dates,
        extraction_method = if (is.null(plan$source$extraction_method)) {
            "nearest"
        } else {
            plan$source$extraction_method
        }
    )
    if (!reanalysis_plan__identical(plan, canonical)) {
        cli::cli_abort("Supply an unchanged reanalysis plan.")
    }
    invisible(NULL)
}
# }}}

# Compare every plan value and type exactly while excluding data.table's
# process-local allocation pointer, which cannot survive an RDS round trip.
# Work on copies so validating a caller's saved plan never modifies its tables.
# reanalysis_plan__identical {{{
reanalysis_plan__identical <- function(plan, canonical) {
    # The fixed three tables carry the allocation pointer; retain all their
    # other attributes rather than using an approximate numeric comparison.
    strip_pointer <- function(value) {
        for (name in c("sites", "variables", "requests")) {
            table <- data.table::copy(value[[name]])
            data.table::setattr(table, ".internal.selfref", NULL)
            value[[name]] <- table
        }
        value
    }
    identical(strip_pointer(plan), strip_pointer(canonical))
}
# }}}

#' Download planned ERA5 raw assets with durable submission records
#'
#' Execute an independent `shift_plan_reanalysis()` plan serially, retaining a
#' submission ledger and raw assets. This transport stage does not validate
#' weather; use `shift_read_reanalysis()` after acquiring all required files.
#'
#' @param plan An unchanged `shift_plan_reanalysis()` result.
#' @param dir Directory dedicated to this plan and provider origin.
#' @param limits Named list: `max_submissions`, `max_file_bytes` and
#'   `max_total_bytes` default to `Inf`; `wait_timeout` defaults to 3600 seconds,
#'   `download_timeout` to 600 seconds, and `total_timeout` to `Inf`.
#' @param resume Reuse the ledger and verified completed assets. `FALSE` refuses
#'   an existing ledger rather than deleting it or submitting duplicate jobs.
#' @param poll_interval Positive seconds between status requests; default 1.
#' @return A list with transport `status`, named completed `files`, request
#'   receipts, this invocation's `execution` measurements, `cumulative` counters,
#'   `accounting_uncertain` flag, and `receipt` path.
#'   `downloaded` means HTTP assets are complete, not validated weather.
#' @details
#' Credentials use the existing CDS environment/configuration settings. Tokens
#'   and signed asset URLs are never saved. A job ID is durably recorded before
#'   polling. An uncertain submission is `ambiguous` and never automatically
#'   posted again. A directory lock prevents concurrent writers; an orphaned
#'   lock requires verifying its recorded owner has stopped before removal.
#'
#' Submission counts and total byte budgets accumulate across invocations in
#' this directory, including failed attempts and JSON response
#'   bodies. Response-body bytes delivered to the stream reader and bytes written
#'   to assets are counted separately. The first block crossing a limit aborts
#'   the request without being written. Bytes already buffered by the network
#'   cannot be recalled: these are fail-stop thresholds, not an exact wire-byte
#'   ceiling. HTTP/TLS headers and uploads are outside response-body accounting.
#'   A killed process may leave only a lower bound for its last in-flight attempt;
#'   resuming records that uncertainty and stops rather than declaring zero lost
#'   traffic. Resume inherits earlier limits; raising them requires explicit
#'   `limits` values. Timeouts apply per invocation or per individual wait/download.
#'   The file-byte threshold applies to each individual asset response. A fixed
#'   1 MiB response threshold also bounds each JSON control message. Redirects
#'   are rejected; tokens are sent only to the configured API base path.
#'
#' Partial files are never returned as complete. Downloads restart from the
#'   original job's refreshed result URL; they do not resume a byte range.
#'   Asset responses must have HTTP status 200. Completed files are returned
#'   only after size and SHA-256 verification during the current invocation.
#' @keywords internal
#' @noRd
# shift_download_reanalysis {{{
shift_download_reanalysis <- function(
    plan,
    dir,
    limits = list(),
    resume = TRUE,
    poll_interval = 1
) {
    checkmate::assert_flag(resume)
    checkmate::assert_string(dir, min.chars = 1L)
    checkmate::assert_number(
        poll_interval,
        lower = .Machine$double.eps,
        finite = TRUE
    )
    reanalysis_plan__validate(plan)
    settings <- reanalysis_transfer__limits(limits)
    config <- cds__config(require_key = FALSE)
    cds__validate_origin(config)
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    dir <- normalizePath(dir, mustWork = TRUE)
    state__with_lock(
        file.path(dir, ".transfer"),
        {
            ledger_path <- file.path(dir, "transfer.json")
            if (file.exists(ledger_path) && !resume) {
                cli::cli_abort("A transfer ledger already exists.")
            }
            if (file.exists(ledger_path)) {
                ledger <- jsonlite::read_json(
                    ledger_path,
                    simplifyVector = FALSE
                )
                if (
                    !identical(ledger$schema_version, 1L) ||
                        !identical(ledger$provider_origin, config$url) ||
                        !identical(
                            unlist(ledger$request_ids, use.names = FALSE),
                            plan$requests$request_id
                        ) ||
                        length(ledger$requests) != nrow(plan$requests)
                ) {
                    cli::cli_abort(
                        "Existing ledger has a different plan, provider or schema."
                    )
                }
                # A matching list of IDs is insufficient: each saved request body and
                # locator must still describe the public plan that the caller supplied.
                for (i in seq_along(ledger$requests)) {
                    row <- ledger$requests[[i]]
                    identity <- jsonlite::toJSON(
                        list(dataset = row$dataset, request = row$request),
                        auto_unbox = TRUE,
                        digits = NA
                    )
                    if (
                        !identical(
                            row$request_id,
                            plan$requests$request_id[[i]]
                        ) ||
                            !identical(
                                checksum_bytes(charToRaw(identity)),
                                row$request_id
                            ) ||
                            (!is.null(row$locator) &&
                                (length(row$locator) != 1L ||
                                    !is.character(row$locator) ||
                                    !grepl(
                                        "^[A-Za-z0-9_-]+$",
                                        row$locator
                                    )))
                    ) {
                        cli::cli_abort("Invalid persisted request receipt.")
                    }
                }
                for (execution in ledger$executions) {
                    for (name in c(
                        "submissions",
                        "bytes_received",
                        "asset_bytes_written"
                    )) {
                        if (
                            !checkmate::test_number(
                                execution[[name]],
                                lower = 0,
                                finite = TRUE
                            )
                        ) {
                            cli::cli_abort("Invalid transfer ledger counters.")
                        }
                    }
                }
                inherited <- lapply(ledger$limits, function(x) {
                    if (identical(x, "unlimited")) Inf else x
                })
                if (!setequal(names(inherited), names(settings))) {
                    cli::cli_abort("Invalid persisted limits.")
                }
                inherited[names(limits)] <- limits
                settings <- reanalysis_transfer__limits(inherited)
            } else {
                ledger <- list(
                    schema_version = 1L,
                    provider_origin = config$url,
                    request_ids = plan$requests$request_id,
                    requests = lapply(
                        seq_len(nrow(plan$requests)),
                        function(i) {
                            list(
                                schema_version = 1L,
                                request_id = plan$requests$request_id[[i]],
                                provider_origin = config$url,
                                updated_at = cds__timestamp(),
                                dataset = plan$requests$dataset[[i]],
                                request = plan$requests$request[[i]],
                                state = "not_submitted",
                                submission_attempted = FALSE,
                                locator = NULL,
                                raw_asset = NULL,
                                validation = NULL,
                                attempts = list(),
                                error = NULL
                            )
                        }
                    ),
                    executions = list()
                )
            }
            dir.create(file.path(dir, "raw"), showWarnings = FALSE)
            # The environment owns one invocation's counters; every state/byte update is
            # published as one atomic ledger replacement before further network work.
            e <- new.env(parent = emptyenv())
            e$ledger <- ledger
            e$path <- ledger_path
            e$config <- config
            e$limits <- settings
            e$ledger$limits <- lapply(settings, function(x) {
                if (is.infinite(x)) "unlimited" else x
            })
            e$prior <- list(
                submissions = sum(vapply(
                    ledger$executions,
                    function(x) x$submissions,
                    numeric(1)
                )),
                bytes_received = sum(vapply(
                    ledger$executions,
                    function(x) x$bytes_received,
                    numeric(1)
                )),
                asset_bytes_written = sum(vapply(
                    ledger$executions,
                    function(x) x$asset_bytes_written,
                    numeric(1)
                ))
            )
            e$start <- proc.time()[["elapsed"]]
            e$run <- length(ledger$executions) + 1L
            e$execution <- list(
                started_at = cds__timestamp(),
                status = "running",
                submissions = 0,
                bytes_received = 0,
                asset_bytes_written = 0,
                limits = lapply(settings, function(x) {
                    if (is.infinite(x)) "unlimited" else x
                })
            )
            # No locator can be inferred after a killed POST. Preserve the uncertainty
            # even if a server might have accepted and completed the request.
            for (i in seq_along(e$ledger$requests)) {
                row <- e$ledger$requests[[i]]
                if (row$state == "submitting") {
                    row$state <- "ambiguous"
                }
                if (
                    is.null(row$locator) &&
                        identical(row$submission_attempted, FALSE)
                ) {
                    row$state <- "not_submitted"
                }
                for (j in seq_along(row$attempts)) {
                    if (identical(row$attempts[[j]]$outcome, "in_flight")) {
                        row$attempts[[
                            j
                        ]]$outcome <- "interrupted_accounting_lower_bound"
                        e$ledger$accounting_uncertain <- TRUE
                    }
                }
                e$ledger$requests[[i]] <- row
            }
            reanalysis_transfer__save(e)
            # A historical downloaded state is not evidence that the file is unchanged
            # now. An early failure must not return later, unvisited cache entries.
            verified <- rep(FALSE, length(e$ledger$requests))
            eligible <- if (isTRUE(e$ledger$accounting_uncertain)) {
                integer()
            } else {
                seq_along(e$ledger$requests)
            }
            for (i in eligible) {
                if (
                    reanalysis_transfer__process_request(
                        e,
                        i,
                        dir,
                        poll_interval
                    )
                ) {
                    verified[[i]] <- TRUE
                } else {
                    break
                }
            }
            complete <- verified &
                vapply(
                    e$ledger$requests,
                    function(x) identical(x$state, "downloaded"),
                    logical(1)
                )
            e$execution$status <- if (all(complete)) {
                "downloaded"
            } else {
                "incomplete"
            }
            e$execution$finished_at <- cds__timestamp()
            reanalysis_transfer__save(e)
            files <- stats::setNames(character(), character())
            if (any(complete)) {
                files <- file.path(
                    dir,
                    "raw",
                    paste0(plan$requests$request_id[complete], ".asset")
                )
                names(files) <- plan$requests$request_id[complete]
            }
            list(
                status = e$execution$status,
                files = files,
                requests = e$ledger$requests,
                execution = e$execution,
                cumulative = e$ledger$cumulative,
                accounting_uncertain = isTRUE(e$ledger$accounting_uncertain),
                receipt = ledger_path
            )
        },
        timeout = 0
    )
}
# }}}

# Execute or verify one planned transfer request without altering ledger rules.
reanalysis_transfer__process_request <- function(e, i, dir, poll_interval) {
    config <- e$config
    settings <- e$limits
    e$current <- i
    row <- e$ledger$requests[[i]]
    target <- file.path(dir, "raw", paste0(row$request_id, ".asset"))
    existing_job <- if (is.null(row$locator)) {
        NULL
    } else {
        list(
            dataset_id = row$dataset,
            request_id = row$locator,
            monitor_url = paste0(
                config$url,
                "/retrieve/v1/jobs/",
                row$locator
            )
        )
    }
    res <- cds__retrieve_durable(
        dataset_id = row$dataset,
        request = row$request,
        target = target,
        config = config,
        state = list(
            status = row$state,
            job = existing_job,
            expected_sha256 = if (is.null(row$raw_asset)) {
                NULL
            } else {
                row$raw_asset$sha256
            },
            expected_bytes = if (is.null(row$raw_asset)) {
                NULL
            } else {
                row$raw_asset$bytes
            }
        ),
        submit_timeout = settings$wait_timeout,
        wait_timeout = settings$wait_timeout,
        result_timeout = settings$wait_timeout,
        download_timeout = settings$download_timeout,
        poll_interval = poll_interval,
        backoff = FALSE,
        extract_zip = FALSE,
        part_path = paste0(target, ".part"),
        max_control_bytes = 1024^2,
        max_file_bytes = settings$max_file_bytes,
        remaining_fn = function() reanalysis_transfer__remaining(e),
        observer_factory = function(phase) {
            reanalysis_transfer__observer(e, i, phase)
        },
        on_corrupt_cache = "fail",
        on_ambiguous = "return",
        error_mode = "capture",
        callbacks = list(
            on_corrupt = function() {
                e$ledger$requests[[i]]$state <- "failed"
                e$ledger$requests[[i]]$error <- "cached_asset_changed"
                reanalysis_transfer__save(e)
            },
            before_submit = function() {
                if (
                    e$prior$submissions + e$execution$submissions >=
                        settings$max_submissions
                ) {
                    reanalysis_transfer__abort("submission_budget")
                }
                if (!nzchar(config$key)) {
                    reanalysis_transfer__abort("missing_credentials")
                }
                reanalysis_transfer__remaining(e)
                reanalysis_transfer__budget(e)
                e$execution$submissions <- e$execution$submissions + 1
                e$ledger$requests[[i]]$submission_attempted <- TRUE
                e$ledger$requests[[i]]$state <- "submitting"
                reanalysis_transfer__save(e)
            },
            on_submitted = function(submitted) {
                prefix <- paste0(config$url, "/retrieve/v1/jobs/")
                if (
                    !startsWith(submitted$monitor_url, prefix) ||
                        !grepl("^[A-Za-z0-9_-]+$", submitted$request_id)
                ) {
                    reanalysis_transfer__abort("invalid_locator")
                }
                e$ledger$requests[[i]]$locator <- submitted$request_id
                e$ledger$requests[[i]]$state <- "submitted"
                reanalysis_transfer__save(e)
                list(
                    dataset_id = row$dataset,
                    request_id = submitted$request_id,
                    monitor_url = paste0(prefix, submitted$request_id)
                )
            },
            before_download = function(asset) {
                e$ledger$requests[[i]]$state <- "downloading"
                reanalysis_transfer__save(e)
            },
            on_downloaded = function(result) {
                e$ledger$requests[[i]]$raw_asset <- list(
                    bytes = result$bytes,
                    sha256 = result$sha256
                )
                e$ledger$requests[[i]]$state <- "downloaded"
                e$ledger$requests[[i]]$error <- NULL
                reanalysis_transfer__save(e)
            },
            on_failure = function(info) {
                e$ledger$requests[[i]]$state <- info$suggested_state
                e$ledger$requests[[i]]$error <- info$code
                reanalysis_transfer__save(e)
            }
        )
    )
    isTRUE(res$ok)
}

# Validate the per-invocation contract independently of any provider calls.
reanalysis_transfer__limits <- function(limits) {
    defaults <- list(
        max_submissions = Inf,
        max_file_bytes = Inf,
        max_total_bytes = Inf,
        wait_timeout = 3600,
        download_timeout = 600,
        total_timeout = Inf
    )
    checkmate::assert_list(limits, names = "unique")
    if (length(setdiff(names(limits), names(defaults)))) {
        cli::cli_abort("Unknown transfer limit.")
    }
    defaults[names(limits)] <- limits
    for (name in names(defaults)) {
        value <- defaults[[name]]
        checkmate::assert_number(
            value,
            lower = .Machine$double.eps,
            finite = FALSE
        )
        if (
            startsWith(name, "max_") &&
                is.finite(value) &&
                value != floor(value)
        ) {
            cli::cli_abort(
                "Byte and submission limits must be integers or Inf."
            )
        }
    }
    defaults
}

# Save counters and request state as one atomic snapshot, not separate files.
reanalysis_transfer__save <- function(e) {
    if (!is.null(e$current)) {
        e$ledger$requests[[e$current]]$updated_at <- cds__timestamp()
    }
    e$execution$elapsed_seconds <- proc.time()[["elapsed"]] - e$start
    e$ledger$executions[[e$run]] <- e$execution
    e$ledger$cumulative <- list(
        submissions = e$prior$submissions + e$execution$submissions,
        bytes_received = e$prior$bytes_received + e$execution$bytes_received,
        asset_bytes_written = e$prior$asset_bytes_written +
            e$execution$asset_bytes_written
    )
    state__write_json_atomic(
        e$ledger,
        e$path,
        auto_unbox = TRUE,
        pretty = TRUE,
        null = "null",
        digits = NA,
        allow_copy = FALSE,
        error_message = "Cannot publish transfer ledger."
    )
}

# A resumed call cannot refill a previously consumed response-byte allowance.
reanalysis_transfer__budget <- function(e) {
    if (
        e$prior$bytes_received + e$execution$bytes_received >=
            e$limits$max_total_bytes
    ) {
        reanalysis_transfer__abort("total_budget")
    }
}

# Use a stable error category only; provider messages can contain signed URLs.
reanalysis_transfer__abort <- function(code) {
    stop(structure(
        list(message = code, call = NULL, code = code),
        class = c("epwshiftr_transfer_error", "error", "condition")
    ))
}

# Monotonic elapsed time bounds control calls, polling sleeps and downloads.
reanalysis_transfer__remaining <- function(e) {
    remaining <- e$limits$total_timeout - (proc.time()[["elapsed"]] - e$start)
    if (remaining <= 0) {
        reanalysis_transfer__abort("total_timeout")
    }
    remaining
}

# Build streaming observer callbacks so CDS transport operations update
# per-attempt transfer.json accounting and cumulative byte budgets atomically.
reanalysis_transfer__observer <- function(e, i, phase) {
    attempt_index <- NULL
    list(
        on_start = function() {
            reanalysis_transfer__budget(e)
            index <- length(e$ledger$requests[[i]]$attempts) + 1L
            attempt_index <<- index
            e$ledger$requests[[i]]$attempts[[index]] <- list(
                phase = phase,
                started_at = cds__timestamp(),
                bytes_received = 0,
                bytes_written = 0,
                outcome = "in_flight",
                execution = e$run
            )
            reanalysis_transfer__save(e)
        },
        on_receive = function(count, received) {
            e$execution$bytes_received <- e$execution$bytes_received + count
            e$ledger$requests[[i]]$attempts[[
                attempt_index
            ]]$bytes_received <- received
            total <- e$prior$bytes_received + e$execution$bytes_received
            if (total > e$limits$max_total_bytes) {
                reanalysis_transfer__save(e)
                reanalysis_transfer__abort("total_budget")
            }
        },
        on_write = function(count, received) {
            e$ledger$requests[[i]]$attempts[[
                attempt_index
            ]]$bytes_written <- received
            if (identical(phase, "download")) {
                e$execution$asset_bytes_written <- e$execution$asset_bytes_written +
                    count
            }
            reanalysis_transfer__save(e)
        },
        on_finish = function(outcome) {
            if (!is.null(attempt_index)) {
                e$ledger$requests[[i]]$attempts[[
                    attempt_index
                ]]$outcome <- outcome
                e$ledger$requests[[i]]$attempts[[
                    attempt_index
                ]]$finished_at <- cds__timestamp()
                reanalysis_transfer__save(e)
            }
        }
    )
}

# vim: fdm=marker :
