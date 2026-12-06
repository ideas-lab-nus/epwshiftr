# Pure CF time, calendar, cell_methods, climatology, and boundary semantics.
# All NetCDF/dataset I/O is injected through a narrow reader callback bundle so
# every rule can be exercised in-process without live NetCDF handles.

# Construct a narrow callback bundle for reading CF time metadata and values
# without coupling CF semantics to RNetCDF handles or EsgDataset internals.
# cf_dataset_time__reader {{{
cf_dataset_time__reader <- function(
    att_get,
    att_names,
    var_inq,
    dim_inq,
    var_get,
    var_dim_meta = NULL,
    max_values = DATASET_REQUEST_MAX_VALUES
) {
    checkmate::assert_function(att_get)
    checkmate::assert_function(att_names)
    checkmate::assert_function(var_inq)
    checkmate::assert_function(dim_inq)
    checkmate::assert_function(var_get)
    checkmate::assert_function(var_dim_meta, null.ok = TRUE)
    checkmate::assert_int(max_values, lower = 2L)

    if (is.null(var_dim_meta)) {
        var_dim_meta <- function(variable) {
            vinfo <- var_inq(variable)
            dimids <- vinfo$dimids
            dim_info <- lapply(dimids, dim_inq)
            list(
                ids = dimids,
                names = vapply(dim_info, `[[`, character(1L), "name"),
                lengths = vapply(
                    dim_info,
                    function(d) as.integer(d$length),
                    integer(1L)
                )
            )
        }
    }

    structure(
        list(
            att_get = att_get,
            att_names = att_names,
            var_inq = var_inq,
            dim_inq = dim_inq,
            var_get = var_get,
            var_dim_meta = var_dim_meta,
            max_values = as.integer(max_values)
        ),
        class = "epwshiftr_cf_time_reader"
    )
}
# }}}

# Read an optional CF attribute, distinguishing an absent attribute from an
# unreadable declared attribute so I/O or representation errors propagate.
# cf_dataset_time__optional_attribute {{{
cf_dataset_time__optional_attribute <- function(reader, variable, attribute) {
    failure <- NULL
    value <- tryCatch(
        reader$att_get(variable, attribute),
        error = function(e) {
            failure <<- e
            NULL
        }
    )
    if (is.null(failure) && !is.null(value)) {
        return(value)
    }
    names <- reader$att_names(variable)
    if (!attribute %in% names) {
        return(NULL)
    }
    if (!is.null(failure)) {
        stop(failure)
    }
    stop(
        sprintf(
            "Declared CF attribute '%s:%s' has no value.",
            variable,
            attribute
        ),
        call. = FALSE
    )
}
# }}}

# Classify a native CF time axis from its declared boundary attribute, rejecting
# an ambiguous mixture before any ordinary or climatological interpretation.
# cf_dataset_time__time_kind {{{
cf_dataset_time__time_kind <- function(reader) {
    attributes <- lapply(c("bounds", "climatology"), function(name) {
        value <- cf_dataset_time__optional_attribute(reader, "time", name)
        if (
            !is.null(value) &&
                (!is.character(value) ||
                    length(value) != 1L ||
                    is.na(value) ||
                    !nzchar(trimws(value)))
        ) {
            stop(
                sprintf(
                    "The CF `time:%s` attribute must name one non-empty boundary variable.",
                    name
                ),
                call. = FALSE
            )
        }
        value
    })
    if (!is.null(attributes[[1L]]) && !is.null(attributes[[2L]])) {
        stop(
            "A CF time axis cannot declare both bounds and climatology.",
            call. = FALSE
        )
    }
    if (!is.null(attributes[[2L]])) "climatology" else "ordinary"
}
# }}}

# Extract complete grouped time clauses from a CF cell_methods string, keeping
# axis identifiers case-sensitive and rejecting unbalanced parentheses or bare
# leading tokens.
# cf_dataset_time__method_clauses {{{
cf_dataset_time__method_clauses <- function(method) {
    if (
        is.null(method) ||
            length(method) != 1L ||
            is.na(method) ||
            !nzchar(trimws(method))
    ) {
        return(character())
    }
    text <- gsub("\\([^()]*\\)", " ", as.character(method))
    if (grepl("[()]", text)) {
        stop("Invalid parentheses in time cell_methods.", call. = FALSE)
    }
    headers <- gregexpr(
        "(?<!\\S)(?:[^\\s:]+\\s*:\\s*)+",
        text,
        perl = TRUE
    )[[1L]]
    if (headers[[1L]] == -1L) {
        return(character())
    }
    if (nzchar(trimws(substr(text, 1L, headers[[1L]] - 1L)))) {
        stop("Invalid leading tokens in time cell_methods.", call. = FALSE)
    }
    lengths <- attr(headers, "match.length")
    clauses <- character(length(headers))
    count <- 0L
    for (i in seq_along(headers)) {
        header <- substr(text, headers[[i]], headers[[i]] + lengths[[i]] - 1L)
        axes <- strsplit(gsub("\\s", "", header), ":", fixed = TRUE)[[1L]]
        if (!"time" %in% axes) {
            next
        }
        end <- if (i < length(headers)) headers[[i + 1L]] - 1L else nchar(text)
        count <- count + 1L
        clauses[[count]] <- trimws(substr(
            text,
            headers[[i]] + lengths[[i]],
            end
        ))
    }
    clauses[seq_len(count)]
}
# }}}

# Parse ordered temporal cell_methods statistics, preserving the raw source
# string and enforcing CF climatology and compound ordinary bounds rules.
# cf_dataset_time__parse_statistics {{{
cf_dataset_time__parse_statistics <- function(
    method,
    kind = "ordinary",
    has_bounds = FALSE
) {
    if (
        is.null(method) ||
            length(method) != 1L ||
            is.na(method) ||
            !nzchar(trimws(method))
    ) {
        if (kind == "climatology") {
            stop(
                "CF climatology requires explicit time cell_methods statistics.",
                call. = FALSE
            )
        }
        return(NULL)
    }
    raw <- as.character(method)
    text <- tolower(gsub("\\([^()]*\\)", " ", raw))
    if (
        kind != "climatology" &&
            !grepl("\\b(within|over)\\s+(years|days)\\b", text, perl = TRUE)
    ) {
        return(NULL)
    }
    clauses <- cf_dataset_time__method_clauses(raw)
    operations <- vector("list", length(clauses))
    for (i in seq_along(clauses)) {
        parts <- regmatches(
            tolower(clauses[[i]]),
            regexec(
                "^([a-z_]+)\\s+(within|over)\\s+(years|days)$",
                tolower(clauses[[i]]),
                perl = TRUE
            )
        )[[1L]]
        if (length(parts) != 4L) {
            stop(
                "Invalid climatological time cell_methods clause.",
                call. = FALSE
            )
        }
        operations[[i]] <- data.frame(
            method = parts[[2L]],
            scope = paste(parts[[3L]], parts[[4L]])
        )
    }
    if (!length(operations)) {
        stop(
            "CF climatology requires explicit time cell_methods statistics.",
            call. = FALSE
        )
    }
    operations <- do.call(rbind, operations)
    methods <- c(
        "point",
        "sum",
        "maximum",
        "maximum_absolute_value",
        "median",
        "mid_range",
        "minimum",
        "minimum_absolute_value",
        "mean",
        "mean_absolute_value",
        "mean_of_upper_decile",
        "mode",
        "range",
        "root_mean_square",
        "standard_deviation",
        "sum_of_squares",
        "variance"
    )
    forms <- list(
        c("within years", "over years"),
        c("within days", "over days"),
        c("within days", "over days", "over years")
    )
    if (
        any(!operations$method %in% methods) ||
            !any(vapply(forms, identical, logical(1L), operations$scope))
    ) {
        stop(
            "Unsupported or incorrectly ordered climatological cell_methods statistics.",
            call. = FALSE
        )
    }
    # CMIP6 Amon extrema summarize daily extrema inside ordinary monthly
    # bounds. The daily qualifiers alone do not declare a cyclic climatology;
    # year aggregation still requires an explicit climatology boundary.
    if (
        kind != "climatology" &&
            !identical(operations$scope, c("within days", "over days"))
    ) {
        stop(
            "Climatological cell_methods require a time:climatology boundary declaration.",
            call. = FALSE
        )
    }
    if (kind != "climatology" && !isTRUE(has_bounds)) {
        stop(
            "Compound ordinary time statistics require explicit time bounds.",
            call. = FALSE
        )
    }
    list(raw = raw, operations = operations)
}
# }}}

# Read and validate variable-specific temporal cell_methods statistics through
# the injected reader callbacks.
# cf_dataset_time__statistics {{{
cf_dataset_time__statistics <- function(
    reader,
    variable,
    kind = "ordinary"
) {
    reader$var_inq(variable)
    method <- cf_dataset_time__optional_attribute(
        reader,
        variable,
        "cell_methods"
    )
    cf_dataset_time__parse_statistics(
        method,
        kind = if (identical(kind, "climatology")) {
            "climatology"
        } else {
            "ordinary"
        },
        has_bounds = !is.null(cf_dataset_time__optional_attribute(
            reader,
            "time",
            "bounds"
        ))
    )
}
# }}}

# Decompose declared first/last native climatology endpoints without filling
# unobserved subintervals. Daily equal clock endpoints denote a full day by CF
# section 7.4.
# cf_dataset_time__climatology_interpretation {{{
cf_dataset_time__climatology_interpretation <- function(bounds, statistics) {
    first <- bounds$start_coordinates
    last <- bounds$end_coordinates
    start_day <- first$cf_month * 32L + first$cf_day
    end_day <- last$cf_month * 32L + last$cf_day
    yearly <- "over years" %in% statistics$operations$scope
    daily <- "within days" %in% statistics$operations$scope
    # Three-stage seasonal spans use month/day; their clock range belongs to
    # the separate within-days operation.
    annual_clock_wrap <- !daily &
        end_day == start_day &
        last$cf_second_of_day < first$cf_second_of_day
    data.frame(
        wraps_year = if (yearly) {
            end_day < start_day | annual_clock_wrap
        } else {
            rep(NA, nrow(first))
        },
        wraps_day = if (daily) {
            last$cf_second_of_day < first$cf_second_of_day
        } else {
            rep(NA, nrow(first))
        },
        full_day = if (daily) {
            last$cf_second_of_day == first$cf_second_of_day
        } else {
            rep(NA, nrow(first))
        }
    )
}
# }}}

# Reject climatological axes in ordinary weather series operations; raw
# neighborhood and table readers retain explicit climatological metadata.
# cf_dataset_time__require_ordinary {{{
cf_dataset_time__require_ordinary <- function(axis) {
    if (identical(axis$kind, "climatology")) {
        stop(
            "CF climatology is not an ordinary weather time series; use get_time_axis(variable=) and raw read_neighborhood() with its statistical metadata.",
            call. = FALSE
        )
    }
    invisible(NULL)
}
# }}}

# Orient a 2D CF bounds matrix so rows follow the time dimension and columns
# hold start/end endpoints regardless of NetCDF dimension ordering.
# cf_dataset_time__orient_bounds {{{
cf_dataset_time__orient_bounds <- function(raw_values, dim_names) {
    if (identical(match("time", dim_names), 1L)) {
        raw_values
    } else {
        t(raw_values)
    }
}
# }}}

# Decorate a reader-owned clock table with explicit climatological bounds,
# native endpoint fields, and ordered statistics while preserving raw values.
# cf_dataset_time__climatology_clock {{{
cf_dataset_time__climatology_clock <- function(
    clock,
    statistics,
    bounds,
    positions,
    variable = NULL
) {
    dimensions <- bounds$dimensions
    time_dimension <- bounds$time_dimension
    if (
        !is.character(dimensions) ||
            length(dimensions) != 2L ||
            anyNA(dimensions) ||
            any(!nzchar(dimensions)) ||
            anyDuplicated(dimensions) ||
            length(time_dimension) != 1L ||
            is.na(time_dimension) ||
            !time_dimension %in% 1:2 ||
            !identical(match("time", dimensions), as.integer(time_dimension))
    ) {
        stop(
            "Invalid climatology boundary dimension provenance.",
            call. = FALSE
        )
    }
    data.table::set(
        clock,
        j = "climatology_bounds_time_dimension",
        value = as.integer(time_dimension)
    )
    data.table::set(
        clock,
        j = "climatology_bounds_dimensions",
        value = as.character(jsonlite::toJSON(dimensions, auto_unbox = FALSE))
    )
    if (!is.null(variable)) {
        data.table::set(clock, j = "variable", value = variable)
    }
    native <- if (bounds$time_dimension == 1L) {
        bounds$raw_values
    } else {
        t(bounds$raw_values)
    }
    data.table::set(clock, j = "time_kind", value = "climatology")
    data.table::set(clock, j = "climatology_bounds_name", value = bounds$name)
    data.table::set(
        clock,
        j = "climatology_cell_methods",
        value = statistics$raw
    )
    data.table::set(
        clock,
        j = "climatology_methods",
        value = as.character(jsonlite::toJSON(
            statistics$operations,
            auto_unbox = TRUE
        ))
    )
    for (i in seq_along(c("start", "end"))) {
        side <- c("start", "end")[[i]]
        prefix <- paste0("climatology_bound_", side)
        data.table::set(
            clock,
            j = paste0(prefix, "_value"),
            value = native[positions, i]
        )
        data.table::set(clock, j = prefix, value = bounds[[side]][positions])
        coordinates <- bounds[[paste0(side, "_coordinates")]]
        for (field in c("year", "month", "day", "second_of_day")) {
            data.table::set(
                clock,
                j = paste0("climatology_", side, "_", field),
                value = coordinates[[paste0("cf_", field)]][positions]
            )
        }
    }
    interpretation <- cf_dataset_time__climatology_interpretation(
        bounds,
        statistics
    )
    for (field in names(interpretation)) {
        data.table::set(
            clock,
            j = paste0("climatology_", field),
            value = interpretation[[field]][positions]
        )
    }
    clock
}
# }}}

# Accept CF calendar synonyms only when comparing boundary attributes while
# preserving the declared calendar in all saved native identities.
# cf_dataset_time__boundary_calendar {{{
cf_dataset_time__boundary_calendar <- function(calendar) {
    value <- normalize_cf_calendar(calendar)
    if (identical(value, "noleap")) "365_day" else value
}
# }}}

# Verify that optional units/calendar attributes on a CF boundary variable do
# not contradict the parent time coordinate's units or calendar.
# cf_dataset_time__validate_boundary_attrs {{{
cf_dataset_time__validate_boundary_attrs <- function(
    reader,
    bounds_name,
    units,
    calendar,
    error_message = "CF time boundary units or calendar contradict the time coordinate.",
    ignore_read_error = FALSE
) {
    for (name in c("units", "calendar")) {
        declared <- if (isTRUE(ignore_read_error)) {
            tryCatch(
                reader$att_get(bounds_name, name),
                error = function(e) NULL
            )
        } else {
            cf_dataset_time__optional_attribute(reader, bounds_name, name)
        }
        if (!is.null(declared)) {
            actual <- if (name == "calendar") {
                cf_dataset_time__boundary_calendar(declared)
            } else {
                as.character(declared)
            }
            required <- if (name == "calendar") {
                cf_dataset_time__boundary_calendar(calendar)
            } else {
                as.character(units)
            }
            if (!identical(actual, required)) {
                stop(error_message, call. = FALSE)
            }
        }
    }
    invisible(NULL)
}
# }}}

# Read and validate CF time or climatology bounds for full or selected native
# time positions in bounded contiguous chunks via the injected reader.
# cf_dataset_time__bounds {{{
cf_dataset_time__bounds <- function(
    reader,
    units,
    calendar,
    time_length,
    indices = NULL,
    kind = NULL
) {
    if (is.null(kind)) {
        kind <- cf_dataset_time__time_kind(reader)
    }
    attribute <- if (kind == "climatology") "climatology" else "bounds"
    full_axis <- is.null(indices)
    if (full_axis) {
        indices <- seq_len(time_length)
    }
    if (!length(indices) && kind != "climatology") {
        return(NULL)
    }
    if (length(indices)) {
        checkmate::assert_integerish(
            indices,
            lower = 1L,
            upper = time_length,
            any.missing = FALSE,
            min.len = 1L,
            unique = TRUE
        )
    }
    indices <- as.integer(indices)
    bounds_name <- cf_dataset_time__optional_attribute(
        reader,
        "time",
        attribute
    )
    if (is.null(bounds_name)) {
        return(NULL)
    }
    bounds_name <- as.character(bounds_name[[1L]])
    if (!nzchar(bounds_name)) {
        stop("The CF `time:bounds` attribute cannot be empty.", call. = FALSE)
    }

    info <- tryCatch(
        reader$var_inq(bounds_name),
        error = function(error) {
            stop(
                sprintf(
                    "The CF time bounds variable '%s' cannot be read: %s",
                    bounds_name,
                    conditionMessage(error)
                ),
                call. = FALSE
            )
        }
    )
    dimension_info <- lapply(info$dimids, reader$dim_inq)
    dimension_names <- vapply(
        dimension_info,
        function(dimension) dimension$name,
        character(1L)
    )
    dimension_lengths <- vapply(
        dimension_info,
        function(dimension) as.integer(dimension$length),
        integer(1L)
    )
    time_dimension <- match("time", dimension_names)
    bound_dimension <- setdiff(seq_along(dimension_names), time_dimension)
    if (
        length(dimension_names) != 2L ||
            is.na(time_dimension) ||
            length(bound_dimension) != 1L ||
            dimension_lengths[[time_dimension]] != time_length ||
            dimension_lengths[[bound_dimension]] != 2L
    ) {
        stop(
            sprintf(
                "The CF time bounds variable '%s' must have one time dimension of length %d and one bounds dimension of length 2.",
                bounds_name,
                time_length
            ),
            call. = FALSE
        )
    }

    # Read only contiguous requested native positions. Each bounded I/O run
    # retains the original dimension order, including bounds-first files.
    runs <- dataset__region_runs(
        indices,
        max_time = reader$max_values %/% 2L
    )
    ordered <- matrix(NA_real_, nrow = length(indices), ncol = 2L)
    offset <- 0L
    for (run in runs) {
        start <- rep.int(1L, 2L)
        count <- dimension_lengths
        start[[time_dimension]] <- run[[1L]]
        count[[time_dimension]] <- length(run)
        raw <- reader$var_get(
            bounds_name,
            start = start,
            count = count,
            collapse = FALSE
        )
        if (!identical(as.integer(dim(raw)), as.integer(count))) {
            cli::cli_abort(
                "The CF time bounds variable '{bounds_name}' has dimensions inconsistent with its metadata.",
                call = NULL
            )
        }
        rows <- seq.int(offset + 1L, length.out = length(run))
        ordered[rows, ] <- matrix(
            aperm(raw, c(time_dimension, bound_dimension)),
            nrow = length(run),
            ncol = 2L
        )
        offset <- offset + length(run)
    }

    # Boundary attributes inherit the parent's units/calendar when omitted;
    # a contradictory declaration cannot be silently decoded with parent units.
    cf_dataset_time__validate_boundary_attrs(
        reader,
        bounds_name,
        units,
        calendar
    )

    # Parse both endpoints with the parent's native units and calendar.
    start <- parse_cf_time(ordered[, 1L], units, calendar)
    end <- parse_cf_time(ordered[, 2L], units, calendar)
    if (any(!is.finite(ordered)) || any(ordered[, 2L] < ordered[, 1L])) {
        stop(
            sprintf(
                "The CF time bounds variable '%s' must contain non-decreasing finite intervals.",
                bounds_name
            ),
            call. = FALSE
        )
    }

    result <- list(
        name = bounds_name,
        # Keep the actual native values in their declared dimension order so
        # metadata consumers do not request the same remote bounds again.
        raw_values = if (time_dimension == 1L) ordered else t(ordered),
        start = start,
        end = end,
        start_coordinates = attr(start, "cf_coordinates", exact = TRUE),
        end_coordinates = attr(end, "cf_coordinates", exact = TRUE)
    )
    if (kind == "climatology") {
        result$kind <- kind
        result$time_dimension <- time_dimension
        result$dimensions <- dimension_names
    }
    result
}
# }}}

# Read a one-dimensional native coordinate in bounded contiguous chunks via the
# injected reader without reconstructing raw values from parsed dates.
# cf_dataset_time__coordinate_values {{{
cf_dataset_time__coordinate_values <- function(reader, variable) {
    info <- reader$var_inq(variable)
    if (length(info$dimids) != 1L) {
        stop(
            "A native coordinate must have exactly one dimension.",
            call. = FALSE
        )
    }
    size <- as.integer(reader$dim_inq(info$dimids[[1L]])$length)
    if (!size) {
        return(numeric())
    }
    values <- numeric(size)
    max_values <- reader$max_values
    for (start in seq.int(1L, size, by = max_values)) {
        count <- min(max_values, size - start + 1L)
        chunk <- reader$var_get(
            variable,
            start = start,
            count = count,
            collapse = FALSE
        )
        if (length(chunk) != count) {
            stop(
                "A native coordinate read returned an incomplete chunk.",
                call. = FALSE
            )
        }
        values[seq.int(start, length.out = count)] <- as.double(chunk)
    }
    values
}
# }}}

# Decode the complete native CF time coordinate axis independently of interval
# bounds through the injected reader.
# cf_dataset_time__axis {{{
cf_dataset_time__axis <- function(reader, kind = NULL) {
    if (is.null(kind)) {
        kind <- cf_dataset_time__time_kind(reader)
    }
    units <- reader$att_get("time", "units")
    calendar <- cf_dataset_time__optional_attribute(reader, "time", "calendar")
    if (is.null(calendar)) {
        calendar <- "standard"
    }
    raw_values <- cf_dataset_time__coordinate_values(reader, "time")
    values <- parse_cf_time(raw_values, units, calendar)
    list(
        values = values,
        raw_values = raw_values,
        units = units,
        calendar = normalize_cf_calendar(calendar),
        coordinates = attr(values, "cf_coordinates", exact = TRUE),
        bounds = NULL,
        kind = kind,
        climatology = NULL,
        length = reader$dim_inq("time")$length
    )
}
# }}}

# Verify that zero-width ordinary native bounds appear only for variables whose
# declared time cell_methods are exclusively point and match their coordinate.
# cf_dataset_time__validate_intervals {{{
cf_dataset_time__validate_intervals <- function(
    reader,
    variable,
    native,
    name,
    coordinate
) {
    if (is.null(variable) || !any(native[, 2L] == native[, 1L])) {
        return(invisible(NULL))
    }
    method <- cf_dataset_time__optional_attribute(
        reader,
        variable,
        "cell_methods"
    )
    clauses <- cf_dataset_time__method_clauses(method)
    operations <- sub("[[:space:]].*$", "", tolower(clauses))
    if (!length(operations) || any(operations != "point")) {
        stop(
            sprintf(
                "The CF time bounds variable '%s' must contain positive intervals for variable '%s' unless its time cell method is point.",
                name,
                variable
            ),
            call. = FALSE
        )
    }
    zero <- native[, 2L] == native[, 1L]
    if (any(native[zero, 1L] != coordinate[zero])) {
        stop(
            "Instantaneous CF bounds must equal their native time coordinate.",
            call. = FALSE
        )
    }
    invisible(NULL)
}
# }}}

# Resolve parsed start/end bounds for selected native time indices, reusing a
# full axis or caller-managed bounds cache entry before fetching via reader.
# cf_dataset_time__selected_bounds {{{
cf_dataset_time__selected_bounds <- function(
    reader,
    axis,
    indices,
    variable = NULL,
    cached = NULL,
    on_cache = NULL,
    validate_statistics = NULL,
    kind = NULL
) {
    if (!length(indices)) {
        return(NULL)
    }
    position <- match(indices, cached$indices)
    full <- if (identical(axis$kind, "climatology")) {
        axis$climatology
    } else {
        axis$bounds
    }
    if (!is.null(variable)) {
        if (is.function(validate_statistics)) {
            validate_statistics()
        } else {
            cf_dataset_time__statistics(
                reader,
                variable,
                kind = if (identical(axis$kind, "climatology")) {
                    "climatology"
                } else {
                    "ordinary"
                }
            )
        }
    }
    if (!is.null(full)) {
        bounds <- full
        position <- indices
    } else if (!is.null(cached) && !anyNA(position)) {
        bounds <- cached$bounds
    } else {
        bounds <- cf_dataset_time__bounds(
            reader,
            axis$units,
            axis$calendar,
            axis$length,
            indices,
            kind = kind
        )
        if (is.function(on_cache)) {
            on_cache(list(indices = indices, bounds = bounds))
        }
        position <- seq_along(indices)
    }
    if (is.null(bounds)) {
        return(NULL)
    }
    meta <- reader$var_dim_meta(bounds$name)
    native <- cf_dataset_time__orient_bounds(bounds$raw_values, meta$names)
    if (!identical(axis$kind, "climatology")) {
        cf_dataset_time__validate_intervals(
            reader,
            variable,
            native[position, , drop = FALSE],
            bounds$name,
            axis$raw_values[indices]
        )
    }
    list(start = bounds$start[position], end = bounds$end[position])
}
# }}}

# vim: fdm=marker :
