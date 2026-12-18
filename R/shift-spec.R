#' @include shift-stage.R
NULL

# Construct workflow intent without running source reads or jobs.

# Convert validated study years to an inclusive UTC request interval.

# shift_spec__periods_time {{{
shift_spec__periods_time <- function(periods) {
    checkmate::assert_data_frame(periods)
    checkmate::assert_names(names(periods), must.include = c("period", "year"))
    years <- as.integer(periods$year)
    years <- years[!is.na(years)]
    if (!length(years)) {
        cli::cli_abort(
            "`periods` must contain at least one non-missing `year`."
        )
    }
    shift_spec__time_window(range(years))
}
# }}}

# Expand a requested period by the method's declared temporal support while
# preserving the original years as the case and coverage contract.
# shift_spec__method_time_window {{{
shift_spec__method_time_window <- function(periods, recipe) {
    window <- as.POSIXct(
        shift_spec__periods_time(periods),
        format = "%Y-%m-%dT%H:%M:%SZ",
        tz = "UTC"
    )
    padding <- morpher__recipe_time_padding_seconds(recipe)
    window <- window + c(-padding, padding)
    format(window, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
# }}}

# Expand one or two integer years; already explicit time intervals pass through.
# shift_spec__time_window {{{
shift_spec__time_window <- function(time) {
    if (is.null(time)) {
        return(NULL)
    }
    if (is.numeric(time) && !inherits(time, c("Date", "POSIXt"))) {
        checkmate::assert_integerish(
            time,
            any.missing = FALSE,
            min.len = 1L,
            max.len = 2L
        )
        years <- as.integer(time)
        years <- range(years)
        return(c(
            sprintf("%04d-01-01T00:00:00Z", years[[1L]]),
            sprintf("%04d-12-31T23:59:59Z", years[[2L]])
        ))
    }
    time
}
# }}}

# Parse year tokens once for R and CLI. Validate complete tokens before integer
# conversion so decimal years cannot be silently truncated. Range expansion is
# variable-length; collect its pieces and concatenate once rather than growing.
# shift_spec__years_value {{{
shift_spec__years_value <- function(value, arg = "years") {
    if (is.numeric(value) && !inherits(value, c("Date", "POSIXt"))) {
        checkmate::assert_integerish(value, any.missing = FALSE, min.len = 1L)
        return(as.integer(value))
    }
    checkmate::assert_character(
        value,
        any.missing = FALSE,
        min.len = 1L,
        .var.name = arg
    )
    if (any(grepl(",[[:space:]]*$", value))) {
        cli::cli_abort("`{arg}` contains an empty year after a comma.")
    }
    pieces <- trimws(unlist(
        strsplit(value, ",", fixed = TRUE),
        use.names = FALSE
    ))
    valid <- grepl("^[0-9]+([[:space:]]*:[[:space:]]*[0-9]+)?$", pieces)
    if (!length(pieces) || !all(valid)) {
        cli::cli_abort(
            "`{arg}` contains an invalid year or year range: {.val {pieces[!valid]}}."
        )
    }
    bounds <- strsplit(pieces, ":", fixed = TRUE)
    parsed <- lapply(bounds, function(piece) {
        years <- suppressWarnings(as.integer(trimws(piece)))
        if (anyNA(years)) {
            cli::cli_abort("`{arg}` contains years outside the integer range.")
        }
        if (length(years) == 1L) years else seq.int(min(years), max(years))
    })
    unique(unlist(parsed, use.names = FALSE))
}
# }}}

# Normalize period inputs so individual target years, explicit period tables,
# and named multi-year windows all reach the same canonical two-column form.
# shift_spec__periods_from_input {{{
shift_spec__periods_from_input <- function(periods, arg = "periods") {
    if (is.data.frame(periods)) {
        checkmate::assert_names(
            names(periods),
            must.include = c("period", "year")
        )
        return(data.table::as.data.table(periods))
    }
    if (is.numeric(periods) && !inherits(periods, c("Date", "POSIXt"))) {
        years <- shift_spec__years_value(periods, arg)
        checkmate::assert_integerish(
            years,
            lower = 1900,
            any.missing = FALSE,
            min.len = 1L,
            unique = TRUE
        )
        values <- as.list(as.integer(years))
        names(values) <- as.character(years)
        return(do.call(epw_morph_periods, values))
    }
    if (
        !is.list(periods) ||
            is.null(names(periods)) ||
            any(!nzchar(names(periods)))
    ) {
        cli::cli_abort(
            "`{arg}` must be target years, a period table, or a named list of years."
        )
    }
    values <- lapply(seq_along(periods), function(i) {
        shift_spec__years_value(
            periods[[i]],
            sprintf("%s$%s", arg, names(periods)[[i]])
        )
    })
    do.call(epw_morph_periods, stats::setNames(values, names(periods)))
}
# }}}

# Build a one-period table from the common years + period_name shorthand.
# shift_spec__periods_from_years {{{
shift_spec__periods_from_years <- function(
    years,
    period = "future",
    arg = "years"
) {
    checkmate::assert_string(period, min.chars = 1L)
    years <- shift_spec__years_value(years, arg = arg)
    do.call(epw_morph_periods, stats::setNames(list(years), period))
}
# }}}

# Let high-level APIs accept named variable sets while leaving explicit CMIP
# variable IDs untouched.
# shift_spec__variables_value {{{
shift_spec__variables_value <- function(variables, recipe = NULL) {
    if (is.null(variables)) {
        return(epw_morph_variables(shift_stage__coalesce(
            recipe,
            "recommended"
        )))
    }
    if (
        inherits(variables, "epw_morph_recipe") ||
            inherits(variables, "EpwMorphBackend")
    ) {
        return(epw_morph_variables(variables))
    }
    variables <- as.character(variables)
    if (
        length(variables) == 1L &&
            variables %in%
                c(names(EPW_MORPH_VARIABLE_LEVELS), epw_morph_backends())
    ) {
        return(epw_morph_variables(variables))
    }
    variables[!is.na(variables) & nzchar(variables)]
}
# }}}

# Validate middle-layer stage options before a plan is created so misspellings
# and attempts to override workflow-wide policies cannot be silently ignored.
# shift_spec__validate_stage_options {{{
shift_spec__validate_stage_options <- function(x, stage, allowed) {
    checkmate::assert_list(x, names = "unique")
    if (length(x) && (is.null(names(x)) || any(!nzchar(names(x))))) {
        cli::cli_abort("Every `{stage}` stage option must be named.")
    }
    workflow_fields <- c(
        "strict",
        "allow_partial",
        "resume",
        "overwrite",
        "complete_only",
        "run",
        "download",
        "method"
    )
    duplicated_policy <- intersect(names(x), workflow_fields)
    if (length(duplicated_policy)) {
        cli::cli_abort(c(
            "`{stage}` cannot override workflow control field(s): {.field {duplicated_policy}}.",
            "i" = "Configure workflow-wide behaviour with {.fn shift_control}."
        ))
    }
    unknown <- setdiff(names(x), allowed)
    if (length(unknown)) {
        cli::cli_abort("Unknown `{stage}` stage option(s): {.field {unknown}}.")
    }
    x
}
# }}}

# Build the immutable user case matrix before member and grid auto-selection;
# unresolved dimensions remain explicit missing values until the resolver pins
# them for the persisted run.
# shift_spec__expected_cases {{{
shift_spec__expected_cases <- function(request, periods) {
    request_meta <- request@meta
    sources <- shift_stage__coalesce(
        request_meta$source,
        request_meta$filters$source_id
    )
    experiments <- shift_stage__coalesce(
        request_meta$experiment,
        request_meta$filters$experiment_id
    )
    members <- shift_stage__coalesce(
        request_meta$variant,
        request_meta$filters$variant_label
    )
    grids <- request_meta$filters$grid_label
    scalar_or_missing <- function(value) {
        value <- as.character(value)
        if (length(value)) value else NA_character_
    }
    sources <- scalar_or_missing(sources)
    experiments <- scalar_or_missing(experiments)
    members <- scalar_or_missing(members)
    grids <- scalar_or_missing(grids)
    period_names <- unique(as.character(periods$period))

    cases <- data.table::CJ(
        source_id = sources,
        experiment_id = experiments,
        variant_label = members,
        grid_label = grids,
        period = period_names,
        unique = TRUE
    )
    # Keep the exact requested year set as a list column because coverage is a
    # case-level contract, not just a min/max time filter.
    years_col <- lapply(cases$period, function(value) {
        as.integer(periods[periods[["period"]] == value, year])
    })
    case_ids <- vapply(
        seq_len(nrow(cases)),
        function(i) {
            state__hash(
                cases$source_id[[i]],
                cases$experiment_id[[i]],
                cases$variant_label[[i]],
                cases$grid_label[[i]],
                cases$period[[i]],
                years_col[[i]]
            )
        },
        character(1L)
    )
    data.table::set(cases, j = "years", value = years_col)
    data.table::set(cases, j = "case_id", value = case_ids)
    data.table::set(cases, j = "required", value = TRUE)
    data.table::set(cases, j = "status", value = "planned")
    data.table::set(cases, j = "output_id", value = NA_character_)
    data.table::set(cases, j = "export_path", value = NA_character_)
    data.table::set(cases, j = "missing_reason", value = NA_character_)
    data.table::setcolorder(
        cases,
        c(
            "case_id",
            "source_id",
            "experiment_id",
            "variant_label",
            "grid_label",
            "period",
            "years",
            "required",
            "status",
            "output_id",
            "export_path",
            "missing_reason"
        )
    )
    cases[]
}
# }}}

# Choose CMIP table defaults that match the most common atmospheric frequencies.
# shift_spec__cmip6_table_id {{{
shift_spec__cmip6_table_id <- function(frequency) {
    frequency <- as.character(frequency)[[1L]]
    switch(
        frequency,
        mon = "Amon",
        day = "day",
        `3hr` = "3hr",
        `3hrPt` = "3hr",
        `6hr` = "6hr",
        `6hrPt` = "6hr",
        NULL
    )
}
# }}}

# Validate a scalar or fully named variable mapping shared by CMIP6 frequency
# and table specifications, preserving mapping names across list/vector input.
# shift_spec__named_mapping {{{
shift_spec__named_mapping <- function(
    value,
    list_msg,
    unnamed_msg,
    empty_name_msg,
    dup_name_msg = empty_name_msg,
    na_name_msg = empty_name_msg
) {
    if (is.list(value)) {
        nms <- names(value)
        if (is.null(nms) || anyNA(nms) || any(!nzchar(nms))) {
            cli::cli_abort(list_msg)
        }
        value <- vapply(
            value,
            function(item) {
                checkmate::assert_string(item, min.chars = 1L)
                item
            },
            character(1L)
        )
    }
    checkmate::assert_character(value, any.missing = FALSE, min.len = 1L)
    nms <- names(value)
    value <- as.character(value)
    names(value) <- nms
    if (!is.null(nms) && anyNA(nms)) {
        cli::cli_abort(na_name_msg)
    }
    named <- !is.null(nms) && any(nzchar(nms))
    if (!isTRUE(named)) {
        if (length(value) != 1L) {
            cli::cli_abort(unnamed_msg)
        }
        names(value) <- NULL
        return(value)
    }
    if (any(!nzchar(nms))) {
        cli::cli_abort(empty_name_msg)
    }
    if (anyDuplicated(nms)) {
        cli::cli_abort(dup_name_msg)
    }
    value
}
# }}}

# Validate scalar and variable-specific CMIP6 frequency specifications without
# discarding names that are needed after a broad multi-frequency ESGF query.
# shift_spec__cmip6_frequency_spec {{{
shift_spec__cmip6_frequency_spec <- function(frequency, variables = NULL) {
    frequency <- shift_spec__named_mapping(
        frequency,
        list_msg = "A list supplied as `frequency` must name every variable.",
        unnamed_msg = "An unnamed `frequency` value must contain one CMIP6 frequency.",
        empty_name_msg = "A variable-specific `frequency` vector must have unique, non-empty variable names.",
        na_name_msg = "A variable-specific `frequency` vector cannot have missing names."
    )
    frequency_names <- names(frequency)
    if (!is.null(frequency_names) && !is.null(variables)) {
        variables <- unique(as.character(variables))
        unknown <- setdiff(frequency_names, variables)
        missing <- setdiff(variables, frequency_names)
        if (length(unknown)) {
            cli::cli_abort(
                "`frequency` contains variable(s) not used by the request: {.val {unknown}}."
            )
        }
        if (length(missing)) {
            cli::cli_abort(
                "`frequency` must specify every requested variable; missing {.val {missing}}."
            )
        }
        frequency <- frequency[variables]
    }
    frequency
}
# }}}

# Expand one scalar CMIP6 frequency or retain an explicit variable mapping so
# downstream table selection and File coverage use the same source semantics.
# shift_spec__cmip6_variable_frequencies {{{
shift_spec__cmip6_variable_frequencies <- function(variables, frequency) {
    variables <- unique(as.character(variables))
    checkmate::assert_character(
        variables,
        any.missing = FALSE,
        min.len = 1L
    )
    frequency <- shift_spec__cmip6_frequency_spec(frequency, variables)
    if (is.null(names(frequency))) {
        return(stats::setNames(
            rep(frequency[[1L]], length(variables)),
            variables
        ))
    }
    frequency
}
# }}}

# Validate the two supported table-selection forms. An unnamed scalar pins all
# variables to one table, while a fully named vector overrides only the named
# variables and leaves the remainder on their automatic tables.
# shift_spec__cmip6_table_spec {{{
shift_spec__cmip6_table_spec <- function(table, null.ok = TRUE) {
    if (is.null(table)) {
        if (isTRUE(null.ok)) {
            return(NULL)
        }
        cli::cli_abort("`table` cannot be `NULL` here.")
    }
    shift_spec__named_mapping(
        table,
        list_msg = "A list supplied as `table` must have one name for every variable override.",
        unnamed_msg = "An unnamed `table` value must be a single table ID.",
        empty_name_msg = "A named `table` vector must name every element.",
        dup_name_msg = "Variable names in `table` must be unique."
    )
}
# }}}

# Resolve each requested source variable to its CMIP6 table. Snow depth is a
# land-state variable in LImon; all other monthly inputs retain the atmospheric
# Amon default unless the caller pins or overrides them explicitly.
# shift_spec__cmip6_variable_tables {{{
shift_spec__cmip6_variable_tables <- function(
    variables,
    frequency,
    table = NULL
) {
    variables <- unique(as.character(variables))
    checkmate::assert_character(variables, any.missing = FALSE, min.len = 1L)
    table <- shift_spec__cmip6_table_spec(table)
    frequencies <- shift_spec__cmip6_variable_frequencies(variables, frequency)
    defaults <- vapply(
        frequencies,
        function(value) {
            shift_stage__coalesce(
                shift_spec__cmip6_table_id(value),
                NA_character_
            )
        },
        character(1L)
    )
    unresolved <- names(defaults)[is.na(defaults)]
    if (length(unresolved) && is.null(table)) {
        cli::cli_abort(
            "Cannot infer a CMIP6 table for variable(s) {.val {unresolved}}; set `table` explicitly."
        )
    }
    out <- defaults
    if ("snd" %in% variables && identical(frequencies[["snd"]], "mon")) {
        out[["snd"]] <- "LImon"
    }
    if (is.null(table)) {
        return(out)
    }
    if (is.null(names(table))) {
        out[] <- table[[1L]]
        return(out)
    }
    unknown <- setdiff(names(table), variables)
    if (length(unknown)) {
        cli::cli_abort(
            "`table` contains override(s) for variables not used by the recipe: {.val {unknown}}."
        )
    }
    out[names(table)] <- unname(table)
    if (anyNA(out)) {
        unresolved <- names(out)[is.na(out)]
        cli::cli_abort(
            "`table` must specify variable(s) whose CMIP6 table cannot be inferred: {.val {unresolved}}."
        )
    }
    out
}
# }}}

# Interpret one direct request table as a pin, while treating a multi-table
# query filter as discovery breadth whose variable mapping must be inferred.
# shift_spec__cmip6_request_table_spec {{{
shift_spec__cmip6_request_table_spec <- function(table_id) {
    if (is.null(table_id) || length(table_id) != 1L) {
        return(NULL)
    }
    table_id
}
# }}}

# shift_spec__is_epw_object {{{
shift_spec__is_epw_object <- function(x) {
    inherits(x, "EpwFile") || epw_file_is_external(x)
}
# }}}

# shift_spec__is_epw_path {{{
shift_spec__is_epw_path <- function(x) {
    is.character(x) &&
        length(x) == 1L &&
        identical(tolower(tools::file_ext(x)), "epw")
}
# }}}

# shift_spec__location_value {{{
shift_spec__location_value <- function(location, names) {
    if (is.null(location)) {
        return(NULL)
    }
    if (is.data.frame(location)) {
        if (!nrow(location)) {
            return(NULL)
        }
        for (name in names) {
            if (name %in% names(location)) {
                value <- location[[name]][[1L]]
                if (!is.na(value) && nzchar(as.character(value))) {
                    return(value)
                }
            }
        }
        return(NULL)
    }
    for (name in names) {
        value <- location[[name]]
        if (
            !is.null(value) &&
                length(value) &&
                !is.na(value[[1L]]) &&
                nzchar(as.character(value[[1L]]))
        ) {
            return(value[[1L]])
        }
    }
    NULL
}
# }}}

# Read only the LOCATION header for path-backed site defaults; weather data
# remain unopened until extraction or generation actually needs them.
# shift_spec__epw_location {{{
shift_spec__epw_location <- function(epw) {
    if (is.null(epw)) {
        return(NULL)
    }
    epw_obj <- if (shift_spec__is_epw_path(epw)) {
        if (!file.exists(epw)) {
            cli::cli_abort("EPW file does not exist: {.path {epw}}.")
        }
        return(epw_file_location(readLines(epw, n = 1L, warn = FALSE)))
    } else if (shift_spec__is_epw_object(epw)) {
        epw_file_coerce(epw)
    } else {
        cli::cli_abort(
            "`epw` must be an EPW file path or an object inheriting from {.cls Epw} or {.cls EpwFile}."
        )
    }
    epw_obj$location()
}
# }}}

# shift_spec__site_default_id {{{
shift_spec__site_default_id <- function(epw, location) {
    if (shift_spec__is_epw_path(epw)) {
        return(tools::file_path_sans_ext(basename(epw)))
    }
    id <- shift_spec__location_value(
        location,
        c("wmo_number", "city", "location")
    )
    if (is.null(id)) {
        return("site")
    }
    as.character(id)
}
# }}}

# Extract canonical site metadata fields from a parsed EPW LOCATION record.
# shift_spec__epw_metadata {{{
shift_spec__epw_metadata <- function(location) {
    if (is.null(location)) {
        return(list())
    }
    num_val <- function(keys) {
        val <- shift_spec__location_value(location, keys)
        if (is.null(val)) {
            return(NULL)
        }
        num <- suppressWarnings(as.numeric(val[[1L]]))
        if (length(num) == 1L && is.finite(num)) num else NULL
    }
    chr_val <- function(keys) {
        val <- shift_spec__location_value(location, keys)
        if (is.null(val)) {
            return(NULL)
        }
        txt <- trimws(as.character(val[[1L]]))
        if (length(txt) == 1L && !is.na(txt) && nzchar(txt)) txt else NULL
    }
    derived <- compact_list(list(
        timezone = num_val(c("time_zone", "timezone")),
        elevation = num_val("elevation"),
        state = chr_val(c("state_province", "state")),
        country = chr_val("country"),
        wmo_number = chr_val("wmo_number")
    ))
    derived$metadata_source <- "epw"
    derived
}
# }}}

# Merge EPW-derived metadata defaults with explicit caller overrides without
# mutating the caller's metadata list.
# shift_spec__merge_metadata {{{
shift_spec__merge_metadata <- function(defaults, overrides) {
    if (!length(defaults)) {
        return(if (length(overrides)) as.list(overrides) else list())
    }
    merged <- defaults
    if (length(overrides)) {
        for (nm in names(overrides)) {
            merged[nm] <- list(overrides[[nm]])
        }
    }
    merged
}
# }}}

# Injectable wrapper around optional lutz::tz_lookup_coords() for
# administrative timezone resolution without longitude approximation.
# Uses exact polygon boundaries ("accurate") when sf is installed and falls
# back to lutz's built-in administrative lookup ("fast", zero sf dependency)
# otherwise.
# shift_spec__lutz_lookup {{{
shift_spec__lutz_lookup <- function(lat, lon) {
    if (!rlang::is_installed("lutz")) {
        cli::cli_abort(
            "Install the optional {.pkg lutz} package or supply {.field timezone} explicitly."
        )
    }
    method <- if (rlang::is_installed("sf")) "accurate" else "fast"
    if (identical(method, "fast")) {
        lutz::tz_lookup_coords(
            lat = lat,
            lon = lon,
            method = method,
            warn = FALSE
        )
    } else {
        lutz::tz_lookup_coords(lat = lat, lon = lon, method = method)
    }
}
# }}}

# Convert an IANA timezone name to its standard (non-DST) UTC offset in hours
# across both Northern and Southern hemispheres.
# shift_spec__iana_standard_offset {{{
shift_spec__iana_standard_offset <- function(iana_tz) {
    checkmate::assert_string(iana_tz, min.chars = 1L)
    known <- OlsonNames()
    if (length(known) && !(iana_tz %in% known)) {
        cli::cli_abort(
            "Unrecognized IANA timezone {.val {iana_tz}}; supply {.field timezone} explicitly."
        )
    }
    utc_ref <- as.POSIXct(
        c("2025-01-15 12:00:00", "2025-07-15 12:00:00"),
        tz = "UTC"
    )
    lt <- as.POSIXlt(utc_ref, tz = iana_tz)
    gmtoff <- lt$gmtoff
    if (
        !is.null(gmtoff) &&
            length(gmtoff) == 2L &&
            all(is.finite(gmtoff))
    ) {
        offsets <- as.numeric(gmtoff) / 3600
    } else {
        local_as_utc <- as.POSIXct(
            format(utc_ref, "%Y-%m-%d %H:%M:%S", tz = iana_tz),
            tz = "UTC"
        )
        offsets <- as.numeric(difftime(local_as_utc, utc_ref, units = "hours"))
    }
    if (!all(is.finite(offsets))) {
        cli::cli_abort(
            "Could not compute a standard UTC offset for IANA timezone {.val {iana_tz}}."
        )
    }
    # DST always advances local clocks ahead of standard time in both
    # hemispheres, so the lower of the January and July offsets is the standard
    # non-DST UTC offset.
    min(offsets)
}
# }}}

# Resolve a coordinate pair's standard UTC offset via optional lutz boundaries.
# Never approximate timezone from longitude.
# shift_spec__resolve_timezone_lutz {{{
shift_spec__resolve_timezone_lutz <- function(lat, lon) {
    checkmate::assert_number(lat, lower = -90, upper = 90, finite = TRUE)
    checkmate::assert_number(lon, lower = -180, upper = 360, finite = TRUE)
    lon_norm <- if (lon > 180) lon - 360 else lon
    iana_tz <- shift_spec__lutz_lookup(lat = lat, lon = lon_norm)
    if (
        is.null(iana_tz) ||
            !length(iana_tz) ||
            is.na(iana_tz[[1L]]) ||
            !nzchar(trimws(as.character(iana_tz[[1L]])))
    ) {
        cli::cli_abort(c(
            "Could not resolve an administrative timezone for coordinates ({lat}, {lon}).",
            "i" = "Supply {.field timezone} explicitly in site metadata or the sites table."
        ))
    }
    iana_tz <- trimws(as.character(iana_tz[[1L]]))
    if (
        grepl("^Etc/(GMT|UTC)", iana_tz, ignore.case = TRUE) ||
            toupper(iana_tz) %in% c("UTC", "GMT")
    ) {
        cli::cli_abort(c(
            "Coordinates ({lat}, {lon}) resolved to open-ocean or non-administrative timezone {.val {iana_tz}}.",
            "i" = "Longitude-band offsets are never accepted automatically; supply {.field timezone} explicitly in site metadata or the sites table."
        ))
    }
    offset <- shift_spec__iana_standard_offset(iana_tz)
    list(
        timezone = offset,
        iana_timezone = iana_tz,
        timezone_source = "lutz"
    )
}
# }}}

# Build a list of ShiftSite objects from a tabular sites specification.
# shift_spec__sites_from_table {{{
shift_spec__sites_from_table <- function(df) {
    checkmate::assert_data_frame(df, min.rows = 1L)
    cols <- names(df)
    has_epw <- "epw" %in% cols
    has_coords <- all(c("id", "lon", "lat") %in% cols)
    if (!has_epw && !has_coords) {
        cli::cli_abort(
            "A sites table must contain columns {.field id}, {.field lon}, and {.field lat} (or an {.field epw} column)."
        )
    }
    col_or_null <- function(name) {
        if (name %in% cols) df[[name]] else NULL
    }
    col_id <- col_or_null("id")
    col_lon <- col_or_null("lon")
    col_lat <- col_or_null("lat")
    col_label <- col_or_null("label")
    col_epw <- col_or_null("epw")
    col_tz <- col_or_null("timezone")
    col_elev <- col_or_null("elevation")
    col_state <- col_or_null("state")
    col_country <- col_or_null("country")
    col_wmo <- col_or_null("wmo_number")

    scalar_cell <- function(col, i, name) {
        if (is.null(col)) {
            return(NULL)
        }
        v <- col[[i]]
        if (is.null(v) || !length(v)) {
            return(NULL)
        }
        if (length(v) != 1L) {
            cli::cli_abort(
                "Column {.field {name}} must contain scalar values (row {i} has length {length(v)})."
            )
        }
        if (is.na(v)) {
            return(NULL)
        }
        v
    }
    chr_cell <- function(col, i, name, allow_integerish = FALSE) {
        v <- scalar_cell(col, i, name)
        if (is.null(v)) {
            return(NULL)
        }
        if (
            isTRUE(allow_integerish) &&
                is.numeric(v) &&
                is.finite(v) &&
                abs(v - round(v)) <= sqrt(.Machine$double.eps)
        ) {
            return(format(round(v), scientific = FALSE, trim = TRUE))
        }
        if (!is.character(v) && !is.factor(v)) {
            cli::cli_abort("Column {.field {name}} must be character.")
        }
        txt <- as.character(v)
        if (!nzchar(trimws(txt))) NULL else txt
    }
    num_cell <- function(col, i, name) {
        v <- scalar_cell(col, i, name)
        if (is.null(v)) {
            return(NULL)
        }
        if (!is.numeric(v)) {
            cli::cli_abort("Column {.field {name}} must be numeric.")
        }
        if (!is.finite(v)) {
            cli::cli_abort(
                "Column {.field {name}} contains a non-finite value at row {i}."
            )
        }
        as.numeric(v)
    }

    n <- nrow(df)
    sites <- vector("list", n)
    for (i in seq_len(n)) {
        meta_i <- compact_list(list(
            timezone = num_cell(col_tz, i, "timezone"),
            elevation = num_cell(col_elev, i, "elevation"),
            state = chr_cell(col_state, i, "state"),
            country = chr_cell(col_country, i, "country"),
            wmo_number = chr_cell(
                col_wmo,
                i,
                "wmo_number",
                allow_integerish = TRUE
            )
        ))
        sites[[i]] <- shift_site(
            id = chr_cell(col_id, i, "id"),
            lon = num_cell(col_lon, i, "lon"),
            lat = num_cell(col_lat, i, "lat"),
            label = chr_cell(col_label, i, "label"),
            epw = chr_cell(col_epw, i, "epw"),
            metadata = meta_i
        )
    }
    sites
}
# }}}

# Flatten heterogeneous site inputs into a plain list of ShiftSite objects.
# shift_spec__sites_collect {{{
shift_spec__sites_collect <- function(x, dots) {
    if (length(dots)) {
        nms <- names(dots)
        if (!is.null(nms) && any(nzchar(nms))) {
            bad <- nms[nzchar(nms)]
            cli::cli_abort(
                "Unexpected named argument(s) in `...`: {.arg {bad}}."
            )
        }
    }
    if (is.null(x) && !length(dots)) {
        cli::cli_abort(
            "Supply at least one site, a sites data.frame, or EPW path(s)."
        )
    }
    if (is.data.frame(x)) {
        if (length(dots)) {
            cli::cli_abort(
                "Cannot combine a sites data.frame with additional `...` arguments."
            )
        }
        return(shift_spec__sites_from_table(x))
    }

    is_plain_list <- function(obj) {
        is.list(obj) &&
            !is.data.frame(obj) &&
            !S7::S7_inherits(obj, S7::S7_object) &&
            !shift_spec__is_epw_object(obj)
    }

    raw_items <- c(if (!is.null(x)) list(x), dots)
    pieces <- vector("list", length(raw_items))
    for (i in seq_along(raw_items)) {
        item <- raw_items[[i]]
        if (is_plain_list(item)) {
            if (!length(item)) {
                cli::cli_abort("Site list input must not be empty.")
            }
            sub_pieces <- vector("list", length(item))
            for (j in seq_along(item)) {
                el <- item[[j]]
                sub_pieces[[j]] <- if (S7::S7_inherits(el, ShiftSite)) {
                    list(el)
                } else if (S7::S7_inherits(el, ShiftSites)) {
                    el@sites
                } else if (shift_spec__is_epw_object(el)) {
                    list(shift_site(el))
                } else if (is.character(el)) {
                    if (
                        !length(el) ||
                            anyNA(el) ||
                            any(!nzchar(trimws(el)))
                    ) {
                        cli::cli_abort(
                            "EPW paths must be non-empty character strings."
                        )
                    }
                    lapply(el, shift_site)
                } else {
                    cli::cli_abort(
                        "Each element of a sites list must be a {.cls ShiftSite}, {.cls ShiftSites}, EPW path, or EPW object."
                    )
                }
            }
            pieces[[i]] <- unlist(
                sub_pieces,
                recursive = FALSE,
                use.names = FALSE
            )
        } else if (S7::S7_inherits(item, ShiftSite)) {
            pieces[[i]] <- list(item)
        } else if (S7::S7_inherits(item, ShiftSites)) {
            pieces[[i]] <- item@sites
        } else if (shift_spec__is_epw_object(item)) {
            pieces[[i]] <- list(shift_site(item))
        } else if (is.character(item)) {
            if (
                !length(item) ||
                    anyNA(item) ||
                    any(!nzchar(trimws(item)))
            ) {
                cli::cli_abort(
                    "EPW paths must be non-empty character strings."
                )
            }
            out_chr <- vector("list", length(item))
            for (k in seq_along(item)) {
                out_chr[[k]] <- shift_site(item[[k]])
            }
            pieces[[i]] <- out_chr
        } else {
            cli::cli_abort(
                "Unsupported input for {.fn shift_sites}; supply a data.frame, EPW path(s), {.cls ShiftSite}, {.cls ShiftSites}, or a list of sites."
            )
        }
    }
    sites <- unlist(pieces, recursive = FALSE, use.names = FALSE)
    if (!length(sites)) {
        cli::cli_abort("Supply at least one site.")
    }
    sites
}
# }}}

# Normalize ShiftSite, ShiftSites, or a list of ShiftSite objects to a
# validated plain list of ShiftSite objects with unique IDs.
# shift_spec__normalize_sites {{{
shift_spec__normalize_sites <- function(sites, require_epw = FALSE) {
    checkmate::assert_flag(require_epw)
    if (S7::S7_inherits(sites, ShiftSite)) {
        sites <- list(sites)
    } else if (S7::S7_inherits(sites, ShiftSites)) {
        sites <- sites@sites
    }
    if (
        !is.list(sites) ||
            !length(sites) ||
            !all(vapply(sites, S7::S7_inherits, logical(1L), class = ShiftSite))
    ) {
        cli::cli_abort(
            "`sites` must be a shift_site() object, a shift_sites() collection, or a non-empty list of shift_site() objects."
        )
    }
    ids <- vapply(sites, function(site) site@id, character(1L))
    checkmate::assert_character(
        ids,
        any.missing = FALSE,
        unique = TRUE,
        min.chars = 1L
    )
    if (any(!nzchar(trimws(ids)))) {
        cli::cli_abort("Every site ID must contain a non-whitespace character.")
    }
    if (isTRUE(require_epw)) {
        for (site in sites) {
            if (is.null(site@epw)) {
                cli::cli_abort(
                    "Site {.val {site@id}} needs a baseline EPW for future-weather generation."
                )
            }
        }
    }
    unname(sites)
}
# }}}

# shift_spec__resolve_epw {{{
shift_spec__resolve_epw <- function(x) {
    if (S7::S7_inherits(x, ShiftSite)) {
        x <- x@epw
    }
    if (is.null(x)) {
        cli::cli_abort("A baseline EPW file is required.")
    }
    if (is.character(x) && length(x) == 1L) {
        return(epw_file_read(x))
    }
    if (shift_spec__is_epw_object(x)) {
        return(epw_file_coerce(x))
    }
    cli::cli_abort(
        "A baseline EPW must be a file path or an object inheriting from {.cls Epw} or {.cls EpwFile}."
    )
}
# }}}

# constructors
#' Store-native shift workflow API
#'
#' @description
#' `shift_*()` functions provide a stage-oriented workflow facade over the
#' package's query, store, download, and morphing infrastructure. Each step
#' returns a small S7 stage object that can be printed, inspected, saved, and
#' passed to the next step without manually passing manifest IDs.
#' Saved runs and method/model batches can be reopened with [shift_get()],
#' identified cleanly via [shift_id()] (`batch_id` for `ShiftBatch`, `run_id`
#' for `ShiftRun`, or the primary persisted stage ID—or `NA_character_` when
#' unpersisted—for other `ShiftStage` objects), and inspected with
#' [shift_status()], [shift_summary()], [shift_outputs()], [shift_data()], and
#' [shift_inspect()] (tabular views return [shift_table] objects).
#' [shift_watch()] follows all active children; [shift_resume()] starts saved
#' child plans or resumes interrupted runs independently.
#'
#' @param provider Climate data provider. The first implementation supports
#'   `"esgf"`.
#' @param project Optional provider project, for example `"CMIP6"`.
#' @param frequency Provider-neutral frequency field.
#'   Values must use the selected provider's controlled vocabulary.
#'   In [shift_cmip6()], an unnamed scalar `frequency` applies to every transform
#'   input, while a named character vector assigns one frequency to every
#'   source variable so `3hrPt`, `3hr`, and `day` data can be collected together.
#'   Values are not translated; for ESGF, use exact facet values such as
#'   `project = "CMIP6"` and `frequency = "mon"`.
#' @param time Optional request or extraction time filter. Numeric years such as
#'   `2060L` are expanded to the full UTC year; otherwise supply one or two
#'   date-time values accepted by the provider/store.
#' @param variables Provider-neutral request alias in [shift_request()], optional
#'   extraction variables in [shift_extract()], or optional variables to read in
#'   [shift_data()].
#' @param filters Provider-specific query filters in [shift_request()], or
#'   extraction filters in [shift_extract()].
#' @param options Provider-specific request options. For ESGF, `index_node` and
#'   `time_filter_method` are recognized.
#' @param id Optional site identifier in [shift_site()] (if `id` is an EPW file
#'   path and `epw` is `NULL`, it is treated as `epw`), or a persisted run/batch
#'   ID in [shift_get()].
#' @param lon,lat Optional site longitude and latitude. Missing values are read
#'   from the EPW LOCATION header when `epw` is supplied.
#' @param epw A baseline EPW path, internal `EpwFile`, or external object
#'   inheriting from `"Epw"` in site and task APIs.
#' @param metadata Optional site metadata.
#' @param ... Additional provider-specific filters or workflow options. In
#'   [shift_reference()], forwarded historical options include `experiment`,
#'   `activity`, `match`, `filters`, `options`, `collect`, and `extract`.
#'
#' @return A shift stage or specification object, or—depending on the helper—a
#'   scalar status or identifier (`shift_status()`, `shift_id()`) or a
#'   [shift_table] inspection table (`shift_outputs()`, `shift_data()`, and
#'   tabular `shift_inspect()` views).
#'
#' @name shift_api
NULL

#' @rdname shift_api
#' @export
# shift_request {{{
shift_request <- function(
    provider = "esgf",
    project = NULL,
    model = NULL,
    scenarios = NULL,
    member = NULL,
    variables = NULL,
    frequency = NULL,
    time = NULL,
    filters = list(),
    options = list(),
    ...
) {
    checkmate::assert_string(provider, min.chars = 1L)
    provider <- tolower(provider)
    checkmate::assert_string(project, null.ok = TRUE)
    checkmate::assert_character(
        model,
        any.missing = FALSE,
        min.len = 1L,
        null.ok = TRUE
    )
    checkmate::assert_character(
        scenarios,
        any.missing = FALSE,
        min.len = 1L,
        null.ok = TRUE
    )
    checkmate::assert_character(
        member,
        any.missing = FALSE,
        min.len = 1L,
        null.ok = TRUE
    )
    checkmate::assert_character(
        variables,
        any.missing = FALSE,
        min.len = 1L,
        null.ok = TRUE
    )
    checkmate::assert_character(
        frequency,
        any.missing = FALSE,
        min.len = 1L,
        null.ok = TRUE
    )
    if (!is.null(time)) {
        checkmate::assert_atomic_vector(
            time,
            any.missing = FALSE,
            min.len = 1L,
            max.len = 2L
        )
        time <- shift_spec__time_window(time)
    }
    checkmate::assert_list(filters, names = "unique")
    checkmate::assert_list(options, names = "unique")

    dots <- list(...)
    if (length(dots)) {
        nms <- names(dots)
        if (is.null(nms) || any(!nzchar(nms))) {
            cli::cli_abort(
                "Additional request filters supplied in `...` must be named."
            )
        }
        filters <- utils::modifyList(filters, dots)
    }

    meta <- list(
        provider = provider,
        project = project,
        source = model,
        experiment = scenarios,
        variant = member,
        variables = variables,
        frequency = frequency,
        time = time,
        filters = filters,
        options = options
    )

    shift_stage__new(ShiftRequest, "request", meta = meta)
}
# }}}

#' @rdname shift_api
#' @export
# shift_site {{{
shift_site <- function(
    id = NULL,
    lon = NULL,
    lat = NULL,
    label = NULL,
    epw = NULL,
    metadata = list()
) {
    if (
        is.null(epw) &&
            (shift_spec__is_epw_path(id) || shift_spec__is_epw_object(id))
    ) {
        epw <- id
        id <- NULL
    }
    if (epw_file_is_external(epw)) {
        # Convert once at the public site boundary so every downstream stage
        # sees only the internal EPW protocol.
        epw <- epw_file_coerce(epw)
    }

    needs_location <- is.null(id) ||
        is.null(lon) ||
        is.null(lat) ||
        is.null(label)
    can_read_epw <- !is.null(epw) &&
        (shift_spec__is_epw_object(epw) ||
            (shift_spec__is_epw_path(epw) && file.exists(epw)))
    location <- if (needs_location || can_read_epw) {
        shift_spec__epw_location(epw)
    } else {
        NULL
    }
    if (is.null(lon)) {
        lon <- shift_spec__location_value(location, c("longitude", "lon"))
    }
    if (is.null(lat)) {
        lat <- shift_spec__location_value(location, c("latitude", "lat"))
    }
    if (is.null(id)) {
        id <- shift_spec__site_default_id(epw, location)
    }
    if (is.null(label)) {
        label <- shift_spec__location_value(location, c("city", "location"))
    }

    checkmate::assert_string(id, min.chars = 1L)
    checkmate::assert_number(lon, lower = -180, upper = 360, finite = TRUE)
    checkmate::assert_number(lat, lower = -90, upper = 90, finite = TRUE)
    checkmate::assert_string(label, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_list(metadata, names = "unique")

    epw_meta <- shift_spec__epw_metadata(location)
    merged_metadata <- shift_spec__merge_metadata(epw_meta, metadata)

    ShiftSite(
        id = id,
        lon = lon,
        lat = lat,
        label = label,
        epw = epw,
        metadata = merged_metadata
    )
}
# }}}

#' @rdname shift_api
#' @param timezone_resolver Administrative timezone resolution policy for
#'   [shift_sites()]: `"strict"` (default) keeps only explicit or EPW-inherited
#'   timezones and never fabricates missing values; `"lutz"` resolves missing
#'   timezones for coordinate-only sites via optional `lutz::tz_lookup_coords()`
#'   and records the standard (non-DST) UTC offset, `iana_timezone`, and
#'   `timezone_source = "lutz"` in each site's metadata.
#' @export
# shift_sites {{{
shift_sites <- function(
    x = NULL,
    ...,
    timezone_resolver = c("strict", "lutz")
) {
    timezone_resolver <- match.arg(timezone_resolver)
    site_list <- shift_spec__sites_collect(x, list(...))
    if (identical(timezone_resolver, "lutz")) {
        for (i in seq_along(site_list)) {
            site <- site_list[[i]]
            tz <- site@metadata$timezone
            has_tz <- is.numeric(tz) && length(tz) == 1L && is.finite(tz)
            if (!has_tz && is.null(site@epw)) {
                resolved <- shift_spec__resolve_timezone_lutz(
                    lat = site@lat,
                    lon = site@lon
                )
                meta <- site@metadata
                meta$timezone <- resolved$timezone
                meta$iana_timezone <- resolved$iana_timezone
                meta$timezone_source <- resolved$timezone_source
                site@metadata <- meta
                site_list[[i]] <- site
            }
        }
    }
    ShiftSites(sites = unname(site_list))
}
# }}}

#' @rdname shift_api
#' @param model CMIP6 model selection. A positive whole number selects that
#'   many compatible models after complete File-year coverage is verified,
#'   preferring candidates that require fewer source files and then sorting by
#'   model/member/grid identity; a character vector selects explicit
#'   source/model IDs; `NULL` selects every compatible model. The default
#'   selects three models.
#' @param common A logical flag for batch candidate selection. `TRUE`
#'   (default) uses the same model/member/grid identities across methods.
#'   `FALSE` selects independently: a numeric `model` requests that many models
#'   per method, `NULL` keeps all compatible models, and explicit IDs limit the
#'   eligible pool. Every explicit model must qualify for at least one method.
#'   Different pools are reported in batch diagnostics; their results confound
#'   method differences with model selection. File-year coverage is checked
#'   before either selection policy is applied.
#' @param scenarios CMIP6 future scenario experiment IDs.
#' @param member Optional CMIP6 variant labels. In high-level automatic model
#'   discovery, `NULL` uses the required default `"r1i1p1f1"`.
#' @param grid Optional single CMIP6 grid label.
#' @param table Optional CMIP6 table selection. `NULL` automatically maps each
#'   transform input to its native table (including `snd` to `LImon`); an unnamed
#'   scalar pins every variable to one table; a named character vector
#'   overrides individual variables.
#' @param activity CMIP6 activity ID.
#' @param index_nodes Ordered ESGF index-node names or URLs used for failover.
#'   `NULL` defaults to `c("ORNL", "DKRZ", "CEDA", "NCI", "IPSL", "LIU")`, where
#'   `"ORNL"` (and alias `"LLNL"`) resolves to the ORNL ESGF 1.5 Bridge endpoint.
#' @param data_node Optional ESGF data-node filter.
#' @export
# shift_cmip6 {{{
shift_cmip6 <- function(
    model = 3L,
    scenarios,
    member = NULL,
    grid = NULL,
    frequency = NULL,
    table = NULL,
    activity = "ScenarioMIP",
    index_nodes = NULL,
    data_node = NULL,
    filters = list(),
    common = TRUE
) {
    # Numeric model input is a bounded automatic selection request. Internally
    # it remains distinct from explicit model IDs so persistence and discovery
    # do not confuse a count with a CMIP6 source identifier.
    n_models <- if (is.numeric(model)) {
        checkmate::assert_count(model, positive = TRUE)
        as.integer(model)
    } else {
        NULL
    }
    if (is.numeric(model)) {
        model <- NULL
    }
    if (!is.null(frequency)) {
        frequency <- shift_spec__cmip6_frequency_spec(frequency)
    }
    table <- shift_spec__cmip6_table_spec(table)
    index_nodes <- query__normalize_nodes(
        index_nodes,
        default = c(
            "ORNL",
            "DKRZ",
            "CEDA",
            "NCI",
            "IPSL",
            "LIU"
        )
    )
    ShiftCmip6Spec(
        model = model,
        n_models = n_models,
        scenarios = scenarios,
        member = member,
        grid = grid,
        frequency = frequency,
        table = table,
        activity = activity,
        index_nodes = index_nodes,
        data_node = data_node,
        filters = filters,
        common = common
    )
}
# }}}

# Resolve the exact CMIP6 frequency of every source variable from either an
# explicit climate override or the selected weather method's role contract.
# shift_spec__transform_cmip6_frequencies {{{
shift_spec__transform_cmip6_frequencies <- function(
    transform,
    variables,
    frequency = NULL
) {
    variables <- unique(as.character(variables))
    if (!is.null(frequency)) {
        return(shift_spec__cmip6_variable_frequencies(variables, frequency))
    }
    recipe <- transform__recipe(transform)
    declared <- morpher__recipe_required_frequency(recipe)
    if (is.null(declared) || !length(declared)) {
        cli::cli_abort(
            "Weather transformation {.val {transform@method}} does not declare a CMIP6 source frequency."
        )
    }
    if (is.null(names(declared))) {
        return(stats::setNames(
            rep(
                as.character(declared[[1L]]),
                length(variables)
            ),
            variables
        ))
    }
    output <- stats::setNames(rep(NA_character_, length(variables)), variables)
    shared <- unique(as.character(unname(declared)))
    optional <- transform@optional_variable_frequencies[["model_future"]]
    for (variable in variables) {
        value <- declared[[variable]]
        if (is.null(value) && !is.null(optional)) {
            value <- optional[[variable]]
        }
        if (is.null(value) && length(shared) == 1L) {
            value <- shared
        }
        if (is.null(value) || !length(value)) {
            cli::cli_abort(
                "Cannot infer a CMIP6 frequency for {.val {variable}} in weather transformation {.val {transform@method}}."
            )
        }
        output[[variable]] <- as.character(value[[1L]])
    }
    output
}
# }}}

# Translate one complete CMIP6 climate specification into the lower-level
# request consumed by the staged workflow and ESGF collector.
# shift_spec__request_from_cmip6 {{{
shift_spec__request_from_cmip6 <- function(climate, periods, transform) {
    recipe <- transform__recipe(transform)
    variables <- morpher__input_variables(recipe)
    frequencies <- shift_spec__transform_cmip6_frequencies(
        transform,
        variables,
        climate@frequency
    )
    tables <- shift_spec__cmip6_variable_tables(
        variables,
        frequencies,
        climate@table
    )
    request <- shift_spec__cmip6_scenario(
        source = climate@model,
        scenario = climate@scenarios,
        member = climate@member,
        years = periods$year,
        variables = variables,
        frequency = frequencies,
        activity = climate@activity,
        table_id = unique(unname(tables)),
        grid_label = climate@grid,
        data_node = climate@data_node,
        index_node = climate@index_nodes[[1L]],
        filters = climate@filters,
        # Dataset metadata constrains the remote search, while File metadata is
        # completed from DRS filenames before records enter the store.
        options = list(time_filter_method = "auto")
    )
    request_meta <- request@meta
    request_meta$time <- shift_spec__method_time_window(
        periods,
        recipe
    )
    request@meta <- request_meta
    request
}
# }}}

#' @rdname shift_api
#' @param allow_partial Whether a task-level run may complete with missing cases.
#' @param download Source-data policy in [shift_control()] (`"auto"`,
#'   `"always"`, or `"never"`).
#' @param extraction_method Grid extraction method used by [shift_control()] and
#'   [shift_extract()].
#' @param output_layout Output directory layout.
#' @param dry_run If `TRUE`, discover eligible datasets and return a planned
#'   batch without extracting climate values or generating EPWs. Cannot be
#'   combined with `background = TRUE`.
#' @param write_lock If `TRUE`, automatically write paired `spec.json` and
#'   `lock.json` reproducibility records upon terminal completion
#'   (`"completed"` or `"partial"`) across foreground, resumed, and background
#'   runs.
#' @param internal_outputs If `FALSE` (the default) and an export
#'   directory is configured, end-to-end runs publish verified EPW files
#'   atomically directly to the export directory without keeping duplicate
#'   internal store copies. When `TRUE`, both internal store copies and exported
#'   copies are retained.
#' @export
# shift_control {{{
shift_control <- function(
    strict = TRUE,
    allow_partial = FALSE,
    download = c("auto", "always", "never"),
    resume = TRUE,
    overwrite = FALSE,
    refresh = FALSE,
    extraction_method = "nearest",
    output_layout = c("nested", "flat"),
    dry_run = FALSE,
    background = FALSE,
    write_lock = FALSE,
    internal_outputs = FALSE
) {
    checkmate::assert_flag(strict)
    checkmate::assert_flag(allow_partial)
    download <- match.arg(download)
    checkmate::assert_flag(resume)
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(refresh)
    extraction_method <- match.arg(extraction_method, ESG_GRID_METHOD_CHOICES)
    output_layout <- match.arg(output_layout)
    checkmate::assert_flag(dry_run)
    checkmate::assert_flag(background)
    checkmate::assert_flag(write_lock)
    checkmate::assert_flag(internal_outputs)
    if (isTRUE(dry_run) && isTRUE(background)) {
        cli::cli_abort(
            "`dry_run = TRUE` cannot be combined with `background = TRUE`."
        )
    }

    ShiftControl(
        strict = strict,
        allow_partial = allow_partial,
        download = download,
        resume = resume,
        overwrite = overwrite,
        refresh = refresh,
        extraction_method = extraction_method,
        output_layout = output_layout,
        dry_run = dry_run,
        background = background,
        write_lock = write_lock,
        internal_outputs = internal_outputs
    )
}
# }}}

# shift_spec__cmip6_scenario {{{
shift_spec__cmip6_scenario <- function(
    source,
    scenario,
    member = NULL,
    years = NULL,
    variables = "recommended",
    frequency = "mon",
    activity = "ScenarioMIP",
    table_id = NULL,
    grid_label = NULL,
    data_node = NULL,
    index_node = NULL,
    filters = list(),
    options = list()
) {
    checkmate::assert_character(source, any.missing = FALSE, min.len = 1L)
    checkmate::assert_character(scenario, any.missing = FALSE, min.len = 1L)
    checkmate::assert_character(
        member,
        any.missing = FALSE,
        min.len = 1L,
        null.ok = TRUE
    )
    variables <- shift_spec__variables_value(variables)
    frequencies <- shift_spec__cmip6_variable_frequencies(variables, frequency)
    checkmate::assert_string(activity, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_character(
        table_id,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    checkmate::assert_string(grid_label, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(data_node, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(index_node, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_list(filters, names = "unique")
    checkmate::assert_list(options, names = "unique")

    time <- if (is.null(years)) {
        NULL
    } else {
        shift_spec__time_window(range(shift_spec__years_value(years)))
    }
    if (is.null(table_id)) {
        table_id <- unique(unname(shift_spec__cmip6_variable_tables(
            variables,
            frequencies
        )))
    }
    defaults <- compact_list(list(
        activity_id = activity,
        table_id = table_id,
        grid_label = grid_label,
        data_node = data_node
    ))
    options <- utils::modifyList(
        compact_list(list(index_node = index_node)),
        options
    )

    shift_request(
        provider = "esgf",
        project = "CMIP6",
        model = source,
        scenarios = scenario,
        member = member,
        variables = variables,
        frequency = frequencies,
        time = time,
        filters = utils::modifyList(defaults, filters),
        options = options
    )
}
# }}}

# Validate a transform-specific frequency contract before a task writes store state
# or attempts remote CMIP6 discovery.
# shift_spec__validate_transform_frequency {{{
shift_spec__validate_transform_frequency <- function(transform, frequency) {
    if (!S7::S7_inherits(transform, WeatherTransformSpec)) {
        cli::cli_abort("`transform` must be a {.cls WeatherTransformSpec}.")
    }
    recipe <- transform__recipe(transform)
    required <- morpher__recipe_required_frequency(recipe)
    if (is.null(required)) {
        return(invisible(TRUE))
    }
    variables <- morpher__input_variables(recipe)
    actual <- tryCatch(
        shift_spec__cmip6_variable_frequencies(variables, frequency),
        error = identity
    )
    required <- shift_spec__cmip6_variable_frequencies(variables, required)
    if (
        inherits(actual, "error") ||
            !identical(
                unname(actual[names(required)]),
                unname(required)
            )
    ) {
        shown <- paste(unique(as.character(frequency)), collapse = ", ")
        if (!nzchar(shown)) {
            shown <- "<missing>"
        }
        required_label <- paste(
            paste(names(required), required, sep = "="),
            collapse = ", "
        )
        cli::cli_abort(c(
            "Weather transformation {.val {transform@method}} requires CMIP frequencies {.val {required_label}}.",
            "x" = "The climate request uses {.val {shown}}.",
            "i" = "Set a variable-specific {.arg frequency} vector in the climate specification."
        ))
    }
    invisible(TRUE)
}
# }}}

# Reject periods that contain fewer unique weather years than required by the
# selected transformation (for example Sobie-Curry interannual variance or
# multi-year sequence outputs) before any store or network work starts.
# shift_spec__validate_transform_periods {{{
shift_spec__validate_transform_periods <- function(
    transform,
    periods,
    reference = NULL
) {
    if (!S7::S7_inherits(transform, WeatherTransformSpec)) {
        cli::cli_abort("`transform` must be a {.cls WeatherTransformSpec}.")
    }
    recipe <- transform__recipe(transform)
    specification <- morpher__recipe_spec(recipe)
    base_min_years <- if (!is.null(specification)) {
        as.integer(specification@min_period_years)
    } else {
        as.integer(transform@min_period_years)
    }
    min_years <- if (!is.null(specification)) {
        max(
            base_min_years,
            if (identical(specification@output_type, "multi_year")) 2L else 1L
        )
    } else {
        base_min_years
    }
    if (is.na(min_years) || min_years <= 1L) {
        return(invisible(TRUE))
    }
    p_dt <- data.table::as.data.table(periods)
    counts <- p_dt[,
        list(n = collapse::fnunique(as.integer(.SD[["year"]]))),
        by = "period",
        .SDcols = "year"
    ]
    incomplete <- as.character(counts[["period"]][counts[["n"]] < min_years])
    if (length(incomplete)) {
        min_label <- if (min_years == 2L) "two" else as.character(min_years)
        cli::cli_abort(c(
            "Weather transformation {.val {transform@method}} requires at least {min_label} weather years in every period.",
            "x" = "Period(s) with fewer than {min_years} year(s): {.val {incomplete}}.",
            "i" = "Supply a multi-year period window such as `periods = list(mid = 2041:2060)`."
        ))
    }
    if (
        !is.na(base_min_years) &&
            base_min_years >= 2L &&
            !is.null(reference) &&
            S7::S7_inherits(reference, ShiftReferenceSpec) &&
            !is.null(reference@periods)
    ) {
        ref_dt <- data.table::as.data.table(shift_spec__periods_from_input(
            reference@periods
        ))
        ref_counts <- ref_dt[,
            list(n = collapse::fnunique(as.integer(.SD[["year"]]))),
            by = "period",
            .SDcols = "year"
        ]
        ref_bad <- as.character(ref_counts[["period"]][
            ref_counts[["n"]] < base_min_years
        ])
        if (length(ref_bad)) {
            ref_label <- if (base_min_years == 2L) {
                "two"
            } else {
                as.character(base_min_years)
            }
            cli::cli_abort(c(
                "Weather transformation {.val {transform@method}} requires at least {ref_label} weather years in every historical reference period.",
                "x" = "Reference period(s) with fewer than {base_min_years} year(s): {.val {ref_bad}}.",
                "i" = "Supply a multi-year reference period such as `shift_reference(years = 1995:2014)`."
            ))
        }
    }
    invisible(TRUE)
}
# }}}

# shift_spec__plan {{{
shift_spec__plan <- function(
    request,
    site,
    periods,
    store,
    transform,
    reference = NULL,
    observed_reference = NULL,
    control = shift_control(),
    collect = list(),
    download = list(),
    extract = list(),
    morph = list(),
    epw = list()
) {
    if (!S7::S7_inherits(request, ShiftRequest)) {
        cli::cli_abort(
            "`request` must be a {.cls ShiftRequest}, usually from {.fn shift_request}."
        )
    }
    if (!S7::S7_inherits(site, ShiftSite)) {
        cli::cli_abort("`site` must be a {.cls ShiftSite}.")
    }
    transform__validate_execution_inputs(
        transform,
        reference,
        observed_reference
    )
    if (!S7::S7_inherits(control, ShiftControl)) {
        cli::cli_abort("`control` must be created by {.fn shift_control}.")
    }
    shift_spec__validate_transform_frequency(transform, request@meta$frequency)
    periods <- shift_spec__periods_from_input(periods)
    shift_spec__validate_transform_periods(
        transform,
        periods,
        reference = reference
    )
    store_path <- shift_path__store_path_value(store)
    if (shift_spec__is_epw_object(site@epw)) {
        # Object-backed inputs may originate from unsaved external state or a
        # temporary conversion. Persist their exact snapshot before the run is
        # registered so cross-session resume never depends on tempdir().
        site@epw <- epw_file_coerce(
            site@epw,
            dir = file.path(store_path, "sources", "epw-input")
        )
    }
    collect <- shift_spec__validate_stage_options(
        collect,
        "collect",
        c("fields", "all", "limit", "label")
    )
    download <- shift_spec__validate_stage_options(
        download,
        "download",
        c(
            "downloader",
            "background",
            "session_label",
            "replica",
            "service",
            "check",
            "check_concurrency",
            "check_cache_seconds",
            "strategy",
            "mode"
        )
    )
    extract <- shift_spec__validate_stage_options(
        extract,
        "extract",
        c("variables", "time", "filters", "fallback")
    )
    morph <- shift_spec__validate_stage_options(morph, "morph", "by")
    epw <- shift_spec__validate_stage_options(
        epw,
        "epw",
        c("dir", "separate", "export_dir")
    )
    if (is.list(epw) && !is.null(epw$export_dir)) {
        exp_str <- state__nonempty_chr1(epw$export_dir, default = NULL)
        if (!is.null(exp_str)) {
            epw$export_dir <- shift_path__canonical_workflow_path(exp_str)
        }
    }

    shift_stage__new(
        ShiftPlan,
        "plan",
        store_path = store_path,
        meta = list(
            request = request,
            site = site,
            periods = periods,
            transform = transform,
            recipe = transform__recipe(transform),
            reference = reference,
            observed_reference = observed_reference,
            control = control,
            collect = collect,
            download = download,
            extract = extract,
            morph = morph,
            epw = epw,
            expected_cases = shift_spec__expected_cases(request, periods)
        )
    )
}
# }}}

#' @rdname shift_api
#' @param climate A complete future-climate specification from [shift_cmip6()].
#' @param transform A reusable specification from [monthly_transform()],
#'   [daily_transform()], or [hourly_transform()]. In [shift_epw_future()] and
#'   `shift_extract(shift_cmip6(...), ...)`, may also be a list of
#'   `WeatherTransformSpec` objects or a character vector of unambiguous method
#'   keys from [weather_transforms()] (used by `shift_extract()` to resolve
#'   required CMIP6 variables and enforce strict frequency matching).
#' @param sites A [shift_site()] object, a [shift_sites()] collection, a
#'   `data.frame` of coordinates (for `shift_extract()` / [shift_data()]), a
#'   character vector of site IDs (for [shift_data()] filtering), or in
#'   [shift_epw_future()] a non-empty list of [shift_site()] objects, each with
#'   a baseline EPW. The constructor derives omitted coordinates, labels, and
#'   location metadata from the EPW header. Time zone and elevation remain those
#'   of the baseline. [shift_epw_future()] always returns a `ShiftBatch`,
#'   ordered by site ID, with separate output and store directories per
#'   location, method, and model. Candidate discovery and bounded native reads
#'   are shared; each child owns its persisted outputs. Use declarative
#'   historical/reanalysis references. For previously extracted site-specific
#'   references, use [shift_reference()] with `plan_id` and [shift_morph()].
#' @param control Workflow controls from [shift_control()]. Use
#'   `shift_control(dry_run = TRUE)` or `shift_control(background = TRUE)` to
#'   control execution mode.
#' @param aggregate Optional multi-year EPW aggregation specification created by
#'   [epw_aggregate()] (or a built-in method string such as `"tmy"`, `"tmy3"`,
#'   `"xmy"`, or `"select_year"`). When supplied and foreground execution
#'   completes, [shift_epw_aggregate()] synthesizes the generated annual EPW
#'   files into `file.path(dir, "aggregated")` and attaches the manifest to the
#'   returned `ShiftBatch` (inspectable via
#'   `shift_outputs(batch, aggregated = TRUE)`).
#' @export
# shift_epw_future {{{
shift_epw_future <- function(
    sites,
    climate,
    periods,
    transform = monthly_transform("epwshiftr"),
    dir,
    reference = NULL,
    calibration = NULL,
    store = NULL,
    control = shift_control(),
    ui = shift_ui(),
    aggregate = NULL
) {
    checkmate::assert_string(dir, min.chars = 1L)
    if (!S7::S7_inherits(climate, ShiftCmip6Spec)) {
        cli::cli_abort(
            "`climate` must be a complete {.cls ShiftCmip6Spec} created by {.fn shift_cmip6}."
        )
    }
    if (!S7::S7_inherits(control, ShiftControl)) {
        cli::cli_abort("`control` must be created by {.fn shift_control}.")
    }
    if (!S7::S7_inherits(ui, ShiftUiOptions)) {
        cli::cli_abort("`ui` must be created by {.fn shift_ui}.")
    }
    if (!is.null(aggregate)) {
        if (is.character(aggregate) && length(aggregate) == 1L) {
            aggregate <- epw_aggregate(aggregate)
        }
        if (!S7::S7_inherits(aggregate, EpwAggregateSpec)) {
            cli::cli_abort(
                "`aggregate` must be NULL, a built-in method name, or created by {.fn epw_aggregate}."
            )
        }
    }
    dry_run <- control@dry_run
    background <- control@background
    if (isTRUE(dry_run) && isTRUE(background)) {
        cli::cli_abort(
            "`dry_run = TRUE` cannot be combined with `background = TRUE`."
        )
    }
    if (isTRUE(background) && !is.null(aggregate)) {
        cli::cli_abort(c(
            "`aggregate` cannot be executed inside detached `background = TRUE` mode.",
            "i" = "Run in the foreground, or call {.fn shift_epw_aggregate} on the finished batch after {.fn shift_get}."
        ))
    }
    transforms <- shift_batch__transforms(transform = transform)
    if (isTRUE(background)) {
        has_custom_agg <- any(vapply(
            transforms,
            function(tr) {
                raw_agg <- tr@options[["climate_aggregate"]]
                !is.null(raw_agg) &&
                    identical(climate_agg__normalize(raw_agg)@method, "custom")
            },
            logical(1L)
        ))
        if (isTRUE(has_custom_agg)) {
            cli::cli_abort(c(
                '`climate_aggregate("custom")` cannot be executed inside detached `background = TRUE` mode.',
                "i" = "Custom aggregation closures are process-local. Run in the foreground or use a built-in `climate_aggregate()` method."
            ))
        }
    }
    locations <- shift_batch__sites(sites)
    shift_batch__future_epw(
        sites = locations,
        climate = climate,
        periods = periods,
        transforms = transforms,
        dir = dir,
        reference = reference,
        calibration = calibration,
        control = control,
        ui = ui,
        store = store,
        dry_run = dry_run,
        background = background,
        aggregate = aggregate
    )
}
# }}}

# Match extraction rows to one resolved CMIP identity without relying on
# data.table's NA comparison behaviour. The same helper is used for manifest
# coverage and Parquet data so a derived artifact cannot cross scenarios,
# members, grids, or sites.
# shift_climate__humidity_identity_match {{{
shift_climate__humidity_identity_match <- function(rows, identity, columns) {
    keep <- rep(TRUE, nrow(rows))
    for (column in intersect(columns, names(rows))) {
        keep <- keep &
            shift_resolve__catalog_match(
                rows[[column]],
                identity[[column]][[1L]]
            )
    }
    keep
}
# }}}

# Persist canonical hurs extraction plans and Parquet artifacts when a resolved
# identity has no direct hurs but has complete huss, tas, and ps inputs. This
# occurs before task-level coverage, so strict coverage and EpwMorpher consume
# the same durable canonical evidence on initial and resumed runs.
# shift_climate__derive_hurs_climate {{{
shift_climate__derive_hurs_climate <- function(
    climate,
    recipe,
    overwrite = FALSE,
    resume = TRUE,
    reporter = NULL
) {
    if (!S7::S7_inherits(climate, ShiftClimate)) {
        cli::cli_abort("`climate` must be a {.cls ShiftClimate} stage.")
    }
    checkmate::assert_flag(overwrite)
    checkmate::assert_flag(resume)
    if (
        inherits(recipe, "epw_morph_recipe") &&
            !isTRUE(weather_method__capability(recipe, "pre_morph_hurs"))
    ) {
        # Workflows that disable pre-morph HURS derivation reconstruct raw
        # thermodynamic inputs onto their own target lattice before deriving HURS.
        return(climate)
    }
    requirements <- morpher__variable_requirements(recipe)
    humidity_alternatives <- requirements[["hurs"]]
    if (
        is.null(humidity_alternatives) ||
            !any(vapply(
                humidity_alternatives,
                function(value) {
                    identical(as.character(value), c("huss", "tas", "ps"))
                },
                logical(1L)
            ))
    ) {
        return(climate)
    }

    store <- shift_inspect__store(climate)
    on.exit(try(store$close(), silent = TRUE), add = TRUE)
    store__check_open(store)
    coverage <- store$coverage(plan_id = climate@ids$plan_id)
    coverage <- coverage[coverage[["complete"]] %in% TRUE]
    if (!nrow(coverage)) {
        return(climate)
    }
    identity_columns <- intersect(
        c(
            "source_id",
            "experiment_id",
            "variant_label",
            "grid_label",
            "frequency",
            "table_id",
            "site_id"
        ),
        names(coverage)
    )
    identities <- unique(coverage[, identity_columns, with = FALSE])
    n_ident <- nrow(identities)
    inputs <- c("huss", "tas", "ps")

    candidates <- vector("list", n_ident)
    cand_plan_ids <- character(n_ident)
    n_cand <- 0L
    for (i in seq_len(n_ident)) {
        identity <- identities[i]
        rows <- coverage[
            shift_climate__humidity_identity_match(
                coverage,
                identity,
                identity_columns
            )
        ]
        # Direct hurs is always preferred, even when the alternative source
        # variables were returned by the broad capability query.
        if (any(rows$variable_id == "hurs" & rows$complete %in% TRUE)) {
            next
        }
        source_rows <- lapply(inputs, function(variable) {
            rows[
                rows[["variable_id"]] == variable &
                    rows[["complete"]] %in% TRUE
            ]
        })
        # A zero-row data.table still has a non-zero length because `length()`
        # counts columns. Check rows so optional table partitions without the
        # three humidity inputs are skipped instead of being derived.
        if (!all(vapply(source_rows, nrow, integer(1L)) > 0L)) {
            next
        }
        source_plan_ids <- sort(unique(unlist(
            lapply(source_rows, function(value) value$plan_id),
            use.names = FALSE
        )))
        derived_plan_id <- state__hash(
            "derived-hurs-v1",
            paste(source_plan_ids, collapse = "\r")
        )
        n_cand <- n_cand + 1L
        cand_plan_ids[[n_cand]] <- derived_plan_id
        candidates[[n_cand]] <- list(
            index = n_cand,
            identity = identity,
            source_plan_ids = source_plan_ids,
            derived_plan_id = derived_plan_id,
            huss_row = source_rows[[1L]][1L]
        )
    }
    if (!n_cand) {
        return(climate)
    }
    cand_plan_ids <- cand_plan_ids[seq_len(n_cand)]
    candidates <- candidates[seq_len(n_cand)]

    reusable_ids <- character()
    if (!isTRUE(overwrite) && isTRUE(resume)) {
        existing_cov <- tryCatch(
            store$coverage(
                plan_id = collapse::funique(cand_plan_ids, sort = FALSE)
            ),
            error = function(e) data.table::data.table()
        )
        if (nrow(existing_cov)) {
            g_ex <- collapse::GRP(existing_cov$plan_id, sort = FALSE)
            ex_splits <- collapse::gsplit(
                seq_len(nrow(existing_cov)),
                g_ex,
                use.g.names = FALSE
            )
            ex_complete <- vapply(
                ex_splits,
                function(idx) all(existing_cov$complete[idx] %in% TRUE),
                logical(1L)
            )
            reusable_ids <- g_ex$groups[[1L]][ex_complete]
        }
    }

    derived_ids <- character(n_cand)
    provenance <- vector("list", n_cand)
    pending <- vector("list", n_cand)
    n_pending <- 0L
    for (k in seq_len(n_cand)) {
        cand <- candidates[[k]]
        if (cand$derived_plan_id %in% reusable_ids) {
            derived_ids[[k]] <- cand$derived_plan_id
            provenance[[k]] <- list(
                plan_id = cand$derived_plan_id,
                derived_from = inputs,
                source_plan_ids = cand$source_plan_ids,
                reused = TRUE
            )
            if (!is.null(reporter)) {
                reporter$notice(
                    "Reused derived hurs from huss + tas + ps",
                    outcome = "skipped",
                    details = list(
                        unit_type = "derived_variable",
                        variable = "hurs"
                    )
                )
            }
        } else {
            n_pending <- n_pending + 1L
            pending[[n_pending]] <- cand
        }
    }

    if (n_pending > 0L) {
        pending <- pending[seq_len(n_pending)]
        pending_file_keys <- vapply(
            pending,
            function(item) item$huss_row$file_key[[1L]],
            character(1L)
        )
        file_catalog <- store_catalog__read_in(
            store,
            "file_catalog",
            "file_key",
            collapse::funique(pending_file_keys, sort = FALSE)
        )
        file_pos <- collapse::fmatch(pending_file_keys, file_catalog$file_key)
        if (anyNA(file_pos)) {
            cli::cli_abort(
                "Cannot persist derived hurs because its source file catalog row is missing."
            )
        }

        # Derivation must read every source partition. `shift_data()` is a
        # preview API by default and would otherwise stop after 100 rows,
        # often before tas and ps partitions are reached.
        raw <- shift_data(climate, n = Inf, variables = inputs)

        pending_plans <- vector("list", n_pending)
        pending_results <- vector("list", n_pending)
        pending_rows <- integer(n_pending)
        for (k in seq_len(n_pending)) {
            cand <- pending[[k]]
            data_rows <- raw[
                shift_climate__humidity_identity_match(
                    raw,
                    cand$identity,
                    identity_columns
                )
            ]
            data_rows <- data_rows[
                data_rows[["plan_id"]] %in% cand$source_plan_ids
            ]
            derived <- morpher__derive_hurs_rows(data_rows)
            if (!nrow(derived)) {
                cli::cli_abort(
                    "Derived hurs produced no rows for the resolved CMIP identity.",
                    class = "epwshiftr_hurs_derivation_error"
                )
            }

            huss_row <- cand$huss_row
            now <- state__now_utc()
            plan_dt <- data.table::data.table(
                plan_id = cand$derived_plan_id,
                query_id = huss_row$query_id[[1L]],
                file_key = huss_row$file_key[[1L]],
                site_id = huss_row$site_id[[1L]],
                variable_id = "hurs",
                lon = huss_row$lon[[1L]],
                lat = huss_row$lat[[1L]],
                method = huss_row$method[[1L]],
                time_start = min(derived$time, na.rm = TRUE),
                time_stop = max(derived$time, na.rm = TRUE),
                status = "done",
                available_time_count = data.table::uniqueN(derived$time),
                attempt_count = 1L,
                last_error = NA_character_,
                created_at = now,
                updated_at = now
            )
            data.table::set(
                derived,
                j = "plan_id",
                value = cand$derived_plan_id
            )
            data.table::set(
                derived,
                j = "file_key",
                value = plan_dt$file_key[[1L]]
            )
            data.table::set(
                derived,
                j = "query_id",
                value = plan_dt$query_id[[1L]]
            )
            data.table::set(derived, j = "method", value = plan_dt$method[[1L]])

            file_row <- collapse::ss(
                file_catalog,
                file_pos[[k]],
                check = FALSE
            )
            results <- store__write_extract_partitions(
                store,
                derived,
                plan_dt,
                file_row,
                overwrite = overwrite
            )
            pending_plans[[k]] <- plan_dt
            pending_results[[k]] <- results
            pending_rows[[k]] <- nrow(derived)
        }

        all_plans <- data.table::rbindlist(
            pending_plans,
            use.names = TRUE,
            fill = TRUE
        )
        all_results <- data.table::rbindlist(
            pending_results,
            use.names = TRUE,
            fill = TRUE
        )
        plan_ids_new <- collapse::funique(all_plans$plan_id, sort = FALSE)
        # Commit all derived extraction plans and results together in one
        # atomic transaction after their Parquet partitions and artifacts exist.
        store_catalog__replace_rows_tx(
            store,
            list(
                list(
                    table = "extraction_plan",
                    column = "plan_id",
                    keys = plan_ids_new,
                    rows = all_plans
                ),
                list(
                    table = "extraction_result",
                    column = "plan_id",
                    keys = plan_ids_new,
                    rows = all_results
                )
            ),
            store = store
        )

        for (k in seq_len(n_pending)) {
            cand <- pending[[k]]
            idx <- cand$index
            derived_ids[[idx]] <- cand$derived_plan_id
            provenance[[idx]] <- list(
                plan_id = cand$derived_plan_id,
                derived_from = inputs,
                source_plan_ids = cand$source_plan_ids,
                equation = "e=q*p/(epsilon+(1-epsilon)*q); hurs=100*e/pws(tas)",
                reused = FALSE
            )
            if (!is.null(reporter)) {
                reporter$notice(
                    "Derived hurs from huss + tas + ps",
                    outcome = "completed",
                    details = list(
                        unit_type = "derived_variable",
                        variable = "hurs",
                        rows = pending_rows[[k]]
                    )
                )
            }
        }
    }

    if (!length(derived_ids)) {
        return(climate)
    }
    climate@ids$plan_id <- unique(c(climate@ids$plan_id, derived_ids))
    climate@meta$coverage <- store$coverage(plan_id = climate@ids$plan_id)
    climate@meta$variables <- unique(c(climate@meta$variables, "hurs"))
    climate@meta$derived_variables <- provenance
    climate
}
# }}}

#' @rdname shift_api
#' @param years Reference years used by [shift_reference()] when `plan_id` is
#'   `NULL`, or target years for independent CMIP6 acquisition in
#'   `shift_extract(shift_cmip6(...), ...)` (an integer vector applied to
#'   `scenarios`, or a named list separating `"historical"` and `"future"` or
#'   per-scenario year vectors).
#' @param period Reference period name used when constructing periods from
#'   `years`.
#' @param plan_id Store extraction plan IDs for manually selected reference
#'   climate data in [shift_reference()].
#' @param role Semantic role of the reference climate. Use `"observed_reference"`
#'   only for an observational plan-backed reference.
#' @export
# shift_reference {{{
shift_reference <- function(
    years = 1995:2014,
    period = "reference",
    plan_id = NULL,
    periods = NULL,
    role = c("model_historical", "observed_reference"),
    ...
) {
    if (!is.null(plan_id)) {
        if (!missing(years)) {
            cli::cli_abort(
                "Supply `periods`, not `years`, when `plan_id` is provided to {.fn shift_reference}."
            )
        }
        if (!missing(period)) {
            cli::cli_abort(
                "Supply `periods`, not `period`, when `plan_id` is provided to {.fn shift_reference}."
            )
        }
        if (length(list(...))) {
            cli::cli_abort(
                "Additional historical options in `...` cannot be combined with `plan_id` in {.fn shift_reference}."
            )
        }
        if (is.null(periods)) {
            cli::cli_abort(
                "`periods` is required when `plan_id` is provided to {.fn shift_reference}."
            )
        }
        checkmate::assert_character(
            plan_id,
            any.missing = FALSE,
            min.len = 1L,
            unique = TRUE
        )
        periods <- shift_reference__periods(periods)
        role <- match.arg(role)

        return(ShiftReferenceSpec(
            mode = "plan",
            role = role,
            plan_id = plan_id,
            periods = periods,
            experiment = NULL,
            activity = NULL,
            match = character(),
            filters = list(),
            options = list(),
            collect = list(),
            extract = list()
        ))
    }

    role <- match.arg(role)
    if (!identical(role, "model_historical")) {
        cli::cli_abort(
            "Automatic historical resolution can only provide `role = \"model_historical\"`."
        )
    }
    resolved_periods <- if (!is.null(periods)) {
        if (!missing(years)) {
            cli::cli_abort(
                "Supply either `years` or `periods`, not both, in {.fn shift_reference}."
            )
        }
        if (!missing(period)) {
            cli::cli_abort(
                "Supply `period` only with `years`, not with `periods`, in {.fn shift_reference}."
            )
        }
        shift_reference__periods(periods)
    } else {
        shift_spec__periods_from_years(years, period = period, arg = "years")
    }
    shift_reference__historical(resolved_periods, ...)
}
# }}}

# shift_reference__historical {{{
shift_reference__historical <- function(
    periods,
    experiment = "historical",
    activity = "CMIP",
    match = c(
        "source_id",
        "variant_label",
        "frequency",
        "table_id",
        "grid_label"
    ),
    filters = list(),
    options = list(),
    collect = list(),
    extract = list(fallback = "auto")
) {
    periods <- shift_reference__periods(periods)
    checkmate::assert_string(experiment, min.chars = 1L)
    checkmate::assert_string(activity, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_character(
        match,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE
    )
    checkmate::assert_list(filters, names = "unique")
    checkmate::assert_list(options, names = "unique")
    checkmate::assert_list(collect, names = "unique")
    checkmate::assert_subset(
        names(collect),
        c("fields", "all", "limit", "label", "time")
    )
    checkmate::assert_list(extract, names = "unique")
    checkmate::assert_subset(
        names(extract),
        c(
            "variables",
            "time",
            "filters",
            "method",
            "extraction_method",
            "fallback"
        )
    )

    ShiftReferenceSpec(
        mode = "historical",
        role = "model_historical",
        plan_id = NULL,
        periods = periods,
        experiment = experiment,
        activity = activity,
        match = match,
        filters = filters,
        options = options,
        collect = collect,
        extract = extract
    )
}
# }}}

# shift_reference__periods {{{
shift_reference__periods <- function(periods) {
    shift_spec__periods_from_input(periods, arg = "periods")
}
# }}}

# shift_reference__resolve {{{
shift_reference__resolve <- function(
    x,
    recipe,
    site,
    reference = NULL,
    overwrite = FALSE,
    resume = TRUE,
    reporter = NULL
) {
    if (is.null(reference)) {
        return(list(
            reference = NULL,
            spec = NULL,
            plan_id = NULL,
            periods = NULL
        ))
    }

    if (S7::S7_inherits(reference, ShiftClimate)) {
        reference_ids <- shift_inspect__ids(reference)
        return(list(
            reference = reference,
            spec = NULL,
            plan_id = reference_ids$plan_id,
            periods = shift_reference__periods(reference@meta$periods)
        ))
    }

    if (!S7::S7_inherits(reference, ShiftReferenceSpec)) {
        cli::cli_abort(
            "`reference` must be a {.cls ShiftClimate} stage or a {.cls ShiftReferenceSpec}."
        )
    }

    if (identical(reference@mode, "plan")) {
        return(list(
            reference = reference,
            spec = reference,
            plan_id = reference@plan_id,
            periods = shift_reference__periods(reference@periods)
        ))
    }

    if (identical(reference@mode, "historical")) {
        climate <- shift_reference__resolve_historical(
            x = x,
            recipe = recipe,
            site = site,
            spec = reference,
            overwrite = overwrite,
            resume = resume,
            reporter = reporter
        )
        climate_ids <- shift_inspect__ids(climate)
        return(list(
            reference = climate,
            spec = reference,
            plan_id = climate_ids$plan_id,
            periods = shift_reference__periods(climate@meta$periods)
        ))
    }

    cli::cli_abort("Unsupported reference mode: {.val {reference@mode}}.")
}
# }}}

# Resolve observed daily weather only from an already extracted climate stage
# or explicit plan IDs. Automatic CMIP historical discovery cannot satisfy the
# observational role and is rejected before any store work begins.
# shift_reference__observed_reference_resolve {{{
shift_reference__observed_reference_resolve <- function(
    x,
    recipe,
    site,
    observed_reference = NULL,
    overwrite = FALSE,
    resume = TRUE,
    reporter = NULL
) {
    if (S7::S7_inherits(observed_reference, ShiftReanalysisSpec)) {
        reanalysis_store <- if (S7::S7_inherits(x, ShiftStage)) {
            x@meta$reanalysis_store
        } else {
            NULL
        }
        climate <- reanalysis__materialize(
            x = x,
            recipe = recipe,
            site = site,
            spec = observed_reference,
            overwrite = overwrite,
            resume = resume,
            reporter = reporter,
            reanalysis_store = reanalysis_store
        )
        climate_ids <- shift_inspect__ids(climate)
        return(list(
            reference = climate,
            spec = observed_reference,
            plan_id = climate_ids$plan_id,
            periods = shift_reference__periods(climate@meta$periods)
        ))
    }
    if (
        S7::S7_inherits(observed_reference, ShiftReferenceSpec) &&
            !identical(observed_reference@mode, "plan")
    ) {
        cli::cli_abort(
            paste(
                "{.arg calibration} must use an existing extraction",
                "plan; historical CMIP output is not an observation."
            )
        )
    }
    shift_reference__resolve(
        x = x,
        recipe = recipe,
        site = site,
        reference = observed_reference,
        overwrite = overwrite,
        resume = resume,
        reporter = reporter
    )
}
# }}}

# shift_reference__resolve_historical {{{
shift_reference__resolve_historical <- function(
    x,
    recipe,
    site,
    spec,
    overwrite = FALSE,
    resume = TRUE,
    reporter = NULL
) {
    root <- shift_stage__root(x)
    if (!is.null(root) && !S7::S7_inherits(root, ShiftRequest)) {
        root <- NULL
    }
    provider <- if (is.null(root)) "esgf" else root@meta$provider
    if (!identical(provider, "esgf")) {
        cli::cli_abort(
            "Automatic historical reference resolution currently supports only ESGF-backed shift requests."
        )
    }

    store <- shift_inspect__store(x)
    ids <- shift_inspect__ids(x)
    catalog <- if (!is.null(ids$query_id)) {
        shift_inspect__file_catalog(store, ids$query_id)
    } else {
        data.table::data.table()
    }

    periods <- shift_reference__periods(spec@periods)
    variables <- shift_stage__coalesce(
        spec@extract$variables,
        morpher__input_variables(recipe)
    )
    variables <- as.character(variables)
    variables <- variables[!is.na(variables) & nzchar(variables)]
    if (!length(variables)) {
        cli::cli_abort(
            "Automatic historical reference resolution could not determine required climate variables."
        )
    }

    filters <- shift_reference__historical_filters(
        catalog = catalog,
        request = root,
        spec = spec,
        variables = variables
    )
    options <- utils::modifyList(
        if (is.null(root)) list() else root@meta$options,
        spec@options
    )
    project <- shift_stage__coalesce(
        if (is.null(root)) NULL else root@meta$project,
        "CMIP6"
    )
    # Historical Dataset records often span the full CMIP run; only constrain
    # ESGF collection by time when the caller explicitly requests it.
    collect_time <- if ("time" %in% names(spec@collect)) {
        spec@collect$time
    } else {
        NULL
    }
    request <- shift_request(
        provider = provider,
        project = project,
        time = collect_time,
        filters = filters,
        options = options
    )

    collect_overrides <- spec@collect
    collect_overrides$time <- NULL
    collect_args <- utils::modifyList(
        list(
            store = store,
            fields = "*",
            all = TRUE,
            limit = FALSE,
            label = "historical-reference"
        ),
        collect_overrides
    )
    files <- shift_run__do_call_with_reporter(
        reporter,
        shift_collect,
        c(list(request), collect_args)
    )
    if (is.null(files@meta$file_count) || files@meta$file_count < 1L) {
        cli::cli_abort(
            "Automatic historical reference query returned no File records."
        )
    }

    extract_filters <- filters[intersect(
        names(filters),
        c(
            "experiment_id",
            "activity_id",
            "source_id",
            "variant_label",
            "frequency",
            "table_id",
            "grid_label"
        )
    )]
    extract_defaults <- list(
        sites = site,
        periods = periods,
        variables = variables,
        time = shift_spec__method_time_window(periods, recipe),
        filters = extract_filters,
        extraction_method = "nearest",
        fallback = "auto",
        overwrite = overwrite,
        resume = resume
    )
    extract_overrides <- spec@extract
    if ("method" %in% names(extract_overrides)) {
        if (!"extraction_method" %in% names(extract_overrides)) {
            extract_overrides$extraction_method <- extract_overrides$method
        }
        extract_overrides$method <- NULL
    }
    if (!is.null(extract_overrides$filters)) {
        extract_overrides$filters <- utils::modifyList(
            extract_filters,
            extract_overrides$filters
        )
    }
    extract_args <- utils::modifyList(extract_defaults, extract_overrides)
    extract_args$sites <- site
    extract_args$periods <- periods
    extract_args$overwrite <- overwrite
    extract_args$resume <- resume
    climate <- shift_run__do_call_with_reporter(
        reporter,
        shift_extract,
        c(list(files), extract_args)
    )
    shift_climate__derive_hurs_climate(
        climate,
        recipe,
        overwrite = overwrite,
        resume = resume,
        reporter = reporter
    )
}
# }}}

# shift_reference__historical_filters {{{
shift_reference__historical_filters <- function(
    catalog,
    request,
    spec,
    variables
) {
    filters <- list(
        experiment_id = spec@experiment,
        variable_id = variables
    )
    if (!is.null(spec@activity)) {
        filters$activity_id <- spec@activity
    }

    missing <- character()
    for (field in spec@match) {
        if (!is.null(spec@filters[[field]])) {
            next
        }
        values <- shift_reference__infer_field(field, catalog, request)
        if (!length(values)) {
            missing <- c(missing, field)
        } else {
            filters[[field]] <- values
        }
    }
    if (length(missing)) {
        cli::cli_abort(c(
            "Automatic historical reference resolution could not infer required match field(s).",
            "x" = "{.field {missing}}",
            "i" = "Supply explicit values through `shift_reference(filters = ...)` or reduce `match`."
        ))
    }

    utils::modifyList(filters, spec@filters)
}
# }}}

# shift_reference__infer_field {{{
shift_reference__infer_field <- function(field, catalog, request) {
    values <- character()
    if (field %in% names(catalog) && nrow(catalog)) {
        values <- unique(as.character(unlist(
            catalog[[field]],
            use.names = FALSE
        )))
    }
    values <- values[!is.na(values) & nzchar(values)]
    if (length(values)) {
        return(values)
    }

    if (!is.null(request)) {
        alias <- switch(
            field,
            source_id = request@meta$source,
            experiment_id = request@meta$experiment,
            variant_label = request@meta$variant,
            frequency = request@meta$frequency,
            variable_id = request@meta$variables,
            NULL
        )
        values <- unique(as.character(unlist(alias, use.names = FALSE)))
        values <- values[!is.na(values) & nzchar(values)]
        if (length(values)) {
            return(values)
        }

        filter_value <- request@meta$filters[[field]]
        values <- unique(as.character(unlist(filter_value, use.names = FALSE)))
        return(values[!is.na(values) & nzchar(values)])
    }

    character()
}
# }}}

# vim: fdm=marker :
