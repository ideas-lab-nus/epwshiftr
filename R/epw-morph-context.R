#' @include epw-file.R weather-input.R epw-physics.R
NULL

# EPW morphing execution context
# morpher__humidity_input_si {{{
morpher__humidity_input_si <- function(value, units, variable_id) {
    spec <- switch(
        variable_id,
        huss = list(allowed = c("1", "kg/kg"), target = "1"),
        tas = list(allowed = c("K", "degC"), target = "K"),
        ps = list(allowed = c("Pa", "hPa"), target = "Pa"),
        cli::cli_abort(
            "Cannot derive hurs from unsupported variable {.val {variable_id}}.",
            class = "epwshiftr_hurs_derivation_error"
        )
    )
    if (length(units) == 1L) {
        alias <- physical_units__alias(units)
        if (is.na(alias) || !alias %in% spec$allowed) {
            unknown <- as.character(units)
            cli::cli_abort(
                "Cannot derive hurs from {.val {variable_id}} with unsupported unit(s): {.val {unknown}}.",
                class = "epwshiftr_hurs_derivation_error"
            )
        }
        out <- as.numeric(value)
        if (!length(out)) {
            return(out)
        }
        res <- physical_units__convert_checked(
            out,
            alias[[1L]],
            spec$target,
            variable = variable_id
        )
        if (!isTRUE(res$ok)) {
            cli::cli_abort(
                "{res$message}",
                class = "epwshiftr_hurs_derivation_error"
            )
        }
        return(res$value)
    }

    raw_chr <- as.character(units)
    u_raw <- collapse::funique(raw_chr)
    u_alias <- physical_units__alias(u_raw)
    bad_u <- is.na(u_alias) | !u_alias %in% spec$allowed
    if (any(bad_u)) {
        unknown <- u_raw[bad_u]
        cli::cli_abort(
            "Cannot derive hurs from {.val {variable_id}} with unsupported unit(s): {.val {unknown}}.",
            class = "epwshiftr_hurs_derivation_error"
        )
    }
    out <- as.numeric(value)
    if (!length(out)) {
        return(out)
    }
    if (length(raw_chr) != length(out)) {
        cli::cli_abort(
            "Cannot derive hurs from {.val {variable_id}} because unit length does not match value length.",
            class = "epwshiftr_hurs_derivation_error"
        )
    }
    if (length(u_raw) == 1L) {
        res <- physical_units__convert_checked(
            out,
            u_alias[[1L]],
            spec$target,
            variable = variable_id
        )
        if (!isTRUE(res$ok)) {
            cli::cli_abort(
                "{res$message}",
                class = "epwshiftr_hurs_derivation_error"
            )
        }
        return(res$value)
    }
    row_alias <- u_alias[collapse::fmatch(raw_chr, u_raw)]
    g <- collapse::GRP(
        row_alias,
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    grp_idx <- collapse::gsplit(seq_len(length(out)), g, use.g.names = FALSE)
    g_units <- g$groups[[1L]]
    for (k in seq_along(grp_idx)) {
        index <- grp_idx[[k]]
        res <- physical_units__convert_checked(
            out[index],
            g_units[[k]],
            spec$target,
            variable = variable_id
        )
        if (!isTRUE(res$ok)) {
            cli::cli_abort(
                "{res$message}",
                class = "epwshiftr_hurs_derivation_error"
            )
        }
        out[index] <- res$value
    }
    out
}
# }}}

# Build canonical hurs extraction rows from aligned huss, tas, and ps rows.
# Direct hurs rows are handled by the caller and never pass through this helper.
# morpher__derive_hurs_rows {{{
morpher__derive_hurs_rows <- function(climate) {
    climate <- data.table::as.data.table(data.table::copy(climate))
    required_columns <- c("variable_id", "time", "value", "units")
    missing_columns <- setdiff(required_columns, names(climate))
    if (length(missing_columns)) {
        cli::cli_abort(
            "Cannot derive hurs because extraction data lacks column(s): {.val {missing_columns}}.",
            class = "epwshiftr_hurs_derivation_error"
        )
    }
    required_inputs <- c("huss", "tas", "ps")
    present_vars <- collapse::funique(as.character(climate$variable_id))
    absent <- setdiff(required_inputs, present_vars)
    if (length(absent)) {
        cli::cli_abort(
            c(
                "Cannot derive hurs because input variable(s) are missing: {.val {absent}}.",
                "i" = "Available aligned input variable(s): {.val {present_vars}}."
            ),
            class = "epwshiftr_hurs_derivation_error"
        )
    }

    key <- intersect(
        c(
            "source_id",
            "experiment_id",
            "variant_label",
            "frequency",
            "table_id",
            "grid_label",
            "site_id",
            "time"
        ),
        names(climate)
    )
    if (!"time" %in% key) {
        cli::cli_abort("Cannot derive hurs without aligned extraction times.")
    }

    # Collapse identical rows from overlapping source files, but fail when two
    # files disagree at the same identity and timestamp.
    prepare <- function(variable_id) {
        idx <- collapse::whichv(climate[["variable_id"]], variable_id)
        rows <- collapse::ss(climate, idx, check = FALSE)
        value_si <- morpher__humidity_input_si(
            rows[["value"]],
            rows[["units"]],
            variable_id
        )
        key_df <- collapse::get_vars(rows, key)
        if (collapse::any_duplicated(key_df)) {
            g_key <- collapse::GRP(
                key_df,
                sort = FALSE,
                return.groups = FALSE,
                return.order = FALSE
            )
            counts <- collapse::fndistinct(
                value_si,
                g_key,
                use.g.names = FALSE,
                na.rm = FALSE
            )
            if (any(counts > 1L)) {
                cli::cli_abort(
                    "Cannot derive hurs because {.val {variable_id}} has conflicting values at aligned timestamps.",
                    class = "epwshiftr_hurs_derivation_error"
                )
            }
            keep <- collapse::whichv(
                collapse::fduplicated(key_df),
                FALSE
            )
            rows <- collapse::ss(rows, keep, check = FALSE)
            value_si <- value_si[keep]
        }
        list(rows = rows, value_si = value_si)
    }
    huss_res <- prepare("huss")
    huss <- huss_res$rows |> data.table::copy() |> data.table::setDT()
    data.table::set(huss, j = "value_si", value = huss_res$value_si)

    tas_res <- prepare("tas")
    tas <- collapse::get_vars(tas_res$rows, key) |>
        data.table::copy() |>
        data.table::setDT()
    data.table::set(tas, j = "tas_si", value = tas_res$value_si)

    ps_res <- prepare("ps")
    ps <- collapse::get_vars(ps_res$rows, key) |>
        data.table::copy() |>
        data.table::setDT()
    data.table::set(ps, j = "ps_si", value = ps_res$value_si)

    out <- huss |>
        collapse::join(
            tas,
            on = key,
            how = "inner",
            verbose = 0L,
            overid = 2L
        ) |>
        collapse::join(
            ps,
            on = key,
            how = "inner",
            verbose = 0L,
            overid = 2L
        ) |>
        data.table::copy() |>
        data.table::setDT()
    if (nrow(out) != nrow(huss)) {
        cli::cli_abort(
            "Cannot derive hurs because huss, tas, and ps timestamps are not fully aligned.",
            class = "epwshiftr_hurs_derivation_error"
        )
    }

    source_plan_ids <- if ("plan_id" %in% names(climate)) {
        ids <- collapse::funique(
            as.character(climate$plan_id),
            sort = TRUE
        ) |>
            collapse::na_rm()
        ids[nzchar(ids)]
    } else {
        character()
    }
    data.table::set(out, j = "variable_id", value = "hurs")
    data.table::set(out, j = "variable", value = "hurs")
    data.table::set(
        out,
        j = "value",
        value = epwphys__hurs_from_huss_si(
            out[["value_si"]],
            out[["tas_si"]],
            out[["ps_si"]]
        )
    )
    data.table::set(out, j = "units", value = "%")
    data.table::set(out, j = "derived_from", value = "huss,tas,ps")
    data.table::set(
        out,
        j = "derivation",
        value = "q-to-vapour-pressure + ASHRAE saturation pressure"
    )
    data.table::set(
        out,
        j = "source_plan_ids",
        value = paste(source_plan_ids, collapse = ",")
    )
    data.table::set(out, j = c("value_si", "tas_si", "ps_si"), value = NULL)
    out[]
}
# }}}

# morpher__diagnostic_columns {{{
morpher__diagnostic_columns <- function() {
    STATE_MORPHER_DIAGNOSTIC_COLUMNS
}
# }}}

# morpher__empty_diagnostics {{{
morpher__empty_diagnostics <- function() {
    state__diagnostics_empty(STATE_MORPHER_DIAGNOSTIC_SCHEMA)
}
# }}}

# morpher__diagnostic {{{
morpher__diagnostic <- function(
    stage,
    severity,
    code,
    message,
    plan_id = NA_character_,
    summary_id = NA_character_,
    baseline_id = NA_character_,
    morph_id = NA_character_,
    case_id = NA_character_,
    variable_id = NA_character_,
    epw_field = NA_character_,
    period = NA_character_,
    month = NA_integer_,
    action = NA_character_
) {
    state__diagnostic(
        stage = stage,
        severity = severity,
        code = code,
        message = message,
        plan_id = plan_id,
        summary_id = summary_id,
        baseline_id = baseline_id,
        morph_id = morph_id,
        case_id = case_id,
        variable_id = variable_id,
        epw_field = epw_field,
        period = period,
        month = month,
        action = action,
        schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA
    )
}
# }}}

# morpher__bind_diagnostics {{{
morpher__bind_diagnostics <- function(...) {
    state__bind_diagnostics(..., schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA)
}
# }}}

# Attach the durable morph and case identities to diagnostics emitted inside a
# backend, while retaining any more specific variable, field, period, or month
# values already supplied by that backend.
# morpher__decorate_case_diagnostics {{{
morpher__decorate_case_diagnostics <- function(
    diagnostics,
    morph_id,
    case_id,
    case
) {
    diagnostics <- morpher__bind_diagnostics(diagnostics)
    if (!nrow(diagnostics)) {
        return(diagnostics)
    }
    case <- data.table::as.data.table(case)
    fill <- function(column, value) {
        missing <- is.na(diagnostics[[column]]) |
            !nzchar(as.character(diagnostics[[column]]))
        diagnostics[[column]][missing] <<- state__chr1(value)
    }
    fill("morph_id", morph_id)
    fill("case_id", case_id)
    if ("period" %in% names(case)) {
        fill("period", case$period[[1L]])
    }
    diagnostics[]
}
# }}}

# Represent one isolated case failure in the same diagnostic schema used by
# method warnings so status tables and final run receipts retain its identity.
# morpher__case_error_diagnostic {{{
morpher__case_error_diagnostic <- function(error, morph_id, case_id, case) {
    case <- data.table::as.data.table(case)
    pick <- function(name) {
        if (name %in% names(case)) {
            state__chr1(case[[name]][[1L]])
        } else {
            NA_character_
        }
    }
    morpher__diagnostic(
        stage = "runtime",
        severity = "error",
        code = "morph_case_failed",
        message = sprintf(
            paste(
                "Morphing failed for model %s, scenario %s, member %s,",
                "period %s: %s"
            ),
            pick("source_id"),
            pick("experiment_id"),
            pick("variant_label"),
            pick("period"),
            conditionMessage(error)
        ),
        morph_id = morph_id,
        case_id = case_id,
        period = pick("period"),
        action = paste(
            "Inspect this case diagnostic and resume the run after correcting",
            "its inputs; independent cases have continued."
        )
    )
}
# }}}

# Read diagnostics through the result class' native interface. Legacy
# `epw_morph_result` objects are lists, while multi-year weather sequences are
# S7 objects and therefore require property access with `@`.
# morpher__result_diagnostics {{{
morpher__result_diagnostics <- function(result) {
    if (S7::S7_inherits(result, WeatherSequenceResult)) {
        # Direct-model results retain their physical statistics for backend
        # inspection and supply canonical rows separately for store consumers.
        if (!is.null(result@parts$runtime_diagnostics)) {
            return(result@parts$runtime_diagnostics)
        }
        return(result@diagnostics)
    }
    result$diagnostics
}
# }}}

# Describe how one complete weather recipe treats EPW weather fields. Roles are
# allowed to overlap: a method-transformed field can also be bounded or closed
# by the shared physical layer. The explicit inherited set is the complement of
# every active treatment and supports external method comparisons.
# morpher__weather_field_roles {{{
morpher__weather_field_roles <- function(recipe) {
    rules <- morpher__recipe_rules(recipe)
    weather_fields <- setdiff(
        EPW_FILE_COLUMNS,
        c("year", "month", "day", "hour", "minute", "data_source")
    )
    transformed <- unique(as.character(
        rules[required %in% TRUE & !derived, epw_field]
    ))
    derived <- unique(as.character(rules[derived %in% TRUE, epw_field]))
    transformed <- intersect(weather_fields, transformed)
    derived <- intersect(weather_fields, derived)

    policy <- epwphys__recipe_policy(recipe)
    physically_closed <- character()
    if (!is.null(policy)) {
        physically_closed <- policy@bounded_fields
        if (
            policy@humidity %in%
                c(
                    "preserve_specific_humidity",
                    "specific_humidity_target",
                    "absolute"
                )
        ) {
            physically_closed <- c(
                physically_closed,
                "relative_humidity",
                "dew_point_temperature"
            )
        }
        if (identical(policy@wind, "absolute")) {
            physically_closed <- c(
                physically_closed,
                "wind_speed",
                "wind_direction"
            )
        }
        if (identical(policy@shortwave, "absolute")) {
            physically_closed <- c(
                physically_closed,
                "global_horizontal_radiation",
                "diffuse_horizontal_radiation",
                "direct_normal_radiation"
            )
        }
    }
    physically_closed <- intersect(
        weather_fields,
        unique(physically_closed)
    )
    treated <- unique(c(transformed, derived, physically_closed))

    list(
        transformed_fields = sort(transformed),
        derived_fields = sort(derived),
        physically_closed_fields = sort(physically_closed),
        inherited_fields = sort(setdiff(weather_fields, treated))
    )
}
# }}}

# morpher__abort_diagnostics {{{
morpher__abort_diagnostics <- function(
    diagnostics,
    message = "EPW morphing preflight has blocking issues."
) {
    state__abort_diagnostics(
        diagnostics,
        message = message,
        schema = STATE_MORPHER_DIAGNOSTIC_SCHEMA,
        max_errors = 1L
    )
    invisible(NULL)
}
# }}}

# morpher__engine_by_columns {{{
morpher__engine_by_columns <- function(by) {
    map <- c(
        source_id = "source_id",
        experiment_id = "experiment_id",
        variant_label = "member_id",
        period = "interval",
        table_id = "table_id",
        frequency = "table_id"
    )
    unique(unname(map[intersect(by, names(map))]))
}
# }}}

# morpher__reference_case_by {{{
morpher__reference_case_by <- function(by) {
    setdiff(by, c("experiment_id", "period"))
}
# }}}

# Observations are site records rather than members of a future-model case.
# Match a site identifier when one is part of the case key and otherwise make
# the same observed reference available to every model/scenario case.
# morpher__observed_case_by {{{
morpher__observed_case_by <- function(by) {
    intersect(by, "site_id")
}
# }}}

# Resolve calendar columns with row-level compatibility for old extraction
# artifacts. Canonical CF fields take precedence; missing values fall back to
# existing columns and finally to the surrogate POSIXct timestamp.
# morpher__resolve_calendar_columns {{{
morpher__resolve_calendar_columns <- function(
    climate,
    month = FALSE,
    day = FALSE
) {
    n <- nrow(climate)
    time <- if ("time" %in% names(climate)) climate$time else NULL
    lt <- NULL
    get_lt <- function() {
        if (is.null(lt)) {
            lt <<- as.POSIXlt(time, tz = "UTC")
        }
        lt
    }

    # Resolve one field without replacing usable legacy values when a mixed
    # collection contains both old and current Parquet schemas.
    resolve <- function(target, canonical, fallback_fn) {
        value <- if (target %in% names(climate)) {
            as.integer(climate[[target]])
        } else {
            rep.int(NA_integer_, n)
        }
        if (canonical %in% names(climate)) {
            canonical_value <- as.integer(climate[[canonical]])
            present <- collapse::whichNA(canonical_value, invert = TRUE)
            if (length(present)) {
                value[present] <- canonical_value[present]
            }
        }
        if (!is.null(time) && anyNA(value)) {
            missing <- collapse::whichNA(value)
            value[missing] <- fallback_fn(get_lt())[missing]
        }
        data.table::set(climate, j = target, value = value)
    }

    if (any(c("year", "cf_year") %in% names(climate)) || !is.null(time)) {
        resolve("year", "cf_year", function(x) x$year + 1900L)
    }

    if (
        isTRUE(month) &&
            (any(c("month", "cf_month") %in% names(climate)) || !is.null(time))
    ) {
        resolve("month", "cf_month", function(x) x$mon + 1L)
    }
    if (
        isTRUE(day) &&
            (any(c("day", "cf_day") %in% names(climate)) || !is.null(time))
    ) {
        resolve("day", "cf_day", function(x) x$mday)
    }

    climate[]
}
# }}}

# morpher__normalize_context_climate {{{
morpher__normalize_context_climate <- function(
    climate,
    years = NULL,
    labels = NULL
) {
    climate <- data.table::as.data.table(data.table::copy(climate))
    if (!"time" %in% names(climate) && "datetime" %in% names(climate)) {
        data.table::set(climate, j = "time", value = climate[["datetime"]])
    }
    if ("variable" %in% names(climate)) {
        data.table::set(
            climate,
            j = "variable_id",
            value = climate[["variable"]]
        )
    }
    if (
        !"variant_label" %in% names(climate) && "member_id" %in% names(climate)
    ) {
        data.table::set(
            climate,
            j = "variant_label",
            value = climate[["member_id"]]
        )
    }
    if (!"period" %in% names(climate) && "interval" %in% names(climate)) {
        data.table::set(
            climate,
            j = "period",
            value = as.character(climate[["interval"]])
        )
    }
    climate <- morpher__resolve_calendar_columns(climate)
    if (!"period" %in% names(climate) && "year" %in% names(climate)) {
        if (!is.null(years) && !is.null(labels)) {
            idx <- collapse::fmatch(climate[["year"]], as.integer(years))
            data.table::set(
                climate,
                j = "period",
                value = as.character(labels)[idx]
            )
        } else {
            data.table::set(
                climate,
                j = "period",
                value = as.character(climate[["year"]])
            )
        }
    }
    if (!"units" %in% names(climate)) {
        data.table::set(climate, j = "units", value = NA_character_)
    }
    for (col in c("lon", "lat")) {
        if (!col %in% names(climate)) {
            data.table::set(climate, j = col, value = NA_real_)
        }
    }
    climate[]
}
# }}}

# morpher__context {{{
morpher__context <- function(
    epw,
    climate,
    recipe = epw_morph_recipe("original_morphing"),
    reference_climate = NULL,
    years = NULL,
    labels = NULL,
    reference_years = NULL,
    reference_labels = NULL,
    by = character(),
    case = NULL,
    strict = TRUE,
    warning = FALSE,
    observed_reference = NULL
) {
    if (!inherits(epw, "EpwFile")) {
        cli::cli_abort("`epw` must be an internal {.cls EpwFile} object.")
    }
    if (!inherits(recipe, "epw_morph_recipe")) {
        cli::cli_abort("`recipe` must be created by {.fn epw_morph_recipe}.")
    }
    climate <- morpher__normalize_context_climate(
        climate,
        years = years,
        labels = labels
    )
    if (!is.null(reference_climate)) {
        reference_climate <- morpher__normalize_context_climate(
            reference_climate,
            years = reference_years,
            labels = reference_labels
        )
    }
    if (!is.null(observed_reference)) {
        observed_reference <- morpher__normalize_context_climate(
            observed_reference
        )
    }
    checkmate::assert_character(by, any.missing = FALSE, unique = TRUE)
    epw <- epw$clone()
    # The explicit input set is the authoritative semantic view for new
    # components. Legacy fields remain available below so existing backends and
    # external extensions continue to receive the context they already consume.
    inputs <- weather__context_inputs(
        epw = epw,
        model_future = climate,
        model_historical = reference_climate,
        observed_reference = observed_reference
    )
    structure(
        list(
            inputs = inputs,
            epw = epw,
            climate = climate,
            reference_climate = reference_climate,
            observed_reference = observed_reference,
            recipe = recipe,
            years = years,
            labels = labels,
            reference_years = reference_years,
            reference_labels = reference_labels,
            by = by,
            case = case,
            strict = strict,
            warning = warning
        ),
        class = "morpher__context"
    )
}
# }}}

# morpher__context_required_columns {{{
morpher__context_required_columns <- function() {
    c("variable_id", "time", "period", "year", "lon", "lat", "units", "value")
}
# }}}

# morpher__validate_context {{{
morpher__validate_context <- function(context) {
    checkmate::assert_class(context, "morpher__context")
    climate <- context$climate
    missing <- setdiff(morpher__context_required_columns(), names(climate))
    if (length(missing)) {
        cli::cli_abort(
            "Canonical EPW morphing climate data are missing column(s): {.val {missing}}."
        )
    }
    invisible(context)
}
# }}}

# morpher__context_variable {{{
morpher__context_variable <- function(context, variable_id) {
    morpher__validate_context(context)
    target_variable_id <- state__chr1(variable_id)
    climate <- context$climate
    climate[climate[["variable_id"]] == target_variable_id]
}
# }}}

# morpher__context_reference_variable {{{
morpher__context_reference_variable <- function(context, variable_id) {
    morpher__validate_context(context)
    if (is.null(context$reference_climate)) {
        return(data.table::data.table())
    }
    missing <- setdiff(
        morpher__context_required_columns(),
        names(context$reference_climate)
    )
    if (length(missing)) {
        cli::cli_abort(
            "Canonical EPW morphing reference climate data are missing column(s): {.val {missing}}."
        )
    }
    target_variable_id <- state__chr1(variable_id)
    climate <- context$reference_climate
    climate[climate[["variable_id"]] == target_variable_id]
}
# }}}

# morpher__context_year_labels {{{
morpher__context_year_labels <- function(context) {
    if (!is.null(context$years)) {
        return(list(years = context$years, labels = context$labels))
    }
    climate <- context$climate
    if (!all(c("year", "period") %in% names(climate))) {
        return(list(years = NULL, labels = NULL))
    }
    period_years <- collapse::get_vars(climate, c("year", "period")) |>
        collapse::funique() |>
        data.table::copy() |>
        data.table::setDT()
    data.table::set(
        period_years,
        j = "year",
        value = as.integer(period_years[["year"]])
    )
    data.table::set(
        period_years,
        j = "period",
        value = as.character(period_years[["period"]])
    )
    if (anyNA(period_years[["year"]])) {
        period_years <- collapse::ss(
            period_years,
            collapse::whichNA(period_years[["year"]], invert = TRUE),
            check = FALSE
        ) |>
            data.table::copy() |>
            data.table::setDT()
    }
    data.table::setorderv(period_years, c("year", "period"))
    keep <- !collapse::fduplicated(period_years[["year"]])
    list(
        years = period_years[["year"]][keep],
        labels = period_years[["period"]][keep]
    )
}
# }}}

# morpher__context_pick_column {{{
morpher__context_pick_column <- function(
    data,
    primary,
    fallback = NULL,
    default = NA_character_
) {
    if (primary %in% names(data)) {
        return(data[[primary]])
    }
    if (!is.null(fallback) && fallback %in% names(data)) {
        return(data[[fallback]])
    }
    rep(default, nrow(data))
}
# }}}

# morpher__context_identity_rows {{{
morpher__context_identity_rows <- function(data) {
    data.table::data.table(
        activity_drs = state__chr(morpher__context_pick_column(
            data,
            "activity_drs",
            "activity_id"
        )),
        institution_id = state__chr(morpher__context_pick_column(
            data,
            "institution_id"
        )),
        source_id = state__chr(morpher__context_pick_column(data, "source_id")),
        experiment_id = state__chr(morpher__context_pick_column(
            data,
            "experiment_id"
        )),
        member_id = state__chr(morpher__context_pick_column(
            data,
            "member_id",
            "variant_label"
        )),
        table_id = state__chr(morpher__context_pick_column(
            data,
            "table_id",
            "frequency"
        )),
        lon = as.numeric(morpher__context_pick_column(
            data,
            "lon",
            default = NA_real_
        )),
        lat = as.numeric(morpher__context_pick_column(
            data,
            "lat",
            default = NA_real_
        ))
    )
}
# }}}

# morpher__monthly_climate {{{
morpher__monthly_climate <- function(
    data,
    years = NULL,
    labels = NULL,
    warning = FALSE,
    climate_aggregate = NULL
) {
    data <- data.table::as.data.table(data.table::copy(data))
    if (!nrow(data)) {
        return(data.table::data.table())
    }
    missing <- setdiff(
        c(
            "variable_id",
            "time",
            "year",
            "period",
            "units",
            "value",
            "lon",
            "lat"
        ),
        names(data)
    )
    if (length(missing)) {
        cli::cli_abort(
            "Canonical EPW morphing climate data are missing column(s): {.val {missing}}."
        )
    }
    data <- morpher__resolve_calendar_columns(data, month = TRUE, day = TRUE)
    data.table::set(data, j = "year", value = as.integer(data[["year"]]))
    data <- collapse::fsubset(data, !(month == 2L & day == 29L)) |>
        data.table::copy() |>
        data.table::setDT()

    checkmate::assert_integerish(
        years,
        lower = 1900,
        unique = TRUE,
        sorted = TRUE,
        any.missing = FALSE,
        null.ok = TRUE
    )
    if (is.null(years)) {
        data.table::set(
            data,
            j = "interval",
            value = as.factor(data[["period"]])
        )
    } else {
        years <- as.integer(years)
        missing_years <- setdiff(years, collapse::funique(data[["year"]]))
        if (length(missing_years)) {
            stop(
                "Input data does not contain any data of year ",
                paste0("'", missing_years, "'", collapse = ", "),
                "."
            )
        }
        data <- collapse::ss(
            data,
            data[["year"]] %iin% years,
            check = FALSE
        ) |>
            data.table::copy() |>
            data.table::setDT()
        if (is.null(labels)) {
            data.table::set(
                data,
                j = "interval",
                value = as.factor(data[["year"]])
            )
        } else {
            if (is.factor(labels)) {
                labels <- as.character(labels)
            }
            checkmate::assert_character(
                labels,
                any.missing = FALSE,
                len = length(years)
            )
            lvl <- as.factor(labels)
            idx <- collapse::fmatch(data[["year"]], years)
            data.table::set(data, j = "interval", value = lvl[idx])
        }
    }
    if (!nrow(data)) {
        return(morpher__aggregate_monthly_identity(
            data,
            climate_aggregate = climate_aggregate
        ))
    }

    if (isTRUE(warning)) {
        by_cols <- intersect(
            c(
                "variable_id",
                "table_id",
                "frequency",
                "source_id",
                "experiment_id",
                "variant_label",
                "member_id"
            ),
            names(data)
        )
        if (length(by_cols)) {
            g_warn <- collapse::GRP(
                data,
                by_cols,
                sort = TRUE,
                return.groups = TRUE,
                return.order = FALSE
            )
            n_yrs <- collapse::fndistinct(
                data[["year"]],
                g_warn,
                na.rm = FALSE,
                use.g.names = FALSE
            )
            bad_cases <- which(n_yrs < 10L)
            if (length(bad_cases)) {
                yr_splits <- collapse::gsplit(
                    data[["year"]],
                    g_warn,
                    use.g.names = FALSE
                )
                mes <- vapply(
                    seq_along(bad_cases),
                    function(k) {
                        ci <- bad_cases[[k]]
                        yrs <- paste0(
                            "'",
                            collapse::funique(yr_splits[[ci]], sort = TRUE),
                            "'",
                            collapse = ", "
                        )
                        sprintf("#%i | [%i] %s", k, n_yrs[[ci]], yrs)
                    },
                    character(1L)
                )
                warning(
                    "Case(s) shown below contains CMIP data less than a decade. ",
                    "The morphed data may not be able to capture average weather of the future climate.\n",
                    paste0(mes, collapse = "\n"),
                    call. = FALSE
                )
            }
        }
    }

    morpher__aggregate_monthly_identity(
        data,
        climate_aggregate = climate_aggregate
    )
}
# }}}

# Aggregate canonical climate rows by CMIP identity, units, month, and interval
# while preserving exact column order and empty-schema behavior.
# morpher__aggregate_monthly_identity {{{
morpher__aggregate_monthly_identity <- function(
    data,
    interval = data$interval,
    return_groups = FALSE,
    climate_aggregate = NULL
) {
    cols <- c(
        "activity_drs",
        "institution_id",
        "source_id",
        "experiment_id",
        "member_id",
        "table_id",
        "lon",
        "lat",
        "units",
        "value",
        "month",
        "interval"
    )
    if (!nrow(data)) {
        empty <- data.table::data.table(
            activity_drs = character(),
            institution_id = character(),
            source_id = character(),
            experiment_id = character(),
            member_id = character(),
            table_id = character(),
            lon = numeric(),
            lat = numeric(),
            units = character(),
            value = numeric(),
            month = integer(),
            interval = factor()
        )
        if (isTRUE(return_groups)) {
            return(list(data = empty, grp = NULL, years = integer()))
        }
        return(empty)
    }

    identity <- morpher__context_identity_rows(data)
    agg_dt <- data.table::data.table(
        identity,
        units = as.character(data$units),
        value = as.numeric(data$value),
        month = as.integer(data$month),
        interval = interval
    )
    group_cols <- c(
        "activity_drs",
        "institution_id",
        "source_id",
        "experiment_id",
        "member_id",
        "table_id",
        "units",
        "month",
        "interval"
    )
    g_out <- collapse::GRP(
        agg_dt,
        group_cols,
        sort = FALSE,
        return.groups = TRUE,
        return.order = FALSE
    )
    agg_spec <- climate_agg__normalize(climate_aggregate)
    yrs <- climate_agg__resolve_years(data)
    if (climate_agg__is_default_mean(agg_spec)) {
        agg <- collapse::fmean(
            collapse::get_vars(agg_dt, c("lon", "lat", "value")),
            g_out,
            na.rm = TRUE,
            use.g.names = FALSE
        )
    } else {
        coords <- collapse::fmean(
            collapse::get_vars(agg_dt, c("lon", "lat")),
            g_out,
            na.rm = TRUE,
            use.g.names = FALSE
        )
        agg <- list(
            lon = coords$lon,
            lat = coords$lat,
            value = climate_agg__apply_grouped(
                agg_dt$value,
                g = g_out,
                years = yrs,
                spec = agg_spec
            )
        )
    }
    out <- collapse::add_vars(g_out$groups, agg) |>
        data.table::copy() |>
        data.table::setDT()
    data.table::setcolorder(out, cols)
    if (isTRUE(return_groups)) {
        return(list(
            data = out,
            grp = g_out,
            years = yrs
        ))
    }
    out[]
}
# }}}

# morpher__factor_case_columns {{{
morpher__factor_case_columns <- function(data) {
    intersect(
        c(
            "activity_drs",
            "institution_id",
            "source_id",
            "experiment_id",
            "member_id",
            "interval"
        ),
        names(data)
    )
}
# }}}

# morpher__engine_complete_data {{{
morpher__engine_complete_data <- function(epw, parts, by = character()) {
    suppressMessages(epw$drop_unit())
    data_epw <- data.table::as.data.table(epw$data())

    parts <- parts[vapply(parts, nrow, integer(1L)) > 0L]
    if (!length(parts)) {
        return(data.table::data.table())
    }

    parts <- lapply(parts, function(dt) {
        dt <- data.table::copy(dt)
        drop <- intersect(c("delta", "alpha"), names(dt))
        if (length(drop)) {
            data.table::set(dt, j = drop, value = NULL)
        }
        dt
    })

    cols_dt <- c("datetime", "year", "month", "day", "hour", "minute")
    cols_by <- intersect(
        morpher__engine_by_columns(by),
        Reduce(intersect, lapply(parts, names))
    )
    keep_base <- c(cols_by, cols_dt)
    for (i in seq_along(parts)) {
        keep <- c(intersect(names(data_epw), names(parts[[i]])), keep_base)
        drop <- setdiff(names(parts[[i]]), keep)
        if (length(drop)) {
            data.table::set(parts[[i]], j = drop, value = NULL)
        }
    }

    merge_by <- c(cols_by, cols_dt)
    parts <- lapply(parts, function(part) {
        val_cols <- setdiff(names(part), merge_by)
        if (collapse::any_duplicated(collapse::get_vars(part, merge_by))) {
            if (!length(val_cols)) {
                keep <- collapse::whichv(
                    collapse::fduplicated(collapse::get_vars(part, merge_by)),
                    FALSE
                )
                return(
                    collapse::ss(part, keep, check = FALSE) |>
                        data.table::copy() |>
                        data.table::setDT()
                )
            }
            g_p <- collapse::GRP(
                part,
                merge_by,
                sort = FALSE,
                return.groups = TRUE,
                return.order = FALSE
            )
            # Only numeric/logical columns can be averaged; preserve non-numeric
            # fields (e.g., character/factor) via first value without corruption.
            is_num <- vapply(
                collapse::get_vars(part, val_cols),
                function(x) is.numeric(x) || is.logical(x),
                logical(1L)
            )
            num_cols <- val_cols[is_num]
            other_cols <- val_cols[!is_num]
            agg_list <- list(g_p$groups)
            if (length(num_cols)) {
                agg_list <- c(
                    agg_list,
                    list(collapse::fmean(
                        collapse::get_vars(part, num_cols),
                        g_p,
                        na.rm = FALSE,
                        use.g.names = FALSE
                    ))
                )
            }
            if (length(other_cols)) {
                agg_list <- c(
                    agg_list,
                    list(collapse::ffirst(
                        collapse::get_vars(part, other_cols),
                        g_p,
                        na.rm = FALSE,
                        use.g.names = FALSE
                    ))
                )
            }
            out_part <- do.call(collapse::add_vars, agg_list) |>
                data.table::copy() |>
                data.table::setDT()
            data.table::setcolorder(out_part, names(part))
            return(out_part)
        }
        part
    })
    key_ref <- collapse::get_vars(parts[[1L]], merge_by)
    all_val_cols <- unlist(
        lapply(parts, function(p) setdiff(names(p), merge_by)),
        use.names = FALSE
    )
    same_keys <- !collapse::any_duplicated(all_val_cols) &&
        (length(parts) == 1L ||
            all(vapply(
                parts[-1L],
                function(p) {
                    identical(collapse::get_vars(p, merge_by), key_ref)
                },
                logical(1L)
            )))
    if (same_keys) {
        extra_parts <- Filter(
            Negate(is.null),
            lapply(parts[-1L], function(p) {
                cols <- setdiff(names(p), merge_by)
                if (length(cols)) collapse::get_vars(p, cols) else NULL
            })
        )
        merged <- if (!length(extra_parts)) {
            parts[[1L]]
        } else {
            do.call(
                collapse::add_vars,
                c(list(parts[[1L]]), unname(extra_parts))
            ) |>
                data.table::copy() |>
                data.table::setDT()
        }
    } else {
        merged <- Reduce(
            function(x, y) {
                collapse::join(
                    x,
                    y,
                    on = merge_by,
                    how = "inner",
                    verbose = 0L,
                    overid = 2L
                )
            },
            parts
        ) |>
            data.table::copy() |>
            data.table::setDT()
    }

    if ("total_sky_cover" %in% names(merged)) {
        data.table::set(
            merged,
            j = "total_sky_cover",
            value = as.integer(round(merged$total_sky_cover))
        )
    }
    if ("opaque_sky_cover" %in% names(merged)) {
        data.table::set(
            merged,
            j = "opaque_sky_cover",
            value = as.integer(round(merged$opaque_sky_cover))
        )
    }

    value_cols <- setdiff(intersect(names(merged), names(data_epw)), cols_dt)
    complete_base <- data.table::copy(data_epw)
    data.table::set(
        complete_base,
        j = ".epw_order",
        value = seq_len(nrow(complete_base))
    )
    complete <- collapse::join(
        complete_base,
        merged,
        on = cols_dt,
        how = "left",
        multiple = TRUE,
        suffix = ".morphed",
        verbose = 0L,
        overid = 2L
    ) |>
        data.table::copy() |>
        data.table::setDT()
    for (col in value_cols) {
        morphed_col <- paste0(col, ".morphed")
        if (morphed_col %in% names(complete)) {
            idx <- collapse::whichNA(complete[[morphed_col]], invert = TRUE)
            if (length(idx)) {
                data.table::set(
                    complete,
                    i = idx,
                    j = col,
                    value = complete[[morphed_col]][idx]
                )
            }
            data.table::set(complete, j = morphed_col, value = NULL)
        }
    }
    data.table::setorderv(complete, ".epw_order")
    data.table::set(complete, j = ".epw_order", value = NULL)
    complete[]
}
# }}}

#' Create an EPW morphing backend result
#'
#' @description
#' Backend runner functions return `epw_morph_result` objects. Use
#' `epw_morph_result()` in custom backends after producing complete hourly EPW
#' weather data.
#'
#' @param context Canonical EPW morphing context supplied to the backend runner.
#' @param epw EPW object associated with the result.
#' @param data Complete hourly EPW weather data ready for Parquet output or
#'        EPW writing.
#' @param parts Optional named list of intermediate backend result tables.
#' @param diagnostics Optional backend diagnostic rows.
#' @param factors Optional backend factor rows.
#'
#' @return An `epw_morph_result` object.
#' @keywords internal
# epw_morph_result {{{
epw_morph_result <- function(
    context,
    epw = context$epw,
    data,
    parts = list(),
    diagnostics = morpher__empty_diagnostics(),
    factors = NULL
) {
    checkmate::assert_class(context, "morpher__context")
    if (!inherits(epw, "EpwFile")) {
        cli::cli_abort("`epw` must be an internal {.cls EpwFile} object.")
    }
    if (missing(data)) {
        cli::cli_abort("`data` must be supplied.")
    }
    checkmate::assert_list(parts, names = "named")
    data <- data.table::as.data.table(data.table::copy(data))
    morpher__engine_output(
        context,
        epw,
        parts = parts,
        data = data,
        diagnostics = diagnostics,
        factors = factors
    )
}
# }}}

# morpher__engine_output {{{
morpher__engine_output <- function(
    context,
    epw,
    parts,
    data = NULL,
    diagnostics = morpher__empty_diagnostics(),
    factors = NULL
) {
    if (is.null(data)) {
        data <- morpher__engine_complete_data(epw, parts, by = context$by)
    }
    if (
        isTRUE(weather_method__capability(
            context$recipe,
            "apply_engine_physical_policy"
        ))
    ) {
        # Backends that predate executable pipeline stages opt into engine-level
        # physical closure via their descriptor capability flag.
        physical <- epwphys__apply_groups(
            data,
            epwphys__recipe_policy(context$recipe),
            group_columns = morpher__factor_case_columns(data)
        )
        data <- physical$weather
    }
    structure(
        list(
            backend = context$recipe$backend,
            recipe = context$recipe,
            epw = epw,
            data = data,
            parts = parts,
            diagnostics = diagnostics,
            factors = factors
        ),
        class = "epw_morph_result"
    )
}
# }}}

# morpher__run_context {{{
morpher__run_context <- function(context) {
    checkmate::assert_class(context, "morpher__context")
    recipe_spec <- morpher__recipe_spec(context$recipe)
    if (!is.null(recipe_spec)) {
        # Reuse the option-resolved public transform contracts so execution
        # does not restore variables disabled by the configured recipe.
        input_contracts <- transform__input_contracts(
            recipe_spec,
            context$recipe
        )
        recipe__validate_inputs(
            recipe_spec,
            context$inputs,
            required_inputs = input_contracts$required_inputs,
            optional_inputs = input_contracts$optional_inputs
        )
    }
    backend <- epw_morph_backend(context$recipe$backend)
    result <- backend$run(context)
    if (
        !inherits(result, "epw_morph_result") &&
            !S7::S7_inherits(result, WeatherSequenceResult)
    ) {
        cli::cli_abort(
            "EPW morphing backend {.val {backend$name}} did not return an {.cls epw_morph_result} or {.cls WeatherSequenceResult}."
        )
    }
    if (!is.null(recipe_spec)) {
        actual_output_type <- if (
            S7::S7_inherits(
                result,
                WeatherSequenceResult
            )
        ) {
            result@output_type
        } else {
            "representative_year"
        }
        if (!identical(recipe_spec@output_type, actual_output_type)) {
            cli::cli_abort(c(
                "Future-weather backend output does not match its registered recipe contract.",
                "x" = "Recipe {.val {recipe_spec@name}} declares {.val {recipe_spec@output_type}} but returned {.val {actual_output_type}}."
            ))
        }
    }
    result
}
# }}}

# vim: fdm=marker :
