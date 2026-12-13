# Keep high-level planning tests independent of live ESGF catalogs.
test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

# enhanced_test__hourly_year {{{
enhanced_test__hourly_year <- function() {
    dates <- seq(as.Date("2001-01-01"), as.Date("2001-12-31"), by = "day")
    data.table::CJ(date = dates, hour = 1:24)[, `:=`(
        datetime = as.POSIXct(date, tz = "UTC") + hour * 3600,
        year = 2001L,
        month = as.integer(format(date, "%m")),
        day = as.integer(format(date, "%d")),
        minute = 60L,
        dry_bulb_temperature = 20 + 5 * sin(2 * pi * (hour - 8) / 24)
    )][]
}
# }}}

# enhanced_test__catalog {{{
enhanced_test__catalog <- function(
    experiment,
    variables,
    years,
    include_snd = TRUE
) {
    variables <- if (isTRUE(include_snd)) {
        variables
    } else {
        setdiff(variables, "snd")
    }
    data.table::data.table(
        source_id = "Model-A",
        experiment_id = experiment,
        variant_label = "r1i1p1f1",
        grid_label = ifelse(variables == "snd", "gr", "gn"),
        frequency = "mon",
        table_id = ifelse(variables == "snd", "LImon", "Amon"),
        variable_id = variables,
        datetime_start = sprintf("%d-01-01T00:00:00Z", min(years)),
        datetime_end = sprintf("%d-12-31T23:59:59Z", max(years))
    )
}
# }}}

# Build the deterministic monthly case whose full legacy EPW result is checked
# against the real Singapore IWEC baseline fixture below.
# enhanced_test__legacy_climate {{{
enhanced_test__legacy_climate <- function() {
    month <- 1:12
    phase <- 2 * pi * (month - 1) / 12
    spec <- list(
        tas = list(units = "K", value = 300 + 2 * sin(phase)),
        hurs = list(units = "%", value = 72 + 6 * cos(phase)),
        psl = list(units = "Pa", value = 101000 + 150 * sin(phase)),
        rlds = list(units = "W/m2", value = 390 + 15 * cos(phase)),
        rsds = list(units = "W/m2", value = 190 + 20 * sin(phase)),
        sfcWind = list(units = "m s-1", value = 2.5 + 0.3 * cos(phase)),
        clt = list(units = "%", value = 65 + 5 * sin(phase)),
        pr = list(units = "kg m-2 s-1", value = 2e-5 + 2e-6 * cos(phase))
    )
    data.table::rbindlist(lapply(names(spec), function(variable_id) {
        data.table::data.table(
            activity_drs = "ScenarioMIP",
            institution_id = "Test",
            source_id = "Model-A",
            experiment_id = "ssp585",
            member_id = "r1i1p1f1",
            variant_label = "r1i1p1f1",
            table_id = "Amon",
            variable_id = variable_id,
            time = as.POSIXct(sprintf("2060-%02d-15", month), tz = "UTC"),
            period = "future",
            year = 2060L,
            lon = 103.98,
            lat = 1.37,
            units = spec[[variable_id]]$units,
            value = spec[[variable_id]]$value
        )
    }))
}
# }}}

# Hash all 35 EPW fields after fixed-decimal canonicalization. This preserves a
# full-year golden regression while ignoring platform line endings and harmless
# sub-micro-unit floating-point differences from R and system math libraries.
# enhanced_test__legacy_weather_digest {{{
enhanced_test__legacy_weather_digest <- function(weather, digits = 6L) {
    weather <- data.table::as.data.table(weather)[,
        EPW_FILE_COLUMNS,
        with = FALSE
    ]
    encoded <- lapply(weather, function(value) {
        missing <- is.na(value)
        if (is.numeric(value) || is.integer(value)) {
            output <- formatC(
                as.numeric(value),
                format = "f",
                digits = digits,
                decimal.mark = "."
            )
        } else {
            output <- as.character(value)
        }
        output[missing] <- "<NA>"
        output
    })
    rows <- do.call(paste, c(encoded, sep = "\u001f"))
    checksum_bytes(charToRaw(paste(rows, collapse = "\n")), "sha256")
}
# }}}

# Encode a result column deterministically before hashing complete runner
# tables. Classes and factor levels are recorded separately by the snapshot.
# original_morphing_test__canonical_column {{{
original_morphing_test__canonical_column <- function(
    value,
    significant_digits = 7L
) {
    if (is.list(value) && !is.data.frame(value)) {
        return(vapply(
            value,
            function(item) {
                jsonlite::toJSON(
                    item,
                    auto_unbox = TRUE,
                    null = "null",
                    na = "string"
                )
            },
            character(1L)
        ))
    }

    if (inherits(value, "POSIXt")) {
        output <- format(
            value,
            format = "%Y-%m-%dT%H:%M:%OS6Z",
            tz = "UTC",
            usetz = FALSE
        )
    } else if (inherits(value, "Date")) {
        output <- format(value, "%Y-%m-%d")
    } else if (is.factor(value)) {
        output <- as.character(value)
    } else if (is.integer(value)) {
        output <- as.character(value)
    } else if (is.numeric(value)) {
        output <- rep.int(NA_character_, length(value))
        finite <- is.finite(value)
        # Use magnitude-neutral precision so large illuminance values and small
        # humidity ratios receive the same cross-platform relative tolerance.
        output[finite] <- formatC(
            value[finite],
            format = "e",
            digits = significant_digits - 1L,
            decimal.mark = "."
        )
        output[is.infinite(value) & value > 0] <- "<Inf>"
        output[is.infinite(value) & value < 0] <- "<-Inf>"
        output[is.nan(value)] <- "<NaN>"
    } else if (is.logical(value)) {
        output <- ifelse(value, "TRUE", "FALSE")
    } else {
        output <- as.character(value)
    }

    # Preserve missing values as data rather than allowing a platform-specific
    # character representation to enter the digest.
    output[is.na(value) & !is.nan(value)] <- "<NA>"
    output
}
# }}}

# Capture the complete schema, row order, and values of one runner table in a
# compact, reviewable form suitable for cross-platform test snapshots.
# original_morphing_test__table_behavior {{{
original_morphing_test__table_behavior <- function(
    data,
    significant_digits = 7L
) {
    data <- data.table::as.data.table(data)
    schema <- vapply(
        seq_along(data),
        function(index) {
            value <- data[[index]]
            details <- character()
            if (is.factor(value)) {
                details <- c(
                    details,
                    sprintf(
                        "levels=%s",
                        paste(levels(value), collapse = "/")
                    )
                )
            }
            if (inherits(value, "POSIXt")) {
                details <- c(
                    details,
                    sprintf(
                        "tz=%s",
                        attr(value, "tzone", exact = TRUE) %||% ""
                    )
                )
            }
            suffix <- if (length(details)) {
                sprintf("[%s]", paste(details, collapse = ";"))
            } else {
                ""
            }
            sprintf(
                "%s:%s%s",
                names(data)[[index]],
                paste(class(value), collapse = "/"),
                suffix
            )
        },
        character(1L)
    )
    encoded <- lapply(
        data,
        original_morphing_test__canonical_column,
        significant_digits = significant_digits
    )
    rows <- if (nrow(data) && ncol(data)) {
        do.call(paste, c(encoded, sep = "\u001f"))
    } else {
        character()
    }
    payload <- c(
        sprintf("rows=%d", nrow(data)),
        sprintf("columns=%d", ncol(data)),
        names(data),
        vapply(
            data,
            function(value) {
                paste(class(value), collapse = "/")
            },
            character(1L)
        ),
        rows
    )

    list(
        dimensions = sprintf("%dx%d", nrow(data), ncol(data)),
        schema = paste(schema, collapse = ","),
        digest = checksum_bytes(
            charToRaw(paste(payload, collapse = "\n")),
            "sha256"
        )
    )
}
# }}}

# Render compact behavior records as stable text rather than serializing R's
# nested object metadata into the checked-in snapshot.
# original_morphing_test__snapshot_json {{{
original_morphing_test__snapshot_json <- function(value) {
    jsonlite::toJSON(
        value,
        auto_unbox = TRUE,
        null = "null",
        na = "string",
        pretty = TRUE
    )
}
# }}}

# Snapshot every persisted and intermediate surface returned by an
# original-morphing runner while retaining the method identity and selected
# physical policy.
# original_morphing_test__result_behavior {{{
original_morphing_test__result_behavior <- function(result) {
    policy <- epwphys__recipe_policy(result$recipe)
    list(
        backend = result$backend,
        profile = result$recipe$profile,
        policy = policy@name,
        data = original_morphing_test__table_behavior(result$data),
        parts = lapply(result$parts, original_morphing_test__table_behavior),
        factors = original_morphing_test__table_behavior(result$factors),
        diagnostics = original_morphing_test__table_behavior(result$diagnostics)
    )
}
# }}}

# Build the same single-case context boundary used by EpwMorpher after it has
# separated model, scenario, member, and period cases.
# original_morphing_test__context {{{
original_morphing_test__context <- function(
    epw,
    climate,
    backend,
    profile,
    reference_climate = NULL,
    options = NULL
) {
    morpher__context(
        epw,
        climate,
        recipe = suppressWarnings(epw_morph_recipe(
            backend,
            profile = profile,
            options = options
        )),
        reference_climate = reference_climate,
        years = 2060L,
        labels = "future",
        reference_years = if (is.null(reference_climate)) NULL else 1995L,
        reference_labels = if (is.null(reference_climate)) {
            NULL
        } else {
            "reference"
        },
        by = c("source_id", "experiment_id", "variant_label", "period"),
        strict = TRUE
    )
}
# }}}

# Build matching future/reference cases that exercise every enhanced runner
# branch, including optional extrema, HUSS state humidity, and LImon snow.
# enhanced_test__change_climate {{{
enhanced_test__change_climate <- function(reference = FALSE) {
    month <- 1:12
    phase <- 2 * pi * (month - 1) / 12
    offset <- if (isTRUE(reference)) 0 else 1
    spec <- list(
        tas = list("K", 298 + 2 * offset + sin(phase)),
        tasmax = list("K", 303 + 3 * offset + sin(phase)),
        tasmin = list("K", 293 + offset + sin(phase)),
        huss = list("kg kg-1", 0.016 + 0.002 * offset + phase * 0),
        ps = list("Pa", 100700 + 100 * offset + phase * 0),
        hurs = list("%", 65 - 30 * offset + phase * 0),
        psl = list("Pa", 101000 + 100 * offset + 100 * sin(phase)),
        rlds = list("W/m2", 380 + 10 * offset + 10 * cos(phase)),
        rsds = list("W/m2", 180 + 20 * offset + 15 * sin(phase)),
        sfcWind = list("m s-1", 2.5 + 0.5 * offset + 0.2 * cos(phase)),
        clt = list("%", 60 + 5 * offset + 5 * sin(phase)),
        pr = list("kg m-2 s-1", 2e-5 + 2e-6 * offset + phase * 0),
        snd = list("m", 0.1 + 0.02 * offset + phase * 0)
    )
    year <- if (isTRUE(reference)) 1995L else 2060L
    data.table::rbindlist(lapply(names(spec), function(variable_id) {
        data.table::data.table(
            activity_drs = if (isTRUE(reference)) "CMIP" else "ScenarioMIP",
            institution_id = "Test",
            source_id = "Model-A",
            experiment_id = if (isTRUE(reference)) "historical" else "ssp585",
            member_id = "r1i1p1f1",
            variant_label = "r1i1p1f1",
            table_id = if (variable_id == "snd") "LImon" else "Amon",
            variable_id = variable_id,
            time = as.POSIXct(sprintf("%d-%02d-15", year, month), tz = "UTC"),
            period = if (isTRUE(reference)) "reference" else "future",
            year = year,
            lon = 103.98,
            lat = 1.37,
            units = spec[[variable_id]][[1L]],
            value = spec[[variable_id]][[2L]]
        )
    }))
}
# }}}

test_that("disabled precipitation preserves baseline EPW fields", {
    epw <- get_cached_epw()
    baseline <- data.table::as.data.table(epw$data())[, .(
        liquid_precip_depth,
        liquid_precip_rate
    )]
    future <- enhanced_test__change_climate()[variable_id != "pr"]
    reference <- enhanced_test__change_climate(
        reference = TRUE
    )[variable_id != "pr"]

    # Exercise the full enhanced backend with no precipitation rows present;
    # the inherited EPW fields must remain byte-for-byte equivalent as values.
    context <- original_morphing_test__context(
        epw,
        future,
        "original_morphing",
        "enhanced",
        reference,
        options = list(precipitation = "off")
    )
    result <- morpher__run_context(context)

    expect_equal(result$data$liquid_precip_depth, baseline$liquid_precip_depth)
    expect_equal(result$data$liquid_precip_rate, baseline$liquid_precip_rate)
    expect_false(any(result$factors$epw_field == "liquid_precip_depth"))

    # Registered recipes must apply the same option-resolved contract during
    # execution that the public transform used for discovery and extraction.
    registered_recipe <- transform__recipe(monthly_transform(
        "epwshiftr",
        precipitation = "off"
    ))
    registered_future <- data.table::copy(future)[, frequency := "mon"]
    registered_reference <- data.table::copy(reference)[, frequency := "mon"]
    registered_context <- morpher__context(
        epw,
        registered_future,
        recipe = registered_recipe,
        reference_climate = registered_reference,
        years = 2060L,
        labels = "future",
        reference_years = 1995L,
        reference_labels = "reference",
        by = c("source_id", "experiment_id", "variant_label", "period"),
        strict = TRUE
    )
    registered_result <- morpher__run_context(registered_context)

    expect_equal(
        registered_result$data$liquid_precip_depth,
        baseline$liquid_precip_depth
    )
    expect_equal(
        registered_result$data$liquid_precip_rate,
        baseline$liquid_precip_rate
    )
    expect_false(any(
        registered_result$factors$epw_field == "liquid_precip_depth"
    ))
})


test_that("Original morphing runner behavior is fixed across modes and profiles", {
    skip_on_cran()
    epw <- get_cached_epw()
    future <- enhanced_test__change_climate()
    reference <- enhanced_test__change_climate(reference = TRUE)
    contexts <- list(
        absolute_legacy = original_morphing_test__context(
            epw,
            future,
            "original_morphing_absolute",
            "legacy"
        ),
        absolute_enhanced = original_morphing_test__context(
            epw,
            future,
            "original_morphing_absolute",
            "enhanced"
        ),
        change_legacy = original_morphing_test__context(
            epw,
            future,
            "original_morphing",
            "legacy",
            reference
        ),
        change_enhanced = original_morphing_test__context(
            epw,
            future,
            "original_morphing",
            "enhanced",
            reference
        ),
        baseline_fallback = original_morphing_test__context(
            epw,
            future,
            "original_morphing",
            "enhanced"
        )
    )
    results <- lapply(contexts, morpher__run_context)

    # The no-reference original-morphing path must remain the absolute-target
    # runner for its own recipe rather than silently switching method identity.
    direct_fallback <- original_morphing__absolute_run(
        contexts$baseline_fallback,
        epw_morph_backend("original_morphing")
    )
    expect_identical(
        original_morphing_test__result_behavior(results$baseline_fallback),
        original_morphing_test__result_behavior(direct_fallback)
    )
    expect_identical(results$baseline_fallback$backend, "original_morphing")

    expect_snapshot(
        cat(original_morphing_test__snapshot_json(
            lapply(results, original_morphing_test__result_behavior)
        )),
        cran = TRUE
    )
})


test_that("Original morphing production case contexts preserve identity and isolation", {
    skip_on_cran()
    epw <- get_cached_epw()
    future_a <- enhanced_test__change_climate()
    reference_a <- enhanced_test__change_climate(reference = TRUE)
    future_b <- data.table::copy(future_a)
    reference_b <- data.table::copy(reference_a)
    future_b[, source_id := "Model-B"]
    reference_b[, source_id := "Model-B"]
    # Give the second model a distinct temperature change so accidental case
    # reuse is observable in the final full-year weather digest.
    future_b[variable_id == "tas", value := value + 1]

    results <- list(
        model_a = morpher__run_context(original_morphing_test__context(
            epw,
            future_a,
            "original_morphing",
            "enhanced",
            reference_a
        )),
        model_b = morpher__run_context(original_morphing_test__context(
            epw,
            future_b,
            "original_morphing",
            "enhanced",
            reference_b
        ))
    )

    expect_identical(unique(results$model_a$data$source_id), "Model-A")
    expect_identical(unique(results$model_b$data$source_id), "Model-B")
    expect_identical(
        results$model_a$data$datetime,
        results$model_b$data$datetime
    )
    expect_true(any(
        abs(
            results$model_a$data$dry_bulb_temperature -
                results$model_b$data$dry_bulb_temperature
        ) >
            1e-6
    ))
    expect_snapshot(
        cat(original_morphing_test__snapshot_json(
            lapply(results, original_morphing_test__result_behavior)
        )),
        cran = TRUE
    )
})


test_that("original-morphing profiles and current recipe JSON have explicit semantics", {
    enhanced <- epw_morph_recipe("original_morphing")
    legacy <- epw_morph_recipe("original_morphing", profile = "legacy")

    expect_identical(enhanced$profile, "enhanced")
    expect_identical(enhanced$methods[["tdb"]], "auto")
    expect_identical(enhanced$options$transition_hours, 72L)
    expect_identical(legacy$profile, "legacy")
    expect_identical(legacy$methods[["tdb"]], "combined")
    expect_identical(legacy$options$transition_hours, 0L)
    expect_identical(legacy$options$design_conditions, "preserve")
    expect_error(
        epw_morph_recipe(
            "original_morphing",
            options = list(transition_hours = 337L)
        ),
        "0 and 336"
    )

    expect_true(all(
        c("tasmax", "tasmin", "snd") %in%
            epw_morph_variables(enhanced, include_optional = TRUE)
    ))

    canonical <- transform__recipe(monthly_transform("original_morphing"))
    named_recipe <- cli_shift__recipe_from_json(morpher__json(canonical))
    expect_identical(named_recipe$recipe_spec, "original_morphing_monthly")
    expect_identical(named_recipe$methods[["tdb"]], "combined")

    old_array_json <- jsonlite::toJSON(
        list(
            name = "original_morphing",
            backend = "original_morphing",
            methods = unname(legacy$methods)
        ),
        auto_unbox = TRUE,
        null = "null"
    )
    expect_error(
        cli_shift__recipe_from_json(old_array_json),
        "unsupported recipe schema"
    )
})


test_that("legacy profile preserves the historical 35-field EPW golden output", {
    input <- get_cache_epw()
    epw <- get_cached_epw()
    context <- morpher__context(
        epw,
        enhanced_test__legacy_climate(),
        recipe = suppressWarnings(epw_morph_recipe(
            "original_morphing_absolute",
            profile = "legacy"
        )),
        years = 2060L,
        labels = "future",
        strict = TRUE
    )
    result <- morpher__run_context(context)
    expect_equal(nrow(result$data), 8760L)
    expect_equal(ncol(result$data) - 1L, 35L)

    output <- tempfile(fileext = ".epw")
    result$epw$set(result$data)$fill_abnormal()$save(
        output,
        overwrite = TRUE
    )
    expect_identical(
        readLines(output, n = 8L, warn = FALSE),
        readLines(input, n = 8L, warn = FALSE)
    )
    written <- epw_file_read(output)$data()
    expect_equal(nrow(written), 8760L)
    expect_equal(ncol(written) - 1L, 35L)
    expect_identical(
        enhanced_test__legacy_weather_digest(written),
        "d8730e0039d5e44c3c942103abc10f4c8b915d9ef17714613cd6ee4439ed9abd"
    )
})


test_that("enhanced temperature uses mean daily DTR and guarded auto fallback", {
    synthetic <- data.table::data.table(
        year = 2001L,
        month = 1L,
        day = rep(1:2, each = 2L),
        dry_bulb_temperature = c(10, 20, 20, 30)
    )
    dtr <- original_morphing__epw_monthly_dtr(
        synthetic,
        "dry_bulb_temperature"
    )
    expect_equal(dtr$val_daily_max, 25)
    expect_equal(dtr$val_daily_min, 15)
    expect_equal(dtr$val_dtr, 10)

    epw <- enhanced_test__hourly_year()
    baseline <- original_morphing__epw_monthly_dtr(
        epw,
        "dry_bulb_temperature"
    )
    target <- baseline[, .(
        month,
        value = val_mean + 2,
        units = "degC"
    )]
    target_max <- baseline[, .(
        month,
        value = val_mean + 2 + 0.6 * val_dtr,
        units = "degC"
    )]
    target_min <- baseline[, .(
        month,
        value = val_mean + 2 - 0.6 * val_dtr,
        units = "degC"
    )]
    morphed <- original_morphing__from_monthly_enhanced(
        "dry_bulb_temperature",
        epw,
        target,
        target_max,
        target_min,
        type = "auto",
        transition_hours = 72L
    )
    monthly <- morphed[,
        .(
            value = mean(dry_bulb_temperature)
        ),
        by = month
    ]
    expect_equal(monthly$value, target$value, tolerance = 1e-10)
    expect_true(all(morphed$method_applied == "combined"))

    target_max$value[[1L]] <- NA_real_
    fallback <- original_morphing__from_monthly_enhanced(
        "dry_bulb_temperature",
        epw,
        target,
        target_max,
        target_min,
        type = "auto",
        transition_hours = 0L
    )
    expect_true(all(fallback[month == 1L]$method_applied == "shift"))
    expect_true(all(
        fallback[month == 1L]$factor_status == "fallback_shift_missing_extremes"
    ))
})


test_that("monthly extrema share aggregation with explicit scientific identities", {
    target <- data.table::data.table(
        activity_drs = "ScenarioMIP",
        institution_id = "Institute",
        source_id = "Model-A",
        experiment_id = c("ssp245", "ssp585"),
        member_id = "r1i1p1f1",
        interval = c("near", "far"),
        month = 1L
    )
    projected <- data.table::data.table(
        activity_drs = "ScenarioMIP",
        institution_id = "Institute",
        source_id = "Model-A",
        experiment_id = rep(c("ssp245", "ssp585"), each = 2L),
        member_id = "r1i1p1f1",
        interval = rep(c("near", "far"), each = 2L),
        month = 1L,
        table_id = rep(c("day", "Amon"), 2L),
        value = c(10, 14, 20, 22)
    )
    attached <- morpher__attach_extreme_value(
        target,
        projected,
        "projected_max"
    )
    expect_equal(attached$projected_max, c(12, 21))

    # Historical extrema intentionally aggregate across experiment and interval
    # while retaining the model, member, and month identity.
    reference <- data.table::data.table(
        activity_drs = "ScenarioMIP",
        institution_id = "Historical Institute",
        source_id = "Model-A",
        experiment_id = c("historical", "hist-nat"),
        member_id = "r1i1p1f1",
        interval = c("baseline-a", "baseline-b"),
        month = 1L,
        value = c(4, 8)
    )
    attached <- morpher__attach_reference_extreme(
        target,
        reference,
        "reference_max"
    )
    expect_equal(attached$reference_max, c(6, 6))

    missing <- morpher__attach_extreme_value(
        target,
        NULL,
        "projected_max"
    )
    expect_true(all(is.na(missing$projected_max)))

    without_month <- data.table::copy(target)
    without_month[, month := NULL]
    expect_error(
        morpher__attach_extreme_value(
            without_month,
            projected,
            "projected_max"
        ),
        "Cannot align monthly extrema without a month column.",
        fixed = TRUE
    )
    expect_error(
        morpher__attach_reference_extreme(
            without_month,
            reference,
            "reference_max"
        ),
        "Cannot align historical monthly extrema without a month column.",
        fixed = TRUE
    )
})


test_that("cyclic smoothing is continuous and conserves every monthly target", {
    epw <- enhanced_test__hourly_year()
    target <- seq(-3, 8, length.out = 12L)
    factor <- morpher__constrained_month_series(
        epw$month,
        target,
        transition_hours = 72L
    )
    means <- data.table::data.table(
        month = epw$month,
        factor = factor
    )[, .(factor = mean(factor)), by = month]

    expect_equal(means$factor, target, tolerance = 1e-12)
    expect_lt(abs(factor[[1L]] - factor[[length(factor)]]), 0.5)
    expect_error(
        morpher__cyclic_month_basis(epw$month, 337L),
        "0 and 336"
    )

    # Spatial means can differ at machine precision between calendar months;
    # coordinates are metadata and must not split one scientific case.
    identity <- data.table::data.table(
        activity_drs = "ScenarioMIP",
        institution_id = "Institute",
        source_id = "Model-A",
        experiment_id = "ssp585",
        member_id = "r1i1p1f1",
        interval = "future",
        lon = c(103.98, 103.98 + 1e-14),
        lat = c(1.37, 1.37 + 1e-14)
    )
    expect_false(any(
        c("lon", "lat") %in%
            morpher__factor_case_columns(identity)
    ))
})


test_that("specific humidity round trips and saturates at physical bounds", {
    temperature <- c(-10, 5, 25, 40)
    humidity <- c(15, 45, 70, 99)
    pressure <- c(80000, 90000, 101325, 105000)
    huss <- epwphys__huss_from_rh_si(temperature, humidity, pressure)
    roundtrip <- epwphys__hurs_from_huss_si(
        huss,
        temperature + 273.15,
        pressure
    )
    expect_equal(roundtrip, humidity, tolerance = 1e-8)

    saturation <- epwphys__saturation_huss_si(temperature, pressure)
    expect_equal(
        epwphys__hurs_from_huss_si(
            saturation,
            temperature + 273.15,
            pressure
        ),
        rep(100, length(temperature)),
        tolerance = 1e-8
    )
    dew <- epwphys__dew_point_from_rh(temperature, humidity / 100)
    expect_true(all(dew <= temperature))
})


test_that("enhanced runner integrates HUSS, radiation, snow, and final headers", {
    epw <- get_cached_epw()
    context <- morpher__context(
        epw,
        enhanced_test__change_climate(),
        recipe = epw_morph_recipe("original_morphing"),
        reference_climate = enhanced_test__change_climate(reference = TRUE),
        years = 2060L,
        labels = "future",
        reference_years = 1995L,
        reference_labels = "reference",
        strict = TRUE
    )
    expect_identical(original_morphing__humidity_source(context), "huss")
    result <- morpher__run_context(context)
    weather <- result$data

    expect_equal(nrow(weather), 8760L)
    expect_true(all(
        weather$relative_humidity >= 0 &
            weather$relative_humidity <= 100
    ))
    expect_true(all(
        weather$dew_point_temperature <= weather$dry_bulb_temperature + 1e-10
    ))
    expect_true(all(
        weather$diffuse_horizontal_radiation >= 0 &
            weather$diffuse_horizontal_radiation <=
                weather$global_horizontal_radiation + 1e-10
    ))
    expect_true(all(
        weather$direct_normal_radiation >= 0 &
            weather$direct_normal_radiation <=
                weather$extraterrestrial_direct_normal_radiation + 1e-10
    ))

    geometry <- solar__epw_interval_geometry(
        weather,
        latitude = 1.37,
        longitude = 103.98,
        timezone = 8
    )
    expect_equal(
        weather$global_horizontal_radiation,
        weather$diffuse_horizontal_radiation +
            weather$direct_normal_radiation *
                geometry$effective_solar_projection,
        tolerance = 1e-8
    )
    result$epw$set(weather)
    epw_file__apply_morph_headers(
        result$epw,
        weather,
        context$recipe$options
    )
    output <- tempfile(fileext = ".epw")
    result$epw$fill_abnormal()$save(output, overwrite = TRUE)
    reread <- epw_file_read(output)
    expect_equal(nrow(reread$data()), 8760L)
    expect_identical(reread$header("DESIGN CONDITIONS"), "0")
    expect_identical(reread$header("GROUND TEMPERATURES")[[1L]], "3")
    expect_identical(reread$header("TYPICAL/EXTREME PERIODS")[[1L]], "6")
})


test_that("integrated solar geometry and radiation models obey EPW closure", {
    hours <- data.table::data.table(
        year = 2001L,
        month = 3L,
        day = 21L,
        hour = 1:24
    )
    geometry <- solar__epw_interval_geometry(
        hours,
        latitude = 0,
        longitude = 0,
        timezone = 0
    )
    expect_true(all(geometry$extraterrestrial_horizontal_radiation >= 0))
    expect_true(all(geometry$extraterrestrial_direct_normal_radiation >= 0))
    expect_true(any(geometry$extraterrestrial_horizontal_radiation == 0))
    expect_gt(max(geometry$extraterrestrial_horizontal_radiation), 1000)

    ghi <- 0.55 * geometry$extraterrestrial_horizontal_radiation
    dhi <- radiation__rbl_2010_diffuse(
        ghi,
        geometry,
        rep("2001-03-21", 24L)
    )
    closed <- epwphys__close_shortwave(ghi, dhi, geometry)
    expect_true(all(closed$dhi >= 0 & closed$dhi <= closed$ghi))
    expect_true(all(
        closed$dni >= 0 &
            closed$dni <=
                geometry$extraterrestrial_direct_normal_radiation +
                    1e-10
    ))
    expect_equal(
        closed$ghi,
        closed$dhi + closed$dni * geometry$effective_solar_projection,
        tolerance = 1e-10
    )

    light <- illuminance__perez_1990(
        closed$ghi,
        closed$dhi,
        closed$dni,
        geometry,
        dew_point = rep(15, 24L)
    )
    night <- geometry$effective_solar_projection <= .Machine$double.eps
    expect_true(all(unlist(light[night]) == 0))
    expect_true(all(unlist(light[!night]) >= 0, na.rm = TRUE))
})


test_that("snow depth uses metres-to-centimetres ratios without new events", {
    epw <- get_cached_epw()
    weather <- epw$data()
    weather[, snow_depth := 0]
    # Place the synthetic event away from the month-boundary transition so the
    # monthly ratio itself is tested independently of cyclic smoothing.
    weather[day == 15L & hour == 12L, snow_depth := 10]
    months <- 1:12
    climate <- data.table::data.table(
        time = as.POSIXct(sprintf("2060-%02d-15", months), tz = "UTC"),
        variable_id = "snd",
        period = "future",
        year = 2060L,
        lon = 0,
        lat = 45,
        units = "m",
        value = 0.2,
        source_id = "Model-A",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        table_id = "LImon"
    )
    reference <- data.table::copy(climate)
    reference[, `:=`(
        time = as.POSIXct(sprintf("1995-%02d-15", months), tz = "UTC"),
        period = "reference",
        year = 1995L,
        experiment_id = "historical",
        value = 0.1
    )]
    reference[as.integer(format(time, "%m", tz = "UTC")) == 1L, value := 0]
    context <- morpher__context(
        epw,
        climate,
        recipe = epw_morph_recipe("original_morphing"),
        reference_climate = reference,
        years = 2060L,
        labels = "future",
        reference_years = 1995L,
        reference_labels = "reference",
        strict = TRUE
    )
    snow <- original_morphing__snow_depth(weather, context)$data

    expect_equal(snow[month == 1L, mean(alpha)], 1, tolerance = 1e-10)
    expect_equal(snow[month == 2L, mean(alpha)], 2, tolerance = 1e-10)
    expect_equal(
        snow[month == 1L & snow_depth > 0]$snow_depth,
        10,
        tolerance = 0.25
    )
    expect_equal(
        snow[month == 2L & snow_depth > 0]$snow_depth,
        20,
        tolerance = 0.25
    )
    zero_time <- weather[snow_depth == 0, datetime]
    expect_true(all(snow[datetime %in% zero_time]$snow_depth == 0))
})


test_that("structured EPW headers round trip and enhanced policies recalculate", {
    path <- get_cache_epw()
    epw <- get_cached_epw()
    untouched <- tempfile(fileext = ".epw")
    epw$save(untouched, overwrite = TRUE)
    expect_identical(readLines(path, n = 8L), readLines(untouched, n = 8L))

    weather <- epw$data()
    epw_file__apply_morph_headers(
        epw,
        weather,
        epw_morph_recipe("original_morphing")$options
    )
    expect_identical(epw$header("DESIGN CONDITIONS"), "0")
    expect_identical(epw$header("GROUND TEMPERATURES")[[1L]], "3")
    expect_length(epw$header("GROUND TEMPERATURES"), 49L)
    expect_identical(epw$header("TYPICAL/EXTREME PERIODS")[[1L]], "6")
    expect_length(epw$header("TYPICAL/EXTREME PERIODS"), 25L)

    north <- epw_file__typical_extreme_periods(weather, 45)
    south <- epw_file__typical_extreme_periods(weather, -45)
    expect_length(north, 25L)
    expect_length(south, 25L)
    expect_false(identical(north, south))
})


test_that("CMIP6 auto tables resolve and intersect Amon plus LImon partitions", {
    transform <- monthly_transform("epwshiftr")
    reference <- shift_reference(years = 1995:2014)
    variables <- morpher__input_variables(transform__recipe(transform))
    climate <- shift_cmip6("Model-A", "ssp585")
    periods <- epw_morph_periods(`2060s` = 2055:2065)
    plan <- shift_spec__plan(
        request = shift_spec__request_from_cmip6(climate, periods, transform),
        site = shift_site(epw = get_cache_epw()),
        periods = periods,
        transform = transform,
        reference = reference,
        store = tempfile("enhanced-multitable-store-")
    )
    plan@meta$climate <- climate
    future <- enhanced_test__catalog(
        "ssp585",
        variables,
        2055:2065
    )
    reference_catalog <- enhanced_test__catalog(
        "historical",
        variables,
        1995:2014
    )
    selection <- shift_resolve__resolve_cmip6_selection(
        plan,
        future,
        reference_catalog
    )
    partitions <- shift_resolve__selection_partition_rows(selection, "future")

    expect_identical(selection$grid_label, "gn")
    expect_true(any(
        partitions$variable_id == "snd" &
            partitions$table_id == "LImon" &
            partitions$grid_label == "gr"
    ))
    expect_true(any(
        partitions$variable_id == "tas" &
            partitions$table_id == "Amon" &
            partitions$grid_label == "gn"
    ))
    expect_false("hurs" %in% partitions$variable_id)
    expect_true(all(c("huss", "tas", "ps") %in% partitions$variable_id))

    without_reference_snd <- shift_resolve__resolve_cmip6_selection(
        plan,
        future,
        enhanced_test__catalog(
            "historical",
            variables,
            1995:2014,
            include_snd = FALSE
        )
    )
    expect_false(
        "snd" %in%
            shift_resolve__selection_partition_rows(
                without_reference_snd,
                "future"
            )$variable_id
    )

    required_transform <- monthly_transform(
        "epwshiftr",
        snow_depth = "required"
    )
    required_plan <- shift_epw_future(
        sites = shift_site(epw = get_cache_epw()),
        climate = shift_cmip6("Model-A", "ssp585"),
        periods = list(`2060s` = 2055:2065),
        transform = required_transform,
        reference = reference,
        dir = tempfile("required-snd-output-"),
        store = tempfile("required-snd-store-"),
        control = shift_control(dry_run = TRUE)
    )@meta$children[[1L]]
    expect_error(
        shift_resolve__resolve_cmip6_selection(
            required_plan,
            future,
            enhanced_test__catalog(
                "historical",
                variables,
                1995:2014,
                include_snd = FALSE
            )
        ),
        class = "epwshiftr_shift_resolution_error"
    )
})


test_that("exact Amon and LImon partitions gate File rows and extraction plans", {
    skip_on_cran()

    paths <- c(tas = tempfile(fileext = ".nc"), snd = tempfile(fileext = ".nc"))
    write_local_cmip6_netcdf_fixture(paths[["tas"]], 2060L, "tas")
    write_local_cmip6_netcdf_fixture(paths[["snd"]], 2060L, "snd")
    on.exit(unlink(paths), add = TRUE)

    # Include the two tempting cross-combinations that union-style table/grid
    # filtering used to admit; only Amon/gn tas and LImon/gr snd are selected.
    combinations <- data.table::data.table(
        variable_id = c("tas", "tas", "snd", "snd"),
        table_id = c("Amon", "Amon", "LImon", "LImon"),
        grid_label = c("gn", "gr", "gr", "gn")
    )
    docs <- data.table::rbindlist(
        lapply(seq_len(nrow(combinations)), function(i) {
            variable_id <- combinations$variable_id[[i]]
            suffix <- sprintf(
                "%s-%s-%s",
                variable_id,
                combinations$table_id[[i]],
                combinations$grid_label[[i]]
            )
            row <- esgf_test__file_docs(
                path = basename(paths[[variable_id]]),
                opendap_url = paths[[variable_id]],
                download_url = paths[[variable_id]],
                variable_id = variable_id,
                frequency = "mon",
                table_id = combinations$table_id[[i]]
            )
            row$source_id <- "Model-A"
            row$grid_label <- combinations$grid_label[[i]]
            row$dataset_id <- paste0("dataset-", suffix)
            row$master_id <- paste0("master-", suffix)
            row$instance_id <- paste0("instance-", suffix)
            row$tracking_id <- paste0("hdl:test/", suffix)
            row$id <- paste0("file-", suffix, "|", row$dataset_id)
            row$title <- paste0(suffix, ".nc")
            row
        }),
        fill = TRUE
    )

    store_path <- tempfile("enhanced-partition-store-")
    store <- EsgStore$new(store_path)
    query_id <- store$add_files(esgf_test__file_result(as.data.frame(docs)))
    store$close()
    request <- shift_request(
        project = "CMIP6",
        model = "Model-A",
        scenarios = "ssp585",
        member = "r1i1p1f1",
        variables = c("tas", "snd"),
        frequency = "mon"
    )
    files <- shift_stage__new(
        ShiftFiles,
        "files",
        store_path = store_path,
        ids = list(query_id = query_id),
        meta = list(
            request = request,
            dataset_count = 4L,
            file_count = 4L,
            variables = c("tas", "snd"),
            fields = "*",
            result_fields = names(docs)
        )
    )
    partitions <- data.table::data.table(
        variable_id = c("tas", "snd"),
        table_id = c("Amon", "LImon"),
        grid_label = c("gn", "gr"),
        required = c(TRUE, FALSE)
    )
    expect_identical(
        class(shift_resolve__cmip6_partition_json(partitions)),
        "character"
    )
    selection <- data.table::data.table(
        source_id = "Model-A",
        variant_label = "r1i1p1f1",
        frequency = "mon",
        future_partitions_json = shift_resolve__cmip6_partition_json(partitions)
    )

    selected <- shift_resolve__files_for_partitions(
        files,
        selection,
        "ssp585",
        role = "future"
    )
    selected_rows <- shift_inspect(selected, "files")$to_data_table()
    expect_equal(nrow(selected_rows), 2L)
    expect_setequal(
        paste(
            selected_rows$variable_id,
            selected_rows$table_id,
            selected_rows$grid_label,
            sep = "/"
        ),
        c("tas/Amon/gn", "snd/LImon/gr")
    )

    climate <- shift_run__extract_selected_partitions(
        selected,
        selection,
        "ssp585",
        site = shift_site("SIN", 103.98, 1.37),
        periods = epw_morph_periods(future = 2060L),
        role = "future",
        fallback = "error"
    )
    coverage <- shift_inspect(climate, "coverage")
    expect_equal(length(shift_inspect__ids(climate)$plan_id), 2L)
    expect_true(all(coverage$complete))
    expect_setequal(coverage$variable_id, c("tas", "snd"))
})


test_that("CMIP6 table pins and named overrides persist through task specs", {
    pinned <- shift_cmip6("Model-A", "ssp585", table = "Amon")
    overridden <- shift_cmip6(
        "Model-A",
        "ssp585",
        table = c(snd = "LImon")
    )
    expect_identical(
        unname(unique(shift_spec__cmip6_variable_tables(
            c("tas", "snd"),
            "mon",
            pinned@table
        ))),
        "Amon"
    )
    expect_identical(
        unname(shift_spec__cmip6_variable_tables(
            c("tas", "snd"),
            "mon",
            overridden@table
        )),
        c("Amon", "LImon")
    )
    expect_identical(
        repro_replay__str_or_map_from_spec(list(snd = "LImon")),
        c(snd = "LImon")
    )
    expect_identical(
        epwshiftr_cli_config_climate(list(
            provider = "cmip6",
            model = list("Model-A"),
            scenarios = list("ssp585"),
            table = list(snd = "LImon")
        ))@table,
        c(snd = "LImon")
    )
})

test_that("Original morphing humidity capabilities keep hurs canonical and derive from surface inputs", {
    recipe <- epw_morph_recipe("original_morphing")
    requirements <- morpher__variable_requirements(recipe)
    guidance <- morpher__missing_variable_guidance(
        "hurs",
        present_variables = c("tas", "huss")
    )

    expect_equal(requirements$hurs, list(c("huss", "tas", "ps"), "hurs"))
    expect_equal(
        morpher__variable_requirements(
            epw_morph_recipe("original_morphing", profile = "legacy")
        )$hurs,
        list("hurs", c("huss", "tas", "ps"))
    )
    expect_true(all(
        c("hurs", "huss", "tas", "ps") %in%
            morpher__input_variables(recipe)
    ))
    expect_match(guidance$suffix, "huss \\+ tas \\+ ps")
    expect_no_match(guidance$suffix, "psl")

    expected <- 100 *
        (0.01 * 100000 / (0.621945 + (1 - 0.621945) * 0.01)) /
        exp(epwphys__psychro_ln_pws(300 - 273.15))
    expect_equal(
        epwphys__hurs_from_huss_si(0.01, 300, 100000),
        expected,
        tolerance = 1e-12
    )
    expect_error(
        morpher__humidity_input_si(100000, "hPa", "ps"),
        NA
    )
})

test_that("Original morphing change-factor and solar radiation helpers follow reference formulas", {
    data_epw <- data.table::data.table(
        datetime = as.POSIXct(
            c("2001-01-15 08:00:00", "2001-01-15 09:00:00"),
            tz = "UTC"
        ),
        year = 2001L,
        month = 1L,
        day = 15:16,
        hour = c(8L, 9L),
        minute = 60L,
        dry_bulb_temperature = c(20, 30)
    )
    future <- data.table::data.table(
        activity_drs = "ScenarioMIP",
        institution_id = "inst",
        source_id = "model",
        experiment_id = "ssp585",
        member_id = "r1i1p1f1",
        table_id = "day",
        lon = 0,
        lat = 0,
        units = "K",
        value = 305,
        month = 1L,
        interval = "future"
    )
    reference <- data.table::copy(future)
    reference[, `:=`(
        institution_id = "historical-institution",
        experiment_id = "historical",
        value = 300,
        interval = "reference"
    )]
    shifted <- original_morphing__from_monthly(
        "dry_bulb_temperature",
        data_epw,
        future,
        reference_mean = reference,
        type = "shift"
    )
    expect_equal(shifted$dry_bulb_temperature, c(25, 35), tolerance = 1e-8)

    # A model can be published by different ESGF institutions for the future
    # and historical experiments. Complete extrema must still retain the
    # combined temperature method for the same source and member.
    future_max <- data.table::copy(future)
    future_max[, value := 310]
    future_min <- data.table::copy(future)
    future_min[, value := 290]
    reference_max <- data.table::copy(reference)
    reference_max[, value := 305]
    reference_min <- data.table::copy(reference)
    reference_min[, value := 295]
    combined_epw <- data.table::copy(data_epw)
    combined_epw[, day := 15L]
    combined <- original_morphing__from_monthly_enhanced(
        "dry_bulb_temperature",
        combined_epw,
        future,
        reference_mean = reference,
        data_max = future_max,
        data_min = future_min,
        reference_max = reference_max,
        reference_min = reference_min,
        type = "combined",
        transition_hours = 0L
    )
    expect_true(all(combined$method_applied == "combined"))
    expect_true(all(combined$factor_status == "ok"))

    glob <- data.table::data.table(
        activity_drs = "ScenarioMIP",
        institution_id = "inst",
        source_id = "model",
        experiment_id = "ssp585",
        member_id = "r1i1p1f1",
        table_id = "day",
        lon = 0,
        lat = 0,
        interval = "future",
        datetime = as.POSIXct(
            c("2001-03-21 08:00:00", "2001-03-21 01:00:00"),
            tz = "UTC"
        ),
        year = 2001L,
        month = 3L,
        day = 21L,
        hour = c(8L, 1L),
        minute = 60L,
        global_horizontal_radiation = c(800, 800),
        delta = 0,
        alpha = 1
    )
    diff <- data.table::copy(glob)
    diff[, `:=`(
        global_horizontal_radiation = NULL,
        diffuse_horizontal_radiation = c(200, 200)
    )]
    dni <- original_morphing__direct_normal_radiation(
        glob,
        diff,
        latitude = 0,
        longitude = 0,
        timezone = 0
    )
    dni_value <- dni$direct_normal_radiation
    expect_gt(dni_value[[1L]], 800)
    expect_equal(dni_value[[2L]], 0)

    cloud_epw <- data.table::data.table(
        datetime = as.POSIXct("2001-01-01 01:00:00", tz = "UTC"),
        year = 2001L,
        month = 1L,
        day = 1L,
        hour = 1L,
        minute = 60L,
        total_sky_cover = 0L,
        opaque_sky_cover = 0L
    )
    cloud_target <- data.table::data.table(
        activity_drs = "ScenarioMIP",
        institution_id = "inst",
        source_id = "model",
        experiment_id = "ssp585",
        member_id = "r1i1p1f1",
        table_id = "day",
        lon = 0,
        lat = 0,
        units = "%",
        value = 40,
        month = 1L,
        interval = "future"
    )
    total_cover <- original_morphing__total_sky_cover(
        cloud_epw,
        NULL,
        data_mean = cloud_target
    )
    opaque <- original_morphing__opaque_sky_cover(cloud_epw, total_cover)
    expect_equal(total_cover$total_sky_cover, 4L)
    expect_true(is.na(total_cover$alpha))
    expect_equal(opaque$opaque_sky_cover, 2L)

    precip_epw <- data.table::data.table(
        datetime = as.POSIXct(
            c("2001-01-01 01:00:00", "2001-01-01 02:00:00"),
            tz = "UTC"
        ),
        year = 2001L,
        month = 1L,
        day = 1L,
        hour = 1:2,
        minute = 60L,
        liquid_precip_depth = c(1, 1),
        liquid_precip_rate = c(1, 1)
    )
    precip_target <- data.table::data.table(
        activity_drs = "ScenarioMIP",
        institution_id = "inst",
        source_id = "model",
        experiment_id = "ssp585",
        member_id = "r1i1p1f1",
        table_id = "day",
        lon = 0,
        lat = 0,
        dist = 0,
        units = "mm",
        value = 2,
        reference_value = 1,
        month = 1L,
        interval = "future"
    )
    doubled_precip <- original_morphing__precip_from_monthly(
        precip_epw,
        precip_target,
        strict = TRUE,
        change_factor = TRUE
    )
    expect_equal(sum(doubled_precip$liquid_precip_depth), 4)
    expect_equal(unique(doubled_precip$liquid_precip_rate), 1)

    dry_precip_epw <- data.table::copy(precip_epw)
    dry_precip_epw[, liquid_precip_depth := 0]
    expect_error(
        original_morphing__precip_from_monthly(
            dry_precip_epw,
            precip_target,
            strict = TRUE
        ),
        "no wet hours"
    )
    relaxed_dry <- NULL
    expect_warning(
        relaxed_dry <- original_morphing__precip_from_monthly(
            dry_precip_epw,
            precip_target,
            strict = FALSE
        ),
        "keeping the month dry"
    )
    expect_equal(sum(relaxed_dry$liquid_precip_depth), 0)

    missing_precip_epw <- data.table::copy(precip_epw)
    missing_precip_epw[, `:=`(
        liquid_precip_depth = 999,
        liquid_precip_rate = 99
    )]
    expect_error(
        original_morphing__precip_from_monthly(
            missing_precip_epw,
            precip_target,
            strict = TRUE
        ),
        "missing for every hour"
    )
    relaxed_missing <- NULL
    expect_warning(
        relaxed_missing <- original_morphing__precip_from_monthly(
            missing_precip_epw,
            precip_target,
            strict = FALSE
        ),
        "preserving missing precipitation"
    )
    expect_true(all(is.na(relaxed_missing$liquid_precip_depth)))
    expect_true(all(is.na(relaxed_missing$liquid_precip_rate)))

    partial_precip_epw <- data.table::copy(precip_epw)
    partial_precip_epw[
        2L,
        `:=`(
            liquid_precip_depth = 999,
            liquid_precip_rate = 99
        )
    ]
    relaxed_partial <- NULL
    expect_warning(
        relaxed_partial <- original_morphing__precip_from_monthly(
            partial_precip_epw,
            precip_target,
            strict = FALSE,
            change_factor = TRUE
        ),
        "contains missing hours"
    )
    expect_equal(relaxed_partial$liquid_precip_depth, c(2, NA_real_))
    expect_equal(relaxed_partial$liquid_precip_rate, c(1, NA_real_))
})

test_that("Original morphing combined temperature uses average daily EPW range", {
    data_epw <- data.table::data.table(
        datetime = as.POSIXct(
            c(
                "2001-01-01 01:00:00",
                "2001-01-01 02:00:00",
                "2001-01-02 01:00:00",
                "2001-01-02 02:00:00"
            ),
            tz = "UTC"
        ),
        year = 2001L,
        month = 1L,
        day = rep(1:2, each = 2L),
        hour = rep.int(1:2, 2L),
        minute = 60L,
        dry_bulb_temperature = c(10, 20, 0, 30)
    )
    climate <- function(value, variable_id) {
        data.table::data.table(
            activity_drs = "ScenarioMIP",
            institution_id = "inst",
            source_id = "model",
            experiment_id = "ssp585",
            member_id = "r1i1p1f1",
            table_id = "Amon",
            lon = 0,
            lat = 0,
            units = "K",
            variable_id = variable_id,
            value = value,
            month = 1L,
            interval = "future"
        )
    }
    future_mean <- climate(302, "tas")
    reference_mean <- climate(300, "tas")
    future_max <- climate(310, "tasmax")
    reference_max <- climate(306, "tasmax")
    future_min <- climate(290, "tasmin")
    reference_min <- climate(290, "tasmin")
    reference_mean[, `:=`(
        activity_drs = "CMIP",
        experiment_id = "historical",
        interval = "reference"
    )]
    reference_max[, `:=`(
        activity_drs = "CMIP",
        experiment_id = "historical",
        interval = "reference"
    )]
    reference_min[, `:=`(
        activity_drs = "CMIP",
        experiment_id = "historical",
        interval = "reference"
    )]
    future_max[, table_id := "AmonExtrema"]
    future_min[, table_id := "AmonExtrema"]
    reference_max[, table_id := "AmonReferenceExtrema"]
    reference_min[, table_id := "AmonReferenceExtrema"]

    morphed <- original_morphing__from_monthly(
        "dry_bulb_temperature",
        data_epw,
        future_mean,
        data_max = future_max,
        data_min = future_min,
        type = "combined",
        reference_mean = reference_mean,
        reference_max = reference_max,
        reference_min = reference_min
    )

    # The two daily ranges are 10 and 30 degrees, so equation (4) uses their
    # 20-degree average and produces alpha = (4 - 0) / 20 = 0.2.
    expect_equal(morphed$alpha, rep.int(0.2, 4L))
    expect_identical(unique(morphed$table_id), "Amon")
    expect_equal(
        morphed$dry_bulb_temperature,
        c(11, 23, -1, 35),
        tolerance = 1e-12
    )
})

# Humidity and snow have their own smoothing paths. Changing only provenance
# years must not change either physical result or its saved factors.
test_that("humidity and snow smoothing ignore representative source-year labels", {
    epw <- get_cached_epw()
    weather <- data.table::copy(epw$data())
    data.table::set(weather, j = "year", value = 2001L)
    data.table::set(
        weather,
        j = "datetime",
        value = as.POSIXct(
            sprintf("2001-%02d-%02d", weather$month, weather$day),
            tz = "UTC"
        ) +
            weather$hour * 3600
    )
    data.table::set(weather, j = "snow_depth", value = 10)
    mixed <- data.table::copy(weather)
    years <- c(
        1991L,
        1985L,
        1994L,
        1982L,
        1993L,
        1987L,
        1992L,
        1981L,
        1990L,
        1983L,
        1989L,
        1986L
    )[mixed$month]
    data.table::set(mixed, j = "year", value = years)
    data.table::set(
        mixed,
        j = "datetime",
        value = as.POSIXct(
            sprintf("%d-%02d-%02d", years, mixed$month, mixed$day),
            tz = "UTC"
        ) +
            mixed$hour * 3600
    )
    future <- enhanced_test__change_climate()
    for (variable in c("huss", "snd")) {
        index <- which(future$variable_id == variable)
        data.table::set(
            future,
            i = index,
            j = "value",
            value = future$value[index] *
                (1 + 0.1 * sin(2 * pi * seq_along(index) / 12))
        )
    }
    context <- morpher__context(
        epw,
        future,
        recipe = epw_morph_recipe("original_morphing"),
        reference_climate = enhanced_test__change_climate(reference = TRUE),
        years = 2060L,
        labels = "future",
        reference_years = 1995L,
        reference_labels = "reference",
        strict = TRUE
    )
    results <- lapply(list(weather, mixed), function(data) {
        temperature <- original_morphing__field(
            data,
            context,
            "tas",
            "dry_bulb_temperature",
            "auto",
            change_factor = TRUE,
            max_var = "tasmax",
            min_var = "tasmin"
        )
        list(
            humidity = original_morphing__huss_state(
                data,
                context,
                temperature,
                data.table::data.table()
            ),
            snow = original_morphing__snow_depth(data, context)$data
        )
    })
    expect_equal(
        results[[1L]]$humidity$rh$delta,
        results[[2L]]$humidity$rh$delta,
        tolerance = 1e-12
    )
    expect_equal(
        results[[1L]]$humidity$rh$relative_humidity,
        results[[2L]]$humidity$rh$relative_humidity,
        tolerance = 1e-12
    )
    expect_equal(
        results[[1L]]$snow$alpha,
        results[[2L]]$snow$alpha,
        tolerance = 1e-12
    )
    expect_equal(
        results[[1L]]$snow$snow_depth,
        results[[2L]]$snow$snow_depth,
        tolerance = 1e-12
    )
})

# Build a representative EPW year with known monthly signals. Source-year labels
# are deliberately independent of the physical month/day ordering of the year.
# monthly_calendar_test__year {{{
monthly_calendar_test__year <- function(mixed = FALSE) {
    time <- seq(
        as.POSIXct("2001-01-01", tz = "UTC"),
        by = "hour",
        length.out = 8760L
    )
    month <- as.integer(format(time, "%m"))
    day <- as.integer(format(time, "%d"))
    hour <- as.integer(format(time, "%H")) + 1L
    year <- if (mixed) {
        c(
            1991L,
            1985L,
            1994L,
            1982L,
            1993L,
            1987L,
            1992L,
            1981L,
            1990L,
            1983L,
            1989L,
            1986L
        )[month]
    } else {
        rep.int(2001L, length(time))
    }
    data.table::data.table(
        datetime = as.POSIXct(
            sprintf("%d-%02d-%02d", year, month, day),
            tz = "UTC"
        ) +
            hour * 3600,
        year = year,
        month = month,
        day = day,
        hour = hour,
        minute = 60L,
        temperature = 20 + 5 * sin(2 * pi * (hour - 8) / 24),
        epw_mean = 20,
        delta_target = sin(2 * pi * month / 12),
        alpha_target = 0.2 * cos(2 * pi * month / 12),
        method_applied = "combined"
    )
}
# }}}

# A TMY's source years must not change its cyclic factors. Reversed input order
# additionally checks that smoothing restores caller order after calendar sorting.
test_that("monthly smoothing follows the representative calendar across source years", {
    ordinary <- monthly_calendar_test__year()
    mixed <- monthly_calendar_test__year(mixed = TRUE)
    before <- data.table::copy(mixed)
    for (method in c("shift", "combined", "stretch")) {
        for (width in c(72L, 73L)) {
            expected <- morpher__smooth_enhanced_factors(
                ordinary,
                "temperature",
                method,
                width
            )
            actual <- morpher__smooth_enhanced_factors(
                mixed,
                "temperature",
                method,
                width
            )
            expect_equal(actual$delta, expected$delta, tolerance = 1e-12)
            expect_equal(actual$alpha, expected$alpha, tolerance = 1e-12)
            expect_identical(actual$datetime, mixed$datetime)
            reverse <- nrow(mixed):1L
            reordered <- morpher__smooth_enhanced_factors(
                mixed[reverse],
                "temperature",
                method,
                width
            )
            expect_equal(
                reordered$delta,
                expected$delta[reverse],
                tolerance = 1e-12
            )
            expect_equal(
                reordered$alpha,
                expected$alpha[reverse],
                tolerance = 1e-12
            )
            expect_identical(reordered$datetime, mixed$datetime[reverse])
        }
    }
    expect_identical(mixed, before)
})

test_that("HUSS state morphing applies specific humidity delta without shadowing tdb delta", {
    epw <- get_cached_epw()
    data_epw <- epw_file__calculation_weather(
        suppressMessages(epw$clone()$add_unit()$data())
    )
    future <- enhanced_test__change_climate()
    reference <- enhanced_test__change_climate(reference = TRUE)
    context <- original_morphing_test__context(
        epw,
        future,
        "original_morphing",
        "enhanced",
        reference
    )
    tdb <- original_morphing__field(
        data_epw,
        context,
        "tas",
        "dry_bulb_temperature",
        "auto",
        change_factor = TRUE,
        max_var = "tasmax",
        min_var = "tasmin"
    )
    pressure <- original_morphing__field(
        data_epw,
        context,
        "psl",
        "atmospheric_pressure",
        "shift",
        change_factor = TRUE
    )
    humidity <- original_morphing__huss_state(data_epw, context, tdb, pressure)
    rh <- humidity$rh
    tdew <- humidity$tdew

    # Specific-humidity change is +0.002 kg/kg across every month, whereas
    # `tdb$delta` is +2 degC; shadowing would corrupt `huss_delta` by 1000x.
    expect_equal(rh$delta, rep(0.002, nrow(rh)), tolerance = 1e-12)
    expect_false(any(abs(rh$delta - tdb$delta) < 1))
    expect_true(all(rh$relative_humidity >= 0 & rh$relative_humidity <= 100))
    expect_gt(sum(rh$relative_humidity < 100 - 1e-6), 0.9 * nrow(rh))
    expect_gt(sum(rh$factor_status == "ok"), 0.9 * nrow(rh))
    expect_true(all(
        tdew$dew_point_temperature <= tdb$dry_bulb_temperature + 1e-10
    ))

    # Verify ASHRAE psychrometric closure between morphed tdb, pressure, RH,
    # dew point, and baseline + delta specific humidity.
    baseline_huss <- epwphys__huss_from_rh_si(
        as.numeric(data_epw$dry_bulb_temperature),
        as.numeric(data_epw$relative_humidity),
        as.numeric(data_epw$atmospheric_pressure)
    )
    sat_huss <- epwphys__saturation_huss_si(
        tdb$dry_bulb_temperature,
        pressure$atmospheric_pressure
    )
    expected_huss <- pmin(pmax(baseline_huss + rh$delta, 0), sat_huss)
    closed_huss <- epwphys__huss_from_rh_si(
        tdb$dry_bulb_temperature,
        rh$relative_humidity,
        pressure$atmospheric_pressure
    )
    expect_equal(closed_huss, expected_huss, tolerance = 1e-8)
    expect_equal(
        tdew$dew_point_temperature,
        epwphys__dew_point_from_rh(
            tdb$dry_bulb_temperature,
            rh$relative_humidity / 100
        ),
        tolerance = 1e-8
    )
})

# Build a complete, constant-wind year so fallback arithmetic has an analytic
# reference while cyclic smoothing still exercises both year boundaries.
# monthly_stretch_test__year {{{
monthly_stretch_test__year <- function() {
    time <- seq(
        as.POSIXct("2001-01-01", tz = "UTC"),
        by = "hour",
        length.out = 8760L
    )
    data.table::data.table(
        datetime = time,
        year = 2001L,
        month = as.integer(format(time, "%m")),
        day = as.integer(format(time, "%d")),
        hour = as.integer(format(time, "%H")) + 1L,
        minute = 60L,
        wind_speed = 2
    )
}
# }}}

# Exercise both reference choices and the two invalid-stretch conditions.
test_that("enhanced stretch fallbacks apply the recorded additive method", {
    withr::local_options(epwshiftr.morph.threshold_alpha = 3)
    base_epw <- monthly_stretch_test__year()
    january <- which(base_epw$month == 1L)
    for (absolute in c(FALSE, TRUE)) {
        for (reason in c("zero", "threshold")) {
            for (width in c(0L, 72L)) {
                epw <- data.table::copy(base_epw)
                future <- data.table::data.table(
                    month = 1:12,
                    units = "m s-1",
                    value = 4
                )
                reference <- data.table::copy(future)
                data.table::set(reference, j = "value", value = 2)
                if (reason == "zero") {
                    data.table::set(reference, i = 1L, j = "value", value = 0)
                    if (absolute) {
                        data.table::set(
                            epw,
                            i = january,
                            j = "wind_speed",
                            value = 0
                        )
                    }
                } else {
                    data.table::set(future, i = 1L, j = "value", value = 10)
                }
                before <- data.table::copy(epw)
                args <- list(
                    var = "wind_speed",
                    data_epw = epw,
                    data_mean = future,
                    type = "stretch",
                    transition_hours = width
                )
                if (absolute) {
                    fun <- original_morphing__from_monthly_enhanced
                    baseline_mean <- mean(epw$wind_speed[january])
                } else {
                    fun <- original_morphing__from_monthly_enhanced
                    args$reference_mean <- reference
                    baseline_mean <- reference$value[1L]
                }
                actual <- do.call(fun, args)
                expected <- epw$wind_speed[january] +
                    future$value[1L] -
                    baseline_mean
                expect_equal(
                    actual$wind_speed[january],
                    expected,
                    tolerance = 1e-12
                )
                expect_true(all(actual$method_applied[january] == "shift"))
                expect_true(all(actual$alpha[january] == 0))
                expect_true(all(grepl(
                    "fallback_shift",
                    actual$factor_status[january]
                )))
                expect_equal(
                    actual$wind_speed,
                    data.table::fifelse(
                        actual$method_applied == "shift",
                        epw$wind_speed + actual$delta,
                        epw$wind_speed * actual$alpha
                    ),
                    tolerance = 1e-12
                )
                expect_identical(epw, before)
            }
        }
    }
})

# Versioned recipe identity prevents corrected monthly outputs from reusing
# artifacts produced before the fallback and HUSS delta arithmetic fixes.
test_that("enhanced monthly recipe invalidates the earlier arithmetic identity", {
    transform <- monthly_transform("epwshiftr")
    expect_identical(transform@recipe_version, 4L)
    expect_identical(recipe__get("epwshiftr_monthly")@method_version, 4L)
    for (version in c(1L, 2L, 3L)) {
        spec <- transform__spec_value(transform)
        spec$recipe_version <- version
        expect_error(transform__from_spec(spec), "version")
    }
})

test_that("radiation__rbl_2010_diffuse matches per-case shift across interleaved groups and edge helpers hold", {
    # Interleave 2 cases across 3 days so group rows are non-contiguous
    base_dt <- data.table::data.table(
        case = rep(c("case_A", "case_B"), times = 48L),
        day = rep(c(rep(1L, 24L), rep(2L, 24L)), each = 2L),
        ghi = rep(seq(0, 800, length.out = 24L), times = 4L) +
            rep(c(0, 50), times = 48L),
        ext = rep(
            c(rep(0, 6L), seq(200, 1200, length.out = 12L), rep(0, 6L)),
            each = 2L
        ),
        ast = rep(rep(seq(0.5, 23.5, by = 1), times = 2L), each = 2L),
        alt = rep(rep(seq(-20, 70, length.out = 24L), times = 2L), each = 2L)
    )
    geom <- list(
        extraterrestrial_horizontal_radiation = base_dt$ext,
        apparent_solar_time = base_dt$ast,
        solar_altitude = base_dt$alt
    )
    actual <- radiation__rbl_2010_diffuse(
        base_dt$ghi,
        geom,
        day_key = base_dt$day,
        case_key = base_dt$case
    )

    # Independent per-case reference using explicit subset + data.table::shift
    expected <- numeric(nrow(base_dt))
    for (c_id in c("case_A", "case_B")) {
        idx <- which(base_dt$case == c_id)
        sub <- base_dt[idx]
        kt <- data.table::fifelse(
            sub$ext > .Machine$double.eps,
            pmax(0, sub$ghi) / sub$ext,
            0
        )
        dkt <- stats::ave(pmax(0, sub$ghi), sub$day, FUN = sum) /
            pmax(stats::ave(sub$ext, sub$day, FUN = sum), 1e-16)
        dkt[stats::ave(sub$ext, sub$day, FUN = sum) <= .Machine$double.eps] <- 0
        pk <- data.table::shift(kt, 1L, type = "lag")
        nk <- data.table::shift(kt, 1L, type = "lead")
        pers <- data.table::fcase(
            is.na(pk) & is.na(nk) ,
            kt                    ,
            is.na(pk)             ,
            nk                    ,
            is.na(nk)             ,
            pk                    ,
            default = 0.5 * (pk + nk)
        )
        lp <- -5.38 +
            6.63 * kt +
            0.006 * sub$ast -
            0.007 * sub$alt +
            1.75 * dkt +
            1.31 * pers
        df <- pmin(1, pmax(0, 1 / (1 + exp(lp))))
        diff <- pmax(0, sub$ghi) * df
        diff[sub$ext <= .Machine$double.eps] <- pmax(0, sub$ghi)[
            sub$ext <= .Machine$double.eps
        ]
        expected[idx] <- pmin(pmax(0, sub$ghi), pmax(0, diff))
    }
    expect_equal(actual, expected, tolerance = 1e-14)

    # Century & non-century leap year month lengths
    expect_identical(
        morpher__precip_month_days(c(1900L, 2000L, 2100L, 2024L), 2L),
        c(28L, 29L, 28L, 29L)
    )
    expect_identical(
        morpher__precip_month_days(c(1900L, 2000L), 4L),
        c(30L, 30L)
    )

    # All-NA / Inf handling in original_morphing__epw_monthly & dtr
    na_epw <- data.table::data.table(
        year = rep(2020L, 48L),
        month = c(rep(1L, 24L), rep(2L, 24L)),
        day = c(rep(1L, 24L), rep(1L, 24L)),
        hour = rep(1:24, 2L),
        dry_bulb_temperature = c(rep(NA_real_, 24L), rep(Inf, 24L))
    )
    mon_na <- original_morphing__epw_monthly(na_epw, "dry_bulb_temperature")
    expect_true(all(is.na(mon_na$val_mean)))
    expect_true(all(is.na(mon_na$val_max)))
    expect_true(all(is.na(mon_na$val_min)))
    dtr_na <- original_morphing__epw_monthly_dtr(na_epw, "dry_bulb_temperature")
    expect_true(all(is.na(dtr_na$val_dtr)))
})

test_that("original morphing helpers handle 0-row, leap-only, and invalid-month edge cases", {
    # 1. radiation__rbl_2010_diffuse 0-row (matching and mismatched key lengths)
    expect_identical(
        radiation__rbl_2010_diffuse(
            numeric(0),
            data.table::data.table(
                extraterrestrial_horizontal_radiation = numeric(0),
                apparent_solar_time = numeric(0),
                solar_altitude = numeric(0)
            ),
            character(0),
            character(0)
        ),
        numeric(0)
    )
    expect_identical(
        radiation__rbl_2010_diffuse(
            numeric(0),
            list(),
            character(0),
            c("a", "b")
        ),
        numeric(0)
    )

    # 2. morpher__monthly_target_vector NA, out-of-range, fractional, char, factor
    expect_identical(
        morpher__monthly_target_vector(
            data.table::data.table(
                month = c(NA_integer_, -1L, 0L, 1L, 13L),
                val = c(99, 10, 20, 5.5, 88)
            ),
            "val"
        ),
        c(5.5, rep(NA_real_, 11L))
    )
    expect_identical(
        morpher__monthly_target_vector(
            data.table::data.table(
                month = c(1.0, 1.5, 2.9, Inf, -Inf, NaN),
                val = c(1.1, 2.2, 3.3, 4.4, 5.5, 6.6)
            ),
            "val"
        ),
        c(1.1, rep(NA_real_, 11L))
    )
    expect_identical(
        morpher__monthly_target_vector(
            data.table::data.table(
                month = c("1", "01", "2", "abc", NA_character_, "13"),
                val = c(1.1, 2.2, 3.3, 4.4, 5.5, 6.6)
            ),
            "val"
        ),
        c(1.1, 3.3, rep(NA_real_, 10L))
    )
    expect_identical(
        morpher__monthly_target_vector(
            data.table::data.table(
                month = factor(c("1", "2", "13")),
                val = c(1.1, 2.2, 3.3)
            ),
            "val"
        ),
        c(1.1, 2.2, rep(NA_real_, 10L))
    )

    # 3. original_morphing__epw_monthly & original_morphing__epw_monthly_dtr 0-row
    mon0 <- original_morphing__epw_monthly(
        data.table::data.table(
            month = integer(),
            dry_bulb_temperature = numeric()
        ),
        "dry_bulb_temperature"
    )
    expect_identical(nrow(mon0), 0L)
    expect_identical(names(mon0), c("month", "val_mean", "val_max", "val_min"))

    dtr0 <- original_morphing__epw_monthly_dtr(
        data.table::data.table(
            year = integer(),
            month = integer(),
            day = integer(),
            dry_bulb_temperature = numeric()
        ),
        "dry_bulb_temperature"
    )
    expect_identical(nrow(dtr0), 0L)
    expect_identical(
        names(dtr0),
        c("month", "val_mean", "val_daily_max", "val_daily_min", "val_dtr")
    )

    # 4. morpher__constrained_month_series 0-length
    expect_identical(
        morpher__constrained_month_series(integer(), rep(1, 12L), 6L),
        numeric()
    )

    # 5. original_morphing__monthly_precip_variable Feb-29-only input
    epw_obj <- epw_file_read(
        system.file(
            "extdata/examples/SGP_Singapore.486980_IWEC.epw",
            package = "epwshiftr",
            mustWork = TRUE
        )
    )
    leap_pr <- data.table::data.table(
        activity_drs = "CMIP",
        institution_id = "Inst",
        source_id = "M1",
        experiment_id = "ssp585",
        member_id = "r1i1p1f1",
        table_id = "day",
        variable_id = "pr",
        time = as.POSIXct("2020-02-29 12:00:00", tz = "UTC"),
        year = 2020L,
        month = 2L,
        day = 29L,
        period = "future",
        units = "kg m-2 s-1",
        value = 1e-4,
        lon = 104,
        lat = 1.3
    )
    ctx_pr <- morpher__context(
        epw_obj,
        leap_pr,
        recipe = epw_morph_recipe("original_morphing"),
        strict = FALSE
    )
    pr0 <- original_morphing__monthly_precip_variable(
        ctx_pr,
        "pr",
        reference = FALSE
    )
    expect_identical(nrow(pr0), 0L)
    expect_identical(
        names(pr0),
        c(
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
    )
    expect_true(is.factor(pr0$interval))

    # 6. original_morphing__huss_state guards NA / out-of-range month in GRP groups
    suppressMessages(epw_obj$drop_unit())
    epw_dt <- data.table::as.data.table(epw_obj$data())
    huss_clim <- data.table::data.table(
        activity_drs = "CMIP",
        institution_id = "Inst",
        source_id = "M1",
        experiment_id = "ssp585",
        member_id = "r1i1p1f1",
        table_id = "Amon",
        variable_id = "huss",
        time = as.POSIXct(sprintf("2060-%02d-15", 1:12), tz = "UTC"),
        year = 2060L,
        month = 1:12,
        day = 15L,
        period = "future",
        units = "kg/kg",
        value = rep(0.015, 12L),
        lon = 104,
        lat = 1.3
    )
    ctx_huss <- morpher__context(
        epw_obj,
        huss_clim,
        recipe = epw_morph_recipe("original_morphing"),
        years = 2060L,
        labels = "future",
        by = "source_id",
        strict = FALSE
    )
    tdb_in <- data.table::data.table(
        activity_drs = "CMIP",
        institution_id = "Inst",
        source_id = "M1",
        experiment_id = "ssp585",
        member_id = "r1i1p1f1",
        lon = 104,
        lat = 1.3,
        interval = factor("future"),
        datetime = epw_dt$datetime,
        year = epw_dt$year,
        month = epw_dt$month,
        day = epw_dt$day,
        hour = epw_dt$hour,
        minute = epw_dt$minute,
        dry_bulb_temperature = epw_dt$dry_bulb_temperature + 1.0
    )
    huss_ok <- original_morphing__huss_state(
        epw_dt,
        ctx_huss,
        tdb_in,
        data.table::data.table()
    )
    expect_identical(nrow(huss_ok$rh), nrow(tdb_in))
    expect_true(all(is.finite(huss_ok$rh$relative_humidity)))

    extra_epw <- data.table::copy(epw_dt[1L])
    extra_epw[, month := 13L]
    epw_dt_oob <- data.table::rbindlist(list(epw_dt, extra_epw))
    extra_row <- data.table::copy(tdb_in[1L])
    extra_row[, month := 13L]
    tdb_oob <- data.table::rbindlist(list(tdb_in, extra_row))
    # Out-of-range month must not expand delta_target past length 12 (the
    # downstream cyclic basis error confirms delta_target stayed length 12).
    expect_error(
        original_morphing__huss_state(
            epw_dt_oob,
            ctx_huss,
            tdb_oob,
            data.table::data.table()
        ),
        "subscript out of bounds"
    )
})

test_that("original_morphing__attach_reference does not mutate caller target data.table", {
    target <- data.table::data.table(
        source_id = "Model-A",
        member_id = "r1i1p1f1",
        month = c(1L, 2L),
        value = c(25.0, 26.0)
    )
    target_snapshot <- data.table::copy(target)
    target_addr <- data.table::address(target)

    reference <- data.table::data.table(
        source_id = "Model-A",
        member_id = "r1i1p1f1",
        month = c(1L, 1L, 2L),
        value = c(20.0, 22.0, 24.0)
    )

    attached <- original_morphing__attach_reference(
        target,
        reference,
        "ref_val"
    )
    expect_identical(target, target_snapshot)
    expect_identical(data.table::address(target), target_addr)
    expect_false("ref_val" %in% names(target))
    expect_equal(attached$ref_val, c(21.0, 24.0))

    empty_attached <- original_morphing__attach_reference(
        target,
        reference[0L],
        "ref_val"
    )
    expect_identical(target, target_snapshot)
    expect_false("ref_val" %in% names(target))
    expect_true(all(is.na(empty_attached$ref_val)))
})

test_that("original_morphing__prepare_monthly_inputs validates references, aligns units, and preserves caller inputs", {
    data_epw <- data.table::data.table(
        datetime = as.POSIXct(
            c("2001-01-01 01:00:00", "2001-01-01 13:00:00"),
            tz = "UTC"
        ),
        year = 2001L,
        month = 1L,
        day = 1L,
        hour = c(1L, 13L),
        minute = 60L,
        dry_bulb_temperature = c(10, 20)
    )
    future <- data.table::data.table(
        activity_drs = "ScenarioMIP",
        institution_id = "InstA",
        source_id = "Model-A",
        experiment_id = "ssp585",
        member_id = "r1i1p1f1",
        table_id = "Amon",
        lon = 0,
        lat = 0,
        units = "K",
        value = 300,
        month = 1L,
        interval = "future"
    )
    future_snapshot <- data.table::copy(future)
    reference <- data.table::copy(future)
    reference[, `:=`(
        experiment_id = "historical",
        interval = "reference",
        value = 298
    )]
    reference_snapshot <- data.table::copy(reference)

    expect_null(original_morphing__prepare_monthly_inputs(
        "dry_bulb_temperature",
        data_epw,
        future[0L]
    ))
    expect_error(
        original_morphing__prepare_monthly_inputs(
            "dry_bulb_temperature",
            data_epw,
            future,
            reference_mean = reference[0L],
            strict = TRUE
        ),
        "requires reference climate data"
    )
    expect_null(original_morphing__prepare_monthly_inputs(
        "dry_bulb_temperature",
        data_epw,
        future,
        reference_mean = reference[0L],
        strict = FALSE
    ))

    prep_dtr <- original_morphing__prepare_monthly_inputs(
        "dry_bulb_temperature",
        data_epw,
        future,
        reference_mean = reference,
        summary_mode = "dtr",
        extrema_mode = "scientific"
    )
    expect_identical(future, future_snapshot)
    expect_identical(reference, reference_snapshot)
    expect_true(prep_dtr$has_ref)
    expect_equal(prep_dtr$data_mean$value, 26.85, tolerance = 1e-12)
    expect_equal(prep_dtr$data_mean$reference_value, 24.85, tolerance = 1e-12)
    expect_equal(prep_dtr$data_mean$epw_mean, 15, tolerance = 1e-12)
    expect_equal(prep_dtr$data_mean$epw_dtr, 10, tolerance = 1e-12)
    expect_true(all(
        c("value_max", "value_min", "reference_max", "reference_min") %in%
            names(prep_dtr$data_mean)
    ))

    prep_ext <- original_morphing__prepare_monthly_inputs(
        "dry_bulb_temperature",
        data_epw,
        future,
        summary_mode = "extrema",
        extrema_mode = "none"
    )
    expect_false(prep_ext$has_ref)
    expect_equal(prep_ext$data_mean$epw_max, 20, tolerance = 1e-12)
    expect_equal(prep_ext$data_mean$epw_min, 10, tolerance = 1e-12)
    expect_false("value_max" %in% names(prep_ext$data_mean))
})

test_that("original_morphing__resolve_options() returns a plain named list", {
    opts <- original_morphing__resolve_options("enhanced")
    expect_identical(class(opts), "list")
    expect_false(inherits(opts, "original_morphing_options"))
    expect_true(is.character(names(opts)) && all(nzchar(names(opts))))
})

# vim: fdm=marker :
