# Keep high-level planning tests independent of live ESGF catalogs.
test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

# Memoize deterministic (year, calendar) hourly CF grids across variables and
# roles so integration tests avoid repeating identical calendar decompositions.
# hourly_kqdm_test__year_grid {{{
hourly_kqdm_test__year_grid <- local({
    cache <- new.env(parent = emptyenv())
    function(year, calendar) {
        year <- as.integer(year)
        key <- paste0(year, "|", calendar)
        hit <- cache[[key]]
        if (!is.null(hit)) {
            return(hit)
        }
        year_days <- cf_time__year_days(year, calendar)[[1L]]
        hour_index <- seq.int(0L, year_days * 24L - 1L)
        fields <- cf_time_offset2date(
            hour_index %/% 24L,
            data.frame(year = year, month = 1L, day = 1L),
            calendar
        )
        fields$hour <- hour_index %% 24L
        fields$minute <- 0L
        fields$second <- 0
        coordinates <- cf_time__coordinates(fields, calendar)
        hit <- list(
            n = length(hour_index),
            hour = fields$hour,
            annual = coordinates$annual_phase,
            daylight = pmax(0, sin(pi * (fields$hour - 6) / 12)),
            time = as.POSIXct(sprintf("%04d-01-01", year), tz = "UTC") +
                hour_index * 3600,
            coordinates = coordinates,
            cf_second_of_day = as.numeric(fields$hour) * 3600
        )
        cache[[key]] <- hit
        hit
    }
})
# }}}

# Construct one complete hourly variable over one or more native-calendar years
# so the integration fixture can exercise every post-interpolation component.
# hourly_kqdm_test__series {{{
hourly_kqdm_test__series <- function(
    variable,
    years,
    role = c("observed", "historical", "future"),
    calendar = "noleap"
) {
    role <- match.arg(role)
    units <- switch(
        variable,
        tas = "K",
        ps = "Pa",
        huss = "kg kg-1",
        hurs = "%",
        uas = "m s-1",
        vas = "m s-1",
        sfcWind = "m s-1",
        rsds = "W m-2",
        rsdsdiff = "W m-2"
    )
    rows <- lapply(seq_along(years), function(index) {
        year <- as.integer(years[[index]])
        grid <- hourly_kqdm_test__year_grid(year, calendar)
        n <- grid$n
        hour <- grid$hour
        annual <- grid$annual
        daylight <- grid$daylight
        base <- switch(
            variable,
            tas = 288 +
                8 * sin(2 * pi * annual) +
                3 * sin(2 * pi * hour / 24),
            ps = 101325 + 500 * sin(2 * pi * annual),
            huss = 0.008 +
                0.001 * sin(2 * pi * annual) +
                0.0002 * cos(2 * pi * hour / 24),
            hurs = 55 +
                12 * sin(2 * pi * annual) +
                3 * cos(2 * pi * hour / 24),
            uas = 2 +
                0.4 * sin(2 * pi * annual) +
                0.1 * cos(2 * pi * hour / 24),
            vas = -3 +
                0.3 * sin(2 * pi * annual) -
                0.1 * sin(2 * pi * hour / 24),
            sfcWind = 3 +
                0.6 * sin(2 * pi * annual) +
                0.2 * cos(2 * pi * hour / 24),
            rsds = 1 + daylight * (450 + 80 * sin(2 * pi * annual)),
            rsdsdiff = 1 + daylight * (120 + 20 * sin(2 * pi * annual))
        )
        # Role-specific changes keep every distribution non-degenerate while
        # retaining physically valid values for the final closure policy.
        value <- if (variable %in% c("tas", "ps")) {
            base +
                switch(
                    role,
                    observed = if (identical(variable, "tas")) -1 else -100,
                    historical = 0,
                    future = if (identical(variable, "tas")) 2 else 200
                )
        } else {
            base *
                switch(
                    role,
                    observed = 1.05,
                    historical = 1,
                    future = 1.1
                )
        }
        value <- value + (index - 1L) * 0.01
        data.frame(
            site_id = rep.int("A", n),
            source_id = rep.int(
                if (identical(role, "observed")) "station" else "example-model",
                n
            ),
            experiment_id = rep.int(
                switch(
                    role,
                    observed = "observed",
                    historical = "historical",
                    future = "ssp585"
                ),
                n
            ),
            variant_label = rep.int("r1i1p1f1", n),
            grid_label = rep.int("gn", n),
            table_id = rep.int("hour", n),
            period = rep.int(
                if (identical(role, "future")) "2060s" else "reference",
                n
            ),
            variable_id = rep.int(variable, n),
            value = as.numeric(value),
            units = rep.int(units, n),
            frequency = rep.int("hour", n),
            time = grid$time,
            lon = rep.int(103.98, n),
            lat = rep.int(1.37, n),
            grid$coordinates,
            cf_second_of_day = grid$cf_second_of_day,
            stringsAsFactors = FALSE
        )
    })
    data.table::rbindlist(rows, use.names = TRUE)
}
# }}}

# Assemble the six-variable role tables required by the built-in hourly
# kernel-QDM recipe without involving remote collection or extraction.
# hourly_kqdm_test__role {{{
hourly_kqdm_test__role <- function(
    years,
    role = c("observed", "historical", "future"),
    calendar = "noleap"
) {
    role <- match.arg(role)
    data.table::rbindlist(
        lapply(
            EPW_MORPH_HOURLY_KQDM_VARIABLES,
            hourly_kqdm_test__series,
            years = years,
            role = role,
            calendar = calendar
        ),
        use.names = TRUE
    )
}
# }}}

# Reduce the hourly fixture to bounded three-hourly model samples. Point-state
# variables use the CMIP6 `3hrPt` facet and include one following boundary
# sample; radiation variables use the interval-mean `3hr` facet.
# hourly_kqdm_test__model_role {{{
hourly_kqdm_test__model_role <- function(
    years,
    role = c("historical", "future"),
    calendar = "360_day"
) {
    role <- match.arg(role)
    point_variables <- setdiff(
        EPW_MORPH_HOURLY_KQDM_MODEL_VARIABLES,
        SOLAR_RADIATION_VARIABLES
    )
    point <- lapply(point_variables, function(variable) {
        source <- hourly_kqdm_test__series(
            variable,
            c(years, max(years) + 1L),
            role,
            calendar
        )
        boundary <- source$cf_year == max(years) + 1L &
            source$cf_day_of_year == 1L &
            source$cf_second_of_day == 0
        source <- source[
            (source$cf_year %in%
                years &
                source$cf_second_of_day %% 10800 == 0) |
                boundary,
        ]
        source$frequency <- "3hrPt"
        source$table_id <- "3hr"
        native_second <- temporal__native_seconds(source, calendar)
        source$time <- as.POSIXct("2000-01-01", tz = "UTC") +
            native_second -
            native_second[[1L]]
        source
    })
    radiation <- lapply(SOLAR_RADIATION_VARIABLES, function(variable) {
        source <- hourly_kqdm_test__series(
            variable,
            years,
            role,
            calendar
        )
        source <- source[source$cf_second_of_day %% 10800 == 0, ]
        start_second <- source$cf_second_of_day
        midpoint_second <- start_second + 5400
        midpoint_hour <- midpoint_second / 3600
        daylight <- pmax(0, sin(pi * (midpoint_hour - 6) / 12))
        seasonal <- 1 + 0.15 * sin(2 * pi * source$annual_phase)
        source$value <- switch(
            variable,
            rsds = 450 * daylight * seasonal,
            rsdsdiff = 120 * daylight * seasonal
        ) *
            if (identical(role, "future")) 1.1 else 1
        source$cf_second_of_day <- midpoint_second
        source$annual_phase <- (source$cf_day_of_year -
            1 +
            midpoint_second / 86400) /
            source$cf_year_days
        native_second <- temporal__native_seconds(source, calendar)
        source$time <- as.POSIXct("2000-01-01", tz = "UTC") +
            native_second -
            native_second[[1L]]
        source$time_bound_start <- source$time - 5400
        source$time_bound_end <- source$time + 5400
        source$frequency <- "3hr"
        source$table_id <- "3hr"
        source$lon <- 0
        source$lat <- 0
        source
    })
    data.table::rbindlist(c(point, radiation), use.names = TRUE, fill = TRUE)
}
# }}}

# Use the smallest valid KDE grid in integration tests while preserving the
# same variable-specific settings resolution used by production execution.
# hourly_kqdm_test__overrides {{{
hourly_kqdm_test__overrides <- function() {
    stats::setNames(
        lapply(EPW_MORPH_HOURLY_KQDM_VARIABLES, function(variable) {
            list(grid_points = 128L, min_samples = 3L)
        }),
        EPW_MORPH_HOURLY_KQDM_VARIABLES
    )
}
# }}}

test_that("hourly kernel QDM configures an explicit site-specific shift plan", {
    reference <- shift_reference(years = 1995:2014)
    observed <- shift_reference(
        plan_id = "observed-hourly-plan",
        periods = epw_morph_periods(observed = 1995:2014),
        role = "observed_reference"
    )
    transform <- do.call(
        hourly_transform,
        c(
            list(method = "kernel_qdm"),
            hourly_kqdm_test__overrides()
        )
    )
    climate <- shift_cmip6(
        "EC-Earth3",
        "ssp585",
        member = "r1i1p1f1",
        grid = "gr",
        frequency = HOURLY_KQDM_MODEL_FREQUENCIES
    )
    periods <- epw_morph_periods(`2060s` = 2061:2062)
    plan <- shift_spec__plan(
        request = shift_spec__request_from_cmip6(climate, periods, transform),
        site = shift_site(epw = get_cache_epw()),
        periods = periods,
        transform = transform,
        reference = reference,
        observed_reference = observed,
        store = tempfile("method-reference-store-")
    )
    recipe <- plan@meta$recipe
    spec <- shift_persist__plan_spec(plan)
    rebuilt <- shift_persist__plan_from_spec(spec)

    expect_identical(recipe$name, "hourly_kernel_qdm")
    expect_identical(recipe$backend, "hourly_kernel_qdm")
    expect_identical(recipe$policy, "harmonized")
    expect_identical(recipe$components, hourly_kqdm__pipeline()@components)
    expect_identical(
        epw_morph_variables(recipe),
        EPW_MORPH_HOURLY_KQDM_VARIABLES
    )
    expect_identical(
        morpher__input_variables(recipe),
        c(
            "tas",
            "ps",
            "huss",
            "uas",
            "vas",
            "rsds",
            "rsdsdiff",
            "tasmin",
            "tasmax"
        )
    )
    expect_true(transform__requires_input(transform, "model_historical"))
    expect_true(transform__requires_input(transform, "observed_reference"))
    expect_identical(
        plan@meta$request@meta$frequency,
        HOURLY_KQDM_MODEL_FREQUENCIES
    )
    expect_identical(
        plan@meta$request@meta$variables,
        c(
            EPW_MORPH_HOURLY_KQDM_MODEL_VARIABLES,
            HOURLY_WEATHER_EXTREMA_VARIABLES
        )
    )
    expect_identical(
        plan@meta$request@meta$time,
        c(
            "2060-12-31T21:00:00Z",
            "2063-01-01T02:59:59Z"
        )
    )
    expect_identical(
        rebuilt@meta$observed_reference@plan_id,
        "observed-hourly-plan"
    )
    expect_identical(
        rebuilt@meta$recipe$options$signal_overrides$tas$grid_points,
        128L
    )
    historical_request <- shift_resolve__historical_request(
        plan,
        "https://example.org"
    )
    expect_identical(
        historical_request@meta$variables,
        c(
            EPW_MORPH_HOURLY_KQDM_MODEL_VARIABLES,
            HOURLY_WEATHER_EXTREMA_VARIABLES
        )
    )
    expect_identical(
        historical_request@meta$options$file_time,
        c(
            "1994-12-31T21:00:00Z",
            "2015-01-01T02:59:59Z"
        )
    )

    expect_error(
        transform__validate_execution_inputs(hourly_transform("kernel_qdm")),
        "requires.*reference"
    )
    expect_error(
        transform__validate_execution_inputs(
            hourly_transform("kernel_qdm"),
            reference = reference
        ),
        "requires.*calibration"
    )
    expect_error(
        shift_epw_future(
            sites = shift_site(epw = get_cache_epw()),
            climate = shift_cmip6(
                "EC-Earth3",
                "ssp585",
                frequency = "day",
                table = "day"
            ),
            periods = list(`2060s` = 2061:2062),
            transform = transform,
            reference = reference,
            calibration = observed,
            dir = tempfile("hourly-kqdm-invalid-output-"),
            store = tempfile("hourly-kqdm-invalid-store-"),
            control = shift_control(dry_run = TRUE)
        )@meta$children[[1L]],
        "requires CMIP frequencies"
    )
    expect_error(
        shift_epw_future(
            sites = shift_site(epw = get_cache_epw()),
            climate = climate,
            periods = list(`2060s` = 2061L),
            transform = transform,
            reference = reference,
            calibration = observed,
            dir = tempfile("hourly-kqdm-one-year-output-"),
            store = tempfile("hourly-kqdm-one-year-store-"),
            control = shift_control(dry_run = TRUE)
        )@meta$children[[1L]],
        "requires at least two weather years"
    )
})

test_that("hourly frequency diagnostics validate only declared model variables", {
    recipe <- epw_morph_recipe("hourly_kernel_qdm")
    diagnostic <- morpher__frequency_diagnostic(
        recipe,
        frequency = c("3hrPt", "3hr", "hour"),
        variable_id = c("tas", "rsds", "observed_tas"),
        stage = "climate_summary"
    )
    invalid <- morpher__frequency_diagnostic(
        recipe,
        frequency = c("3hrPt", "3hrPt"),
        variable_id = c("tas", "rsds"),
        stage = "climate_summary"
    )

    expect_identical(nrow(diagnostic), 0L)
    expect_identical(invalid$code[[1L]], "unsupported_climate_frequency")
})

# Share the immutable base hourly/3-hourly role tables across the two 2-year
# integration tests; each caller receives independent data.table copies.
# hourly_kqdm_test__base_inputs {{{
hourly_kqdm_test__base_inputs <- local({
    cached <- NULL
    function() {
        if (is.null(cached)) {
            cached <<- list(
                observed = hourly_kqdm_test__role(2001L, "observed", "noleap"),
                historical = hourly_kqdm_test__model_role(
                    1991L,
                    "historical",
                    "360_day"
                ),
                future = hourly_kqdm_test__model_role(
                    2061:2062,
                    "future",
                    "360_day"
                )
            )
        }
        list(
            observed = data.table::copy(cached$observed),
            historical = data.table::copy(cached$historical),
            future = data.table::copy(cached$future),
            epw = if (exists("get_cached_epw", mode = "function")) {
                get_cached_epw()
            } else {
                epw_file_read(get_cache_epw())
            }
        )
    }
})
# }}}

test_that("hourly kernel QDM produces two physically closed EPW years", {
    skip_on_cran()
    inputs <- hourly_kqdm_test__base_inputs()
    recipe <- epw_morph_recipe(
        "hourly_kernel_qdm",
        options = list(
            signal_overrides = hourly_kqdm_test__overrides()
        )
    )
    context <- morpher__context(
        epw = inputs$epw,
        climate = inputs$future,
        reference_climate = inputs$historical,
        observed_reference = inputs$observed,
        recipe = recipe,
        by = "site_id"
    )
    result <- suppressWarnings(morpher__run_context(context))

    expect_identical(result@backend, "hourly_kernel_qdm")
    expect_identical(result@output_type, "multi_year")
    expect_identical(
        vapply(
            result@members,
            function(member) member@weather_year,
            integer(1L)
        ),
        2061:2062
    )
    expect_true(all(vapply(
        result@members,
        function(member) nrow(member@data) == 8760L,
        logical(1L)
    )))
    expect_true(all(
        result@diagnostics$physical_policy == "absolute_model_fields"
    ))
    expect_true(all(
        result@diagnostics$wind_direction_policy == "supplied_wind_direction"
    ))
    expect_identical(
        result@parts$component_pipeline$component,
        unname(unlist(hourly_kqdm__pipeline()@components))
    )
    # The complete output must retain signal products and expose canonical
    # runtime rows to store persistence, without expanding yearly JSON records.
    signal <- result@parts$signal
    expect_length(signal$groups, 6L)
    expect_true(all(vapply(
        signal$groups,
        function(group) {
            nrow(group$data) == nrow(group$provenance$mapping$rows) &&
                length(group$provenance$mapping$distributions) == 12L
        },
        logical(1L)
    )))
    runtime <- morpher__result_diagnostics(result)
    expect_named(runtime, morpher__diagnostic_columns())
    expect_equal(morpher__bind_diagnostics(runtime), runtime)
    expect_true(all(
        nchar(vapply(
            sequence__records(result),
            function(member) {
                as.character(morpher__json(member$provenance))
            },
            character(1L)
        )) <
            100000L
    ))
    expect_true(all(vapply(
        result@members,
        function(member) {
            weather <- member@data
            all(
                weather$dew_point_temperature <= weather$dry_bulb_temperature
            ) &&
                all(weather$relative_humidity >= 0) &&
                all(weather$relative_humidity <= 100) &&
                all(weather$wind_speed >= 0) &&
                all(weather$wind_direction >= 0) &&
                all(weather$wind_direction < 360)
        },
        logical(1L)
    )))
    expect_true(all(vapply(
        result@members,
        function(member) {
            "wind_direction" %in% member@provenance$constructed_fields
        },
        logical(1L)
    )))
})

test_that("longwave extension runs through reconstruction, QDM and EPW output", {
    skip_on_cran()
    inputs <- hourly_kqdm_test__base_inputs()
    observed <- inputs$observed
    longwave <- data.table::copy(observed[variable_id == "tas"])
    longwave[, `:=`(
        variable_id = "rlds",
        units = "W m-2",
        value = 330 + value / 10
    )]
    observed <- data.table::rbindlist(list(observed, longwave), fill = TRUE)
    add_longwave <- function(data) {
        longwave <- data.table::copy(data[variable_id == "rsds"])
        longwave[, `:=`(variable_id = "rlds", value = 330 + value / 100)]
        data.table::rbindlist(list(data, longwave), fill = TRUE)
    }
    historical <- add_longwave(inputs$historical)
    future <- add_longwave(inputs$future)
    overrides <- c(
        hourly_kqdm_test__overrides(),
        list(rlds = list(grid_points = 128L, min_samples = 3L))
    )
    recipe <- epw_morph_recipe(
        "hourly_kernel_qdm",
        options = list(
            include_longwave = TRUE,
            signal_overrides = overrides
        )
    )
    context <- morpher__context(
        epw = inputs$epw,
        climate = future,
        reference_climate = historical,
        observed_reference = observed,
        recipe = recipe,
        by = "site_id"
    )
    result <- suppressWarnings(morpher__run_context(context))
    expect_length(result@members, 2L)
    member <- result@members[[1L]]
    expect_true(
        "horizontal_infrared_radiation_intensity_from_sky" %in%
            member@provenance$constructed_fields
    )
    expect_true(all(
        member@data$horizontal_infrared_radiation_intensity_from_sky > 0
    ))
    expect_gt(
        stats::sd(member@data$horizontal_infrared_radiation_intensity_from_sky),
        0
    )
    diagnostics <- result@parts$component_pipeline
    expect_true(nrow(diagnostics) > 0)
})

test_that("local clock shifting crosses native year boundaries without wrapping data", {
    data <- hourly_kqdm_test__series("tas", 2001L, "historical", "360_day")
    input <- weather__new_input(
        "model_historical",
        data,
        representation = "series",
        variables = "tas",
        frequencies = "hour",
        calendars = "360_day"
    )
    shifted <- weather_interp__local_piece(
        list(input = input, provenance = list()),
        8
    )$input@source
    expect_equal(shifted$value, data$value)
    expect_equal(
        as.numeric(shifted$time - data$time, units = "hours"),
        rep(8, nrow(data))
    )
    expect_equal(shifted$cf_year[nrow(shifted)], 2002L)
    expect_equal(shifted$cf_second_of_day[1], 8 * 3600)
})

# Raw model and observed sources have distinct humidity, wind and time contracts.
test_that("hourly preflight validates each source role before derivation", {
    recipe <- epw_morph_recipe("hourly_kernel_qdm")
    model <- c("tas", "ps", "huss", "uas", "vas", "rsds", "rsdsdiff")
    observed <- c("tas", "ps", "hurs", "sfcWind", "rsds", "rsdsdiff")
    expect_setequal(morpher__preflight_variables(recipe, "model_future"), model)
    expect_setequal(
        morpher__preflight_variables(recipe, "model_historical"),
        model
    )
    expect_setequal(
        morpher__preflight_variables(recipe, "observed_reference"),
        observed
    )
    expect_setequal(epw_morph_variables(recipe), observed)
    frequencies <- data.table::fifelse(
        model %in% c("rsds", "rsdsdiff"),
        "3hr",
        "3hrPt"
    )
    expect_equal(
        nrow(morpher__frequency_diagnostic(
            recipe,
            frequencies,
            variable_id = model,
            stage = "extraction"
        )),
        0L
    )
    expect_equal(
        nrow(morpher__frequency_diagnostic(
            recipe,
            rep("hour", 6L),
            variable_id = observed,
            stage = "extraction",
            input_role = "observed_reference"
        )),
        0L
    )
    bad <- morpher__frequency_diagnostic(
        recipe,
        rep("day", 6L),
        variable_id = observed,
        stage = "extraction",
        input_role = "observed_reference"
    )
    expect_identical(bad$severity, "error")
    expect_identical(bad$code, "unsupported_climate_frequency")
    bad <- morpher__frequency_diagnostic(
        recipe,
        rep("hour", 7L),
        variable_id = model,
        stage = "extraction"
    )
    expect_identical(bad$severity, "error")
})

# Boundary samples supply interpolation support without adding full extra years.
test_that("hourly period selection retains bounded native-calendar padding", {
    source <- data.table::data.table(
        year = c(2059L, 2060L, 2060L, 2061L, 2062L, 2062L),
        cf_day_of_year = c(360L, 358L, 360L, 180L, 1L, 3L),
        cf_year_days = 360L,
        value = seq_len(6L)
    )
    periods <- data.table::data.table(
        period = c("first", "second"),
        year = c(2061L, 2062L)
    )
    result <- morpher__period_climate(source, periods, TRUE)
    expect_identical(result$value[result$period == "first"], c(3L, 4L, 5L))
    expect_identical(result$value[result$period == "second"], c(5L, 6L))
    expect_false("period" %in% names(source))
    ordinary <- morpher__period_climate(source, periods)
    expect_identical(ordinary$value, c(4L, 5L, 6L))
})

# Build a resolved_execution$transforms lock stub for one WeatherTransformSpec.
# hourly_kqdm_test__lock_transform_entry {{{
hourly_kqdm_test__lock_transform_entry <- function(tr, spec_item) {
    rec_resolved <- recipe__resolve(tr@recipe)
    list(
        name = tr@recipe,
        backend = rec_resolved$spec@backend,
        profile = rec_resolved$profile,
        recipe_version = as.character(rec_resolved$spec@version),
        options = spec_item$options,
        methods = NULL,
        stochastic_seeds = NULL,
        config_hash = repro__canonical_sha256(spec_item$options)
    )
}
# }}}

# Build realistic diurnal solar radiation inputs (~50% nighttime zeros, low
# sunrise irradiance in future vs higher twilight threshold in historical)
# so lower_reflection succeeds while unbounded Gaussian KDE leaks below zero.
# hourly_kqdm_test__diurnal_inputs {{{
hourly_kqdm_test__diurnal_inputs <- function() {
    inputs <- hourly_kqdm_test__base_inputs()
    obs <- data.table::copy(inputs$observed)
    obs_rad <- obs[["variable_id"]] %in% c("rsds", "rsdsdiff")
    obs_hour <- obs[["cf_second_of_day"]][obs_rad] / 3600
    obs_daylight <- pmax(0, sin(pi * (obs_hour - 6) / 12) - 0.04)
    obs_season <- 1 + 0.15 * sin(2 * pi * obs[["annual_phase"]][obs_rad])
    obs_scale <- data.table::fifelse(
        obs[["variable_id"]][obs_rad] == "rsds",
        470,
        125
    )
    data.table::set(
        obs,
        i = which(obs_rad),
        j = "value",
        value = obs_scale * obs_daylight * obs_season
    )

    hist <- data.table::copy(inputs$historical)
    hist_rsds <- hist[["variable_id"]] == "rsds"
    hist_dhi <- hist[["variable_id"]] == "rsdsdiff"
    rsds_vals <- hist[["value"]][hist_rsds]
    rsds_vals[rsds_vals < 220] <- 0
    dhi_vals <- hist[["value"]][hist_dhi]
    dhi_vals[dhi_vals < 60] <- 0
    data.table::set(hist, i = which(hist_rsds), j = "value", value = rsds_vals)
    data.table::set(hist, i = which(hist_dhi), j = "value", value = dhi_vals)

    fut <- data.table::copy(inputs$future)
    fut_dawn_rsds <- which(
        fut[["variable_id"]] == "rsds" & fut[["cf_second_of_day"]] == 27000
    )
    fut_dawn_dhi <- which(
        fut[["variable_id"]] == "rsdsdiff" & fut[["cf_second_of_day"]] == 27000
    )
    data.table::set(fut, i = fut_dawn_rsds, j = "value", value = 8)
    data.table::set(fut, i = fut_dawn_dhi, j = "value", value = 5)
    list(epw = inputs$epw, observed = obs, historical = hist, future = fut)
}
# }}}

# Seed an isolated EsgStore with persisted Parquet extractions for future,
# historical, and observed hourly_kernel_qdm inputs to exercise public shift_*()
# entry points without remote network calls.
# hourly_kqdm_test__seed_store {{{
hourly_kqdm_test__seed_store <- function(store_path, inputs) {
    st <- EsgStore$new(store_path)
    on.exit(try(st$close(), silent = TRUE), add = TRUE)
    conn <- store__conn(st)
    now <- state__now_utc()

    seed_role <- function(dt, role_name) {
        vars <- unique(dt[["variable_id"]])
        plan_ids <- character(length(vars))
        for (idx in seq_along(vars)) {
            v <- vars[[idx]]
            sub <- data.table::copy(dt[dt[["variable_id"]] == v])
            exp_id <- unique(sub[["experiment_id"]])[[1L]]
            src_id <- unique(sub[["source_id"]])[[1L]]
            var_lbl <- unique(sub[["variant_label"]])[[1L]]
            grd_lbl <- unique(sub[["grid_label"]])[[1L]]
            freq <- unique(sub[["frequency"]])[[1L]]
            tbl_id <- unique(sub[["table_id"]])[[1L]]
            cal <- unique(sub[["cf_calendar"]])[[1L]]
            yr_min <- min(sub[["cf_year"]])
            yr_max <- max(sub[["cf_year"]])
            doc <- esgf_test__file_docs(
                path = sprintf("%s_%s.nc", role_name, v),
                variable_id = v,
                frequency = freq,
                table_id = tbl_id,
                datetime_start = sprintf("%04d-01-01T00:00:00Z", yr_min),
                datetime_end = sprintf("%04d-12-31T23:59:59Z", yr_max)
            )
            data.table::set(
                doc,
                j = "id",
                value = sprintf("kqdm-%s-%s|ds-1", role_name, v)
            )
            data.table::set(doc, j = "source_id", value = src_id)
            data.table::set(doc, j = "experiment_id", value = exp_id)
            data.table::set(doc, j = "variant_label", value = var_lbl)
            data.table::set(doc, j = "grid_label", value = grd_lbl)
            qid <- st$add_files(esgf_test__file_result(doc))
            fcat <- store_catalog__read_in(
                conn,
                "esg_query_file",
                "query_id",
                qid
            )
            fkey <- fcat[["file_key"]][[1L]]

            pid <- sprintf("plan_%s_%s", role_name, v)
            store__replace_rows(
                st,
                "extraction_plan",
                data.table::data.table(
                    plan_id = pid,
                    query_id = qid,
                    file_key = fkey,
                    site_id = "A",
                    variable_id = v,
                    lon = 103.98,
                    lat = 1.37,
                    method = "nearest",
                    time_start = min(sub[["time"]]),
                    time_stop = max(sub[["time"]]),
                    status = "done",
                    available_time_count = as.integer(nrow(sub)),
                    attempt_count = 1L,
                    last_error = NA_character_,
                    calendar = cal,
                    created_at = now,
                    updated_at = now
                ),
                "plan_id"
            )
            years_v <- sort(unique(as.integer(sub[["cf_year"]])))
            for (yr in years_v) {
                sub_yr <- data.table::copy(sub[sub[["cf_year"]] == yr])
                data.table::set(sub_yr, j = "period", value = NULL)
                data.table::set(sub_yr, j = "year", value = as.integer(yr))
                data.table::set(sub_yr, j = "plan_id", value = pid)
                data.table::set(sub_yr, j = "file_key", value = fkey)
                rel_out <- file.path(
                    "extracts",
                    sprintf("%s_%s_%04d.parquet", role_name, v, yr)
                )
                abs_out <- file.path(store_path, rel_out)
                store_catalog__write_parquet(
                    sub_yr,
                    abs_out,
                    conn = conn,
                    overwrite = TRUE
                )
                store__replace_rows(
                    st,
                    "extraction_result",
                    data.table::data.table(
                        result_id = sprintf("res_%s_%s_%04d", role_name, v, yr),
                        plan_id = pid,
                        file_key = fkey,
                        query_id = qid,
                        artifact_id = sprintf(
                            "art_%s_%s_%04d",
                            role_name,
                            v,
                            yr
                        ),
                        output_path = rel_out,
                        year = as.integer(yr),
                        row_count = as.integer(nrow(sub_yr)),
                        unique_time_count = as.integer(length(unique(sub_yr[[
                            "time"
                        ]]))),
                        time_min = min(sub_yr[["time"]]),
                        time_max = max(sub_yr[["time"]]),
                        lon_actual = 103.98,
                        lat_actual = 1.37,
                        completed_at = now
                    ),
                    "result_id"
                )
            }
            plan_ids[[idx]] <- pid
        }
        plan_ids
    }

    list(
        future_ids = seed_role(inputs$future, "future"),
        historical_ids = seed_role(inputs$historical, "historical"),
        observed_ids = seed_role(inputs$observed, "observed")
    )
}
# }}}

test_that("hourly_transform kernel_qdm configures support_policy defaults, overrides, product_id, and Spec/Lock replay round-trip", {
    tr_default <- hourly_transform("kernel_qdm")
    expect_identical(
        tr_default@options$signal_overrides$tas$support_policy,
        "unbounded"
    )
    for (v in c("ps", "hurs", "sfcWind", "rsds", "rsdsdiff")) {
        expect_identical(
            tr_default@options$signal_overrides[[v]]$support_policy,
            "lower_reflection",
            info = v
        )
    }

    # Top-level shorthand applies across active variables, including rlds when enabled.
    tr_unbounded <- hourly_transform(
        "kernel_qdm",
        support_policy = "unbounded",
        include_longwave = TRUE
    )
    for (v in c("tas", "ps", "hurs", "sfcWind", "rsds", "rsdsdiff", "rlds")) {
        expect_identical(
            tr_unbounded@options$signal_overrides[[v]]$support_policy,
            "unbounded",
            info = v
        )
    }

    # Per-variable override takes precedence over top-level shorthand.
    tr_mixed <- hourly_transform(
        "kernel_qdm",
        support_policy = "unbounded",
        rsds = list(support_policy = "lower_reflection"),
        rsdsdiff = list(support_policy = "lower_reflection")
    )
    expect_identical(
        tr_mixed@options$signal_overrides$rsds$support_policy,
        "lower_reflection"
    )
    expect_identical(
        tr_mixed@options$signal_overrides$rsdsdiff$support_policy,
        "lower_reflection"
    )
    expect_identical(
        tr_mixed@options$signal_overrides$sfcWind$support_policy,
        "unbounded"
    )

    expect_error(
        hourly_transform("kernel_qdm", support_policy = "bad_policy"),
        "support_policy"
    )

    # Distinct support_policy values yield distinct product IDs and round-trip
    # cleanly through transform__spec_value / transform__from_spec.
    tr_unb_6 <- hourly_transform("kernel_qdm", support_policy = "unbounded")
    pid_identity <- list(
        site_id = "A",
        source_id = "EC-Earth3",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        grid_label = "gr",
        period = "2060s",
        period_years = 2061:2062,
        weather_year = 2061L,
        output_type = "multi_year"
    )
    expect_false(identical(
        product_id__future_epw(
            pid_identity,
            transform = product_id__resolve_transform_identity(
                transform__recipe(tr_default)
            )
        ),
        product_id__future_epw(
            pid_identity,
            transform = product_id__resolve_transform_identity(
                transform__recipe(tr_unb_6)
            )
        )
    ))
    for (tr in list(tr_default, tr_unb_6, tr_mixed)) {
        rebuilt_tr <- transform__from_spec(transform__spec_value(tr))
        expect_identical(rebuilt_tr@options, tr@options)
    }

    # Draft 2020-12 Spec export validates against spec.schema.json and preserves
    # support_policy across JSON serialization and strict/upgrade replay.
    spec_dir <- withr::local_tempdir("hourly-kqdm-spec-")
    reference <- shift_reference(years = 1995:2014)
    observed <- shift_reference(
        plan_id = "observed-hourly-plan",
        periods = epw_morph_periods(observed = 1995:2014),
        role = "observed_reference"
    )
    climate <- shift_cmip6(
        "EC-Earth3",
        "ssp585",
        member = "r1i1p1f1",
        grid = "gr",
        frequency = HOURLY_KQDM_MODEL_FREQUENCIES
    )
    periods <- epw_morph_periods(`2060s` = 2061:2062)
    spec_items <- vector("list", 2L)
    for (idx in seq_len(2L)) {
        tr_i <- list(tr_default, tr_unb_6)[[idx]]
        plan_i <- shift_spec__plan(
            request = shift_spec__request_from_cmip6(climate, periods, tr_i),
            site = shift_site(epw = get_cache_epw()),
            periods = periods,
            transform = tr_i,
            reference = reference,
            observed_reference = observed,
            store = file.path(spec_dir, paste0("store-", idx))
        )
        spec_path <- file.path(spec_dir, paste0("spec-", idx, ".json"))
        spec_obj <- shift_spec(plan_i, path = spec_path)
        expect_true(file.exists(spec_path))
        expect_no_error(
            schema__validate_spec(
                unclass(spec_obj),
                mode = "assert",
                name = "spec"
            )
        )
        parsed <- jsonlite::fromJSON(spec_path, simplifyVector = FALSE)
        spec_items[[idx]] <- parsed$transforms[[1L]]
    }
    expect_identical(
        spec_items[[1L]]$options$signal_overrides$rsds$support_policy,
        "lower_reflection"
    )
    expect_identical(
        spec_items[[2L]]$options$signal_overrides$rsds$support_policy,
        "unbounded"
    )

    for (pair in list(
        list(
            tr = tr_default,
            item = spec_items[[1L]],
            expected = "lower_reflection"
        ),
        list(tr = tr_unb_6, item = spec_items[[2L]], expected = "unbounded")
    )) {
        spec_stub <- list(transforms = list(pair$item))
        lock_stub <- list(
            resolved_execution = list(
                transforms = list(hourly_kqdm_test__lock_transform_entry(
                    pair$tr,
                    pair$item
                ))
            )
        )
        rebuilt_strict <- repro_replay__transforms_from_spec_lock(
            spec_stub,
            lock_stub,
            mode = "strict"
        )
        expect_identical(
            rebuilt_strict@options$signal_overrides$rsds$support_policy,
            pair$expected
        )
        rebuilt_upgrade <- repro_replay__transforms_from_spec_lock(
            spec_stub,
            lock_stub,
            mode = "upgrade"
        )
        expect_identical(
            rebuilt_upgrade@options$signal_overrides$rsds$support_policy,
            pair$expected
        )
    }

    # Upgrading a pre-existing Spec whose signal_overrides predate support_policy
    # fills the current bounded default cleanly.
    legacy_item <- spec_items[[1L]]
    for (v in names(legacy_item$options$signal_overrides)) {
        legacy_item$options$signal_overrides[[v]]$support_policy <- NULL
    }
    upgraded_legacy <- repro_replay__transforms_from_spec_lock(
        list(transforms = list(legacy_item)),
        lock = NULL,
        mode = "upgrade"
    )
    expect_identical(
        upgraded_legacy@options$signal_overrides$rsds$support_policy,
        "lower_reflection"
    )
    expect_identical(
        upgraded_legacy@options$signal_overrides$tas$support_policy,
        "unbounded"
    )
})

test_that("hourly kernel QDM handles realistic diurnal radiation with nighttime zeros in bounded mode and rejects strictly in unbounded mode", {
    skip_on_cran()
    diurnal <- hourly_kqdm_test__diurnal_inputs()
    obs <- diurnal$observed
    hist <- diurnal$historical
    fut <- diurnal$future
    inputs <- diurnal

    # 1. Default lower_reflection succeeds and produces QA-passing multi-year EPWs.
    tr_bounded <- do.call(
        hourly_transform,
        c(
            list(method = "kernel_qdm"),
            hourly_kqdm_test__overrides()
        )
    )
    ctx_bounded <- morpher__context(
        epw = inputs$epw,
        climate = fut,
        reference_climate = hist,
        observed_reference = obs,
        recipe = transform__recipe(tr_bounded),
        by = "site_id"
    )
    res_bounded <- suppressWarnings(morpher__run_context(ctx_bounded))
    expect_length(res_bounded@members, 2L)

    rsds_group <- Filter(
        function(g) identical(g$data$variable_id[[1L]], "rsds"),
        res_bounded@parts$signal$groups
    )[[1L]]
    expect_identical(
        rsds_group$provenance$diagnostics$implementation$support_policy,
        "lower_reflection"
    )
    expect_identical(
        rsds_group$provenance$diagnostics$implementation$boundary_reflections,
        list(observed = 12L, historical = 12L, future = 12L)
    )

    # Write and run readback + physical QA on materialized EPW output.
    out_dir <- withr::local_tempdir("hourly-kqdm-bounded-epw-")
    epw_path <- file.path(out_dir, "kqdm_bounded_2061.epw")
    epw_obj <- morph_writer__materialize_epw(
        epw_template = inputs$epw,
        hourly_dt = res_bounded@members[[1L]]@data
    )
    saved <- morph_writer__save_epw(
        epw_obj,
        output_path = epw_path,
        overwrite = TRUE,
        return_qa = TRUE
    )
    expect_true(file.exists(epw_path))
    expect_true(isTRUE(saved$qa$readback_verified))
    expect_identical(saved$qa$qa_status, "ok")
    expect_identical(as.integer(saved$qa$summary$physical_anomaly_total), 0L)

    # Lock containing bounded kernel_qdm transform options and the written EPW
    # validates against lock.schema.json and passes offline shift_verify().
    tr_spec_item <- repro_future__transform_to_spec(tr_bounded)
    kqdm_lock <- repro_test__lock(
        "future_epw",
        outputs = list(repro_test__output_for_file(
            path = epw_path,
            path_hint = basename(epw_path),
            product_id = product_id__future_epw(
                list(
                    site_id = "A",
                    source_id = "example-model",
                    experiment_id = "ssp585",
                    variant_label = "r1i1p1f1",
                    grid_label = "gn",
                    period = "2060s",
                    period_years = 2061:2062,
                    weather_year = 2061L,
                    output_type = "multi_year"
                ),
                transform = product_id__resolve_transform_identity(
                    transform__recipe(tr_bounded)
                )
            ),
            pipeline = "future_epw",
            site_id = "A"
        ))
    )
    kqdm_lock$resolved_execution$transforms <- list(
        hourly_kqdm_test__lock_transform_entry(tr_bounded, tr_spec_item)
    )
    lock_path <- file.path(out_dir, "lock.json")
    repro_test__write_lock(kqdm_lock, lock_path)
    parsed_lock <- jsonlite::fromJSON(lock_path, simplifyVector = FALSE)
    expect_true(schema__validate_lock(parsed_lock, mode = "test"))
    expect_identical(
        parsed_lock$resolved_execution$transforms[[
            1L
        ]]$options$signal_overrides$rsds$support_policy,
        "lower_reflection"
    )
    verified <- shift_verify(lock_path)
    expect_true(isTRUE(attr(verified, "all_valid")))
    expect_true(all(verified$status == "ok"))
    weather <- res_bounded@members[[1L]]@data
    expect_true(all(weather$global_horizontal_radiation >= 0))
    expect_true(all(weather$diffuse_horizontal_radiation >= 0))
    expect_true(all(weather$direct_normal_radiation >= 0))
    expect_gt(mean(weather$global_horizontal_radiation == 0), 0.35)

    # 2. Explicit support_policy = "unbounded" preserves strict zero-denominator
    #    rejection on the exact same diurnal radiation inputs.
    tr_unbounded <- do.call(
        hourly_transform,
        c(
            list(method = "kernel_qdm", support_policy = "unbounded"),
            hourly_kqdm_test__overrides()
        )
    )
    ctx_unbounded <- morpher__context(
        epw = inputs$epw,
        climate = fut,
        reference_climate = hist,
        observed_reference = obs,
        recipe = transform__recipe(tr_unbounded),
        by = "site_id"
    )
    expect_error(
        suppressWarnings(morpher__run_context(ctx_unbounded)),
        "positive future value\\(s\\) with a non-positive or near-zero historical-model quantile"
    )
})

test_that("hourly kernel QDM product_id stays identical across Spec/Lock JSON round-trip", {
    tr <- hourly_transform("kernel_qdm")
    spec_item <- repro_future__transform_to_spec(tr)
    spec_obj <- list(
        schema_version = "1.0.0",
        pipeline = "future_epw",
        transforms = list(spec_item)
    )
    lock_obj <- list(
        schema_version = "1.0.0",
        pipeline = "future_epw",
        resolved_execution = list(
            transforms = list(hourly_kqdm_test__lock_transform_entry(
                tr,
                spec_item
            ))
        )
    )

    tmp_dir <- withr::local_tempdir("kqdm-pid-rt-")
    spec_path <- file.path(tmp_dir, "spec.json")
    lock_path <- file.path(tmp_dir, "lock.json")
    repro__write_json_atomic(spec_obj, spec_path, overwrite = TRUE)
    repro__write_json_atomic(lock_obj, lock_path, overwrite = TRUE)
    spec_rt <- jsonlite::fromJSON(spec_path, simplifyVector = FALSE)
    lock_rt <- jsonlite::fromJSON(lock_path, simplifyVector = FALSE)

    dims <- list(
        site_id = "Singapore",
        source_id = "MRI-ESM2-0",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        grid_label = "gn",
        period = "2050s",
        period_years = 2041:2060,
        weather_year = 2041L,
        output_type = "multi_year"
    )
    pid_orig <- product_id__future_epw(
        dims,
        transform = product_id__resolve_transform_identity(
            transform__recipe(tr)
        )
    )
    for (mode in c("strict", "upgrade")) {
        rebuilt <- repro_replay__transforms_from_spec_lock(
            spec_rt,
            lock_rt,
            mode = mode
        )
        pid_rt <- product_id__future_epw(
            dims,
            transform = product_id__resolve_transform_identity(
                transform__recipe(rebuilt)
            )
        )
        expect_identical(pid_rt, pid_orig)
    }
})

test_that("hourly kernel QDM public shift_morph/shift_write/shift_inspect/shift_outputs seam persists reflection diagnostics, records unbounded rejection, and preserves cross-entrypoint product_id parity", {
    skip_on_cran()
    diurnal <- hourly_kqdm_test__diurnal_inputs()
    root <- withr::local_tempdir("kqdm-public-seam-")
    store_path <- file.path(root, "store")
    export_dir <- file.path(root, "export")
    epw_path <- get_cache_epw()
    seeded <- hourly_kqdm_test__seed_store(store_path, diurnal)

    site <- shift_site(
        id = "A",
        lon = 103.98,
        lat = 1.37,
        label = "A",
        epw = epw_path
    )
    fut_periods <- epw_morph_periods(`2060s` = 2061:2062)
    hist_periods <- epw_morph_periods(historical = 1991L)
    obs_periods <- epw_morph_periods(observed = 2001L)
    climate <- shift_stage__new(
        ShiftClimate,
        "extracted",
        store_path = store_path,
        ids = list(plan_id = seeded$future_ids),
        meta = list(
            site = site,
            periods = fut_periods,
            extraction_method = "nearest"
        )
    )
    ref_arg <- shift_reference(
        plan_id = seeded$historical_ids,
        periods = hist_periods
    )
    cal_arg <- shift_reference(
        plan_id = seeded$observed_ids,
        periods = obs_periods,
        role = "observed_reference"
    )

    # 1. Public bounded run: shift_morph -> shift_write -> shift_check ->
    #    shift_inspect -> shift_outputs cross-entrypoint product_id parity.
    tr_bounded <- do.call(
        hourly_transform,
        c(list(method = "kernel_qdm"), hourly_kqdm_test__overrides())
    )
    morphed <- suppressWarnings(shift_morph(
        climate,
        baseline = site,
        transform = tr_bounded,
        reference = ref_arg,
        calibration = cal_arg,
        strict = TRUE,
        ui = shift_ui("none")
    ))
    epws <- shift_write(
        morphed,
        dir = "outputs/kqdm-bounded",
        export_dir = export_dir,
        overwrite = TRUE,
        ui = shift_ui("none")
    )
    expect_no_error(shift_check(epws, strict = TRUE))

    diag_morphed <- shift_inspect(morphed, "diagnostics", refresh = FALSE)
    refl_rows <- diag_morphed[
        diag_morphed$code == "signal_kde_boundary_reflection",
    ]
    expect_gte(nrow(refl_rows), 2L)
    expect_true(all(c("rsds", "rsdsdiff") %in% refl_rows$variable_id))
    expect_true(all(refl_rows$severity == "info"))

    # Re-opening the persisted morph ShiftRun from DuckDB exposes the exact same
    # boundary-reflection diagnostics without keeping the in-memory object.
    morph_run <- shift_get(morphed@ids$run_id, store = store_path)
    diag_persisted <- shift_inspect(morph_run, "diagnostics", refresh = FALSE)
    expect_true(all(
        c("rsds", "rsdsdiff") %in%
            diag_persisted[
                diag_persisted$code == "signal_kde_boundary_reflection",
            ]$variable_id
    ))

    # Cross-entrypoint product_id parity: ShiftOutputs (store-backed),
    # ShiftRun (re-opened with task = "future_epw"), standalone ShiftOutputs
    # reading DuckDB epw_morph_plan.recipe_json, and Spec/Lock replay round-trip.
    out_from_epws <- shift_outputs(epws, refresh = FALSE)
    expect_identical(nrow(out_from_epws), 2L)
    expect_true(all(out_from_epws$readback_verified))
    expect_true(all(out_from_epws$qa_status == "ok"))

    st_run <- EsgStore$new(store_path, create = FALSE)
    on.exit(try(st_run$close(), silent = TRUE), add = TRUE)
    ddb_exec(
        store__conn(st_run),
        sprintf(
            "UPDATE shift_run SET task = 'future_epw', morph_id = %s WHERE run_id = %s",
            ddb_literal(store__conn(st_run), epws@ids$morph_id),
            ddb_literal(store__conn(st_run), epws@ids$run_id)
        )
    )
    st_run$close()
    run_reopened <- shift_get(epws@ids$run_id, store = store_path)
    out_from_run <- shift_outputs(run_reopened, refresh = FALSE)
    expect_identical(nrow(out_from_run), 2L)
    expect_identical(out_from_run$product_id, out_from_epws$product_id)

    # Standalone ShiftOutputs reading DuckDB epw_morph_plan.recipe_json
    # (serialized via morpher__json(..., digits = NA)) without shift_run row.
    standalone_store <- file.path(root, "store-standalone")
    dir.create(standalone_store, recursive = TRUE)
    expect_true(all(file.copy(
        list.files(store_path, full.names = TRUE),
        standalone_store,
        recursive = TRUE
    )))
    st_s <- EsgStore$new(standalone_store, create = FALSE)
    on.exit(try(st_s$close(), silent = TRUE), add = TRUE)
    ddb_exec(store__conn(st_s), "DELETE FROM shift_run")
    st_s$close()
    standalone_stage <- shift_stage__new(
        ShiftOutputs,
        "outputs",
        store_path = standalone_store,
        ids = list(morph_id = epws@ids$morph_id),
        meta = list(format = "epw", outputs = data.table::data.table())
    )
    out_from_standalone <- shift_outputs(standalone_stage, refresh = FALSE)
    expect_identical(out_from_run$product_id, out_from_standalone$product_id)

    # Spec/Lock JSON round-trip product_id parity on the exact same outputs.
    spec_item <- repro_future__transform_to_spec(tr_bounded)
    spec_rt_path <- file.path(root, "spec-rt.json")
    lock_rt_path <- file.path(root, "lock-rt.json")
    repro__write_json_atomic(
        list(
            schema_version = "1.0.0",
            pipeline = "future_epw",
            transforms = list(spec_item)
        ),
        spec_rt_path,
        overwrite = TRUE
    )
    repro__write_json_atomic(
        list(
            schema_version = "1.0.0",
            pipeline = "future_epw",
            resolved_execution = list(
                transforms = list(hourly_kqdm_test__lock_transform_entry(
                    tr_bounded,
                    spec_item
                ))
            )
        ),
        lock_rt_path,
        overwrite = TRUE
    )
    spec_rt <- jsonlite::fromJSON(spec_rt_path, simplifyVector = FALSE)
    lock_rt <- jsonlite::fromJSON(lock_rt_path, simplifyVector = FALSE)
    pid_dims <- list(
        site_id = "A",
        source_id = "example-model",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        grid_label = "gn",
        period = "2060s",
        period_years = 2061:2062,
        weather_year = 2061L,
        output_type = "multi_year"
    )
    pid_direct <- product_id__future_epw(
        pid_dims,
        transform = product_id__resolve_transform_identity(
            transform__recipe(tr_bounded)
        )
    )
    for (mode in c("strict", "upgrade")) {
        rebuilt_tr <- repro_replay__transforms_from_spec_lock(
            spec_rt,
            lock_rt,
            mode = mode
        )
        expect_identical(
            product_id__future_epw(
                pid_dims,
                transform = product_id__resolve_transform_identity(
                    transform__recipe(rebuilt_tr)
                )
            ),
            pid_direct
        )
    }

    # 2. Public unbounded run: strict zero-denominator rejection fires loudly
    #    and persists the failure reason in shift_inspect(..., "diagnostics").
    tr_unbounded <- do.call(
        hourly_transform,
        c(
            list(method = "kernel_qdm", support_policy = "unbounded"),
            hourly_kqdm_test__overrides()
        )
    )
    expect_error(
        suppressWarnings(shift_morph(
            climate,
            baseline = site,
            transform = tr_unbounded,
            reference = ref_arg,
            calibration = cal_arg,
            strict = TRUE,
            ui = shift_ui("none")
        )),
        "positive future value\\(s\\) with a non-positive or near-zero historical-model quantile"
    )
    hist_tbl <- shift_history(store = store_path)
    failed_runs <- hist_tbl[hist_tbl$status == "failed", ]
    expect_gte(nrow(failed_runs), 1L)
    failed_run <- shift_get(failed_runs$id[[1L]], store = store_path)
    failed_diag <- shift_inspect(failed_run, "diagnostics", refresh = FALSE)
    expect_true(any(
        grepl(
            "non-positive or near-zero historical-model quantile",
            failed_diag$message,
            fixed = TRUE
        )
    ))
})

# vim: fdm=marker :
