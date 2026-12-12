# Build one Sobie-Curry backend context around the packaged EPW fixture.
# sobie_test__context {{{
sobie_test__context <- function(
    temperature_shift = 0,
    dtr_shift = 0,
    relative_humidity_ratio = 1,
    pressure_shift = 0,
    psl_offset = 1325,
    historical_days = 365L,
    future_days = 365L,
    variables = c("tas", "tasmin", "tasmax", "huss", "ps"),
    historical_variables = variables,
    omit_future = character(),
    policy = "paper_faithful",
    recipe_name = "sobie_curry_daily"
) {
    morph_test__context(
        climate = morph_test__daily_climate(
            2061:2063,
            period = "2060s",
            experiment = "ssp585",
            variables = variables,
            calendar_days = future_days,
            mean_shift = temperature_shift,
            base_temp = 12,
            seasonal_amp = 9,
            replicate_step = 0.4,
            dtr_base = 8,
            dtr_shift = dtr_shift,
            relative_humidity_ratio = relative_humidity_ratio,
            pressure_shift = pressure_shift,
            psl_offset = psl_offset,
            omit = omit_future,
            source_id = "TestModel",
            institution_id = "PCIC-test",
            lon = -123,
            lat = 49
        ),
        reference_climate = morph_test__daily_climate(
            2001:2003,
            period = "reference",
            experiment = "historical",
            variables = historical_variables,
            calendar_days = historical_days,
            base_temp = 12,
            seasonal_amp = 9,
            replicate_step = 0.4,
            dtr_base = 8,
            psl_offset = psl_offset,
            source_id = "TestModel",
            institution_id = "PCIC-test",
            lon = -123,
            lat = 49
        ),
        recipe = epw_morph_recipe(recipe_name, policy = policy)
    )
}
# }}}

test_that("Sobie-Curry recipe validates window options, policy, and version", {
    recipe <- epw_morph_recipe("sobie_curry_daily")
    expect_identical(recipe$options$window_days, 21L)
    expect_identical(
        epw_morph_recipe("sobie_curry_daily", policy = "harmonized")$policy,
        "harmonized"
    )
    expect_error(
        transform__validate_execution_inputs(daily_transform("sobie_curry")),
        "requires.*reference"
    )
    expect_error(
        epw_morph_recipe(
            "sobie_curry_daily",
            options = list(window_days = 20L)
        ),
        "must be odd"
    )
    expect_error(
        epw_morph_recipe("sobie_curry_daily", version = 1L),
        "requires definition version 2"
    )
})

test_that("Sobie-Curry zero climate change is an hourly identity", {
    context <- sobie_test__context()
    baseline_weather <- morph_test__baseline_weather(context)
    result <- morpher__run_context(context)

    expect_s3_class(result, "epw_morph_result")
    expect_identical(nrow(result$data), 8760L)
    expect_identical(nrow(result$factors), 365L)
    expect_equal(
        result$data$dry_bulb_temperature,
        baseline_weather$dry_bulb_temperature,
        tolerance = 1e-10
    )
    expect_equal(
        result$data$dew_point_temperature,
        baseline_weather$dew_point_temperature,
        tolerance = 1e-10
    )
    expect_equal(
        result$data$relative_humidity,
        baseline_weather$relative_humidity,
        tolerance = 1e-10
    )
    expect_equal(
        result$data$atmospheric_pressure,
        baseline_weather$atmospheric_pressure,
        tolerance = 1e-10
    )
    expect_equal(
        result$factors$dew_point_sd_relative_change,
        rep(0, 365L),
        tolerance = 1e-10
    )
    expect_identical(
        result$parts$settings$dew_point_sd_factor,
        "sigma_future / sigma_historical - 1"
    )
    expect_identical(nrow(result$diagnostics), 0L)
})

test_that("Sobie-Curry equations close daily means and temperature ranges", {
    context <- sobie_test__context(
        temperature_shift = 2,
        dtr_shift = 1.5,
        relative_humidity_ratio = 0.9,
        pressure_shift = 125
    )
    baseline_weather <- morph_test__baseline_weather(context)
    result <- morpher__run_context(context)
    factors <- result$factors
    weather <- result$data

    expect_equal(
        factors$temperature_mean_delta,
        rep(2, 365L),
        tolerance = 1e-10
    )
    expect_equal(
        factors$temperature_dtr_delta,
        rep(1.5, 365L),
        tolerance = 1e-10
    )
    expect_equal(
        factors$relative_humidity_ratio,
        rep(0.9, 365L),
        tolerance = 1e-10
    )
    expect_equal(factors$pressure_delta, rep(125, 365L), tolerance = 1e-10)
    expect_lt(max(abs(factors$temperature_mean_closure_error)), 1e-9)
    expect_lt(max(abs(factors$temperature_dtr_closure_error)), 1e-9)
    expect_lt(max(abs(factors$dew_point_mean_closure_error)), 1e-9)
    expect_equal(
        weather$relative_humidity,
        baseline_weather$relative_humidity *
            weather$sobie_curry_relative_humidity_ratio,
        tolerance = 1e-10
    )
    expect_equal(
        weather$atmospheric_pressure,
        baseline_weather$atmospheric_pressure +
            weather$sobie_curry_pressure_delta,
        tolerance = 1e-10
    )
    expect_identical(weather$wind_speed, baseline_weather$wind_speed)
})

test_that("Sobie-Curry harmonized policy retains temperature and closes HUSS", {
    paper <- morpher__run_context(sobie_test__context(
        temperature_shift = 2,
        dtr_shift = 1.5,
        relative_humidity_ratio = 0.9,
        pressure_shift = 125
    ))
    harmonized <- morpher__run_context(sobie_test__context(
        temperature_shift = 2,
        dtr_shift = 1.5,
        relative_humidity_ratio = 0.9,
        pressure_shift = 125,
        policy = "harmonized"
    ))

    expect_equal(harmonized$factors, paper$factors, tolerance = 1e-12)
    expect_equal(
        harmonized$data$dry_bulb_temperature,
        paper$data$dry_bulb_temperature,
        tolerance = 1e-12
    )
    expect_equal(
        harmonized$data$atmospheric_pressure,
        paper$data$atmospheric_pressure,
        tolerance = 1e-12
    )
    expect_true(any(
        abs(
            harmonized$data$relative_humidity -
                paper$data$relative_humidity
        ) >
            1e-6
    ))
    expect_true(all(
        harmonized$data$relative_humidity >= 0 &
            harmonized$data$relative_humidity <= 100
    ))
    expect_true(all(
        harmonized$data$dew_point_temperature <=
            harmonized$data$dry_bulb_temperature
    ))

    closed_huss <- epwphys__huss_from_rh_si(
        harmonized$data$dry_bulb_temperature,
        harmonized$data$relative_humidity,
        harmonized$data$atmospheric_pressure
    )
    expect_equal(
        closed_huss,
        harmonized$data$sobie_curry_specific_humidity,
        tolerance = 1e-10
    )
    expect_equal(
        harmonized$data$sobie_curry_target_specific_humidity,
        harmonized$data$sobie_curry_baseline_specific_humidity +
            harmonized$data$sobie_curry_specific_humidity_delta,
        tolerance = 1e-12
    )
    expect_identical(
        harmonized$parts$settings$physical_policy,
        "specific_humidity_delta_closure"
    )
    expect_identical(
        paper$parts$settings$physical_policy,
        "independent_paper_transforms"
    )
})

test_that("Sobie-Curry harmonized closure reports both physical bounds", {
    hourly <- data.table::data.table(
        temperature_projected = c(0, 20),
        pressure_projected = c(100000, 100000),
        dry_bulb_temperature = c(20, 20),
        relative_humidity = c(90, 10),
        atmospheric_pressure = c(100000, 100000),
        specific_humidity_delta = c(0.02, -0.02)
    )
    target <- sobie__specific_humidity_target(hourly)
    humidity <- epwphys__close_specific_humidity(
        hourly$temperature_projected,
        hourly$pressure_projected,
        target$target_specific_humidity
    )

    expect_identical(
        humidity$status,
        c("saturation_clipped", "zero_clipped")
    )
    expect_equal(humidity$relative_humidity, c(100, 0), tolerance = 1e-8)
    expect_equal(humidity$dew_point_temperature[[1L]], 0, tolerance = 1e-8)
    expect_true(
        humidity$dew_point_temperature[[2L]] <=
            hourly$temperature_projected[[2L]]
    )
})

test_that("Sobie-Curry circular windows smooth and bridge CF calendars", {
    value <- numeric(365L)
    value[[100L]] <- 1
    smoothed <- sobie__smooth_factor(
        value,
        sobie__smoothing_windows(21L),
        "test_factor"
    )
    expect_equal(sum(smoothed > 0), 21L)
    expect_equal(
        smoothed[smoothed > 0],
        rep(1 / 21, 21L),
        tolerance = 1e-12
    )

    context <- sobie_test__context(historical_days = 360L, future_days = 366L)
    result <- morpher__run_context(context)
    expect_identical(nrow(result$factors), 365L)
    expect_true(all(is.finite(result$factors$temperature_mean_delta)))
    expect_true(all(is.finite(result$factors$dew_point_sd_relative_change)))
})

test_that("Sobie-Curry rejects incomplete daily thermodynamic inputs", {
    context <- sobie_test__context(omit_future = "huss")
    expect_error(
        morpher__run_context(context),
        "lacks variable alternative.*huss"
    )
})

test_that("Sobie-Curry exposes ordered (huss,ps), (hurs,ps), and (hurs,psl) contracts", {
    transform <- daily_transform("sobie_curry")
    vsets <- transform@required_inputs$model_future@variable_sets
    expect_identical(
        vsets,
        list(
            c("tas", "tasmin", "tasmax", "huss", "ps"),
            c("tas", "tasmin", "tasmax", "hurs", "ps"),
            c("tas", "tasmin", "tasmax", "hurs", "psl")
        )
    )

    reqs <- morpher__variable_requirements(epw_morph_recipe(
        "sobie_curry_daily"
    ))
    expect_true(
        length(morpher__requirement_match(
            c("tas", "tasmin", "tasmax", "huss", "ps"),
            reqs[["huss"]]
        )) >
            0L
    )
    expect_true(
        length(morpher__requirement_match(
            c("tas", "tasmin", "tasmax", "hurs", "psl"),
            reqs[["huss"]]
        )) >
            0L
    )
    expect_true(
        length(morpher__requirement_match(
            c("tas", "tasmin", "tasmax", "hurs", "psl"),
            reqs[["ps"]]
        )) >
            0L
    )
    # Pairing huss with psl (without ps or hurs) must fail requirement matching.
    expect_identical(
        morpher__requirement_match(
            c("tas", "tasmin", "tasmax", "huss", "psl"),
            reqs[["huss"]]
        ),
        character()
    )
})

test_that("Sobie-Curry native (hurs, ps) matches (huss, ps) across both policies", {
    for (pol in c("paper_faithful", "harmonized")) {
        ref <- morpher__run_context(sobie_test__context(
            temperature_shift = 2,
            dtr_shift = 1.5,
            relative_humidity_ratio = 0.9,
            pressure_shift = 125,
            variables = c("tas", "tasmin", "tasmax", "huss", "ps"),
            policy = pol
        ))
        alt <- morpher__run_context(sobie_test__context(
            temperature_shift = 2,
            dtr_shift = 1.5,
            relative_humidity_ratio = 0.9,
            pressure_shift = 125,
            variables = c("tas", "tasmin", "tasmax", "hurs", "ps"),
            policy = pol
        ))

        expect_equal(
            alt$data$dry_bulb_temperature,
            ref$data$dry_bulb_temperature,
            tolerance = 1e-10
        )
        expect_equal(
            alt$data$dew_point_temperature,
            ref$data$dew_point_temperature,
            tolerance = 1e-9
        )
        expect_equal(
            alt$data$relative_humidity,
            ref$data$relative_humidity,
            tolerance = 1e-9
        )
        expect_equal(
            alt$data$atmospheric_pressure,
            ref$data$atmospheric_pressure,
            tolerance = 1e-10
        )
        expect_identical(alt$parts$settings$humidity_source, "hurs")
        expect_identical(alt$parts$settings$pressure_source, "ps")
        expect_identical(
            alt$parts$settings$specific_humidity_source,
            "derived_from_hurs_ps"
        )
    }
})

test_that("Sobie-Curry (hurs, psl) matches paper-faithful outputs without elevation pressure bias", {
    # Large psl_offset simulates a high-altitude station (~15 kPa below sea level).
    paper_ps <- morpher__run_context(sobie_test__context(
        temperature_shift = 2,
        dtr_shift = 1.5,
        relative_humidity_ratio = 0.9,
        pressure_shift = 125,
        psl_offset = 15000,
        variables = c("tas", "tasmin", "tasmax", "huss", "ps"),
        policy = "paper_faithful"
    ))
    paper_psl <- morpher__run_context(sobie_test__context(
        temperature_shift = 2,
        dtr_shift = 1.5,
        relative_humidity_ratio = 0.9,
        pressure_shift = 125,
        psl_offset = 15000,
        variables = c("tas", "tasmin", "tasmax", "hurs", "psl"),
        policy = "paper_faithful"
    ))

    expect_equal(
        paper_psl$data$dry_bulb_temperature,
        paper_ps$data$dry_bulb_temperature,
        tolerance = 1e-10
    )
    expect_equal(
        paper_psl$data$dew_point_temperature,
        paper_ps$data$dew_point_temperature,
        tolerance = 1e-9
    )
    expect_equal(
        paper_psl$data$relative_humidity,
        paper_ps$data$relative_humidity,
        tolerance = 1e-9
    )
    expect_equal(
        paper_psl$data$atmospheric_pressure,
        paper_ps$data$atmospheric_pressure,
        tolerance = 1e-10
    )
    expect_identical(paper_psl$parts$settings$humidity_source, "hurs")
    expect_identical(paper_psl$parts$settings$pressure_source, "psl")
    expect_identical(
        paper_psl$parts$settings$specific_humidity_source,
        "derived_from_hurs_station_pressure"
    )

    # Zero climate change under (hurs, psl) remains an exact hourly identity.
    for (pol in c("paper_faithful", "harmonized")) {
        ctx_id <- sobie_test__context(
            variables = c("tas", "tasmin", "tasmax", "hurs", "psl"),
            psl_offset = 15000,
            policy = pol
        )
        base_w <- morph_test__baseline_weather(ctx_id)
        res_id <- morpher__run_context(ctx_id)
        expect_equal(
            res_id$data$dry_bulb_temperature,
            base_w$dry_bulb_temperature,
            tolerance = 1e-10
        )
        expect_equal(
            res_id$data$relative_humidity,
            base_w$relative_humidity,
            tolerance = 1e-8
        )
        expect_equal(
            res_id$data$atmospheric_pressure,
            base_w$atmospheric_pressure,
            tolerance = 1e-10
        )
        expect_identical(nrow(res_id$diagnostics), 0L)
    }
})

test_that("Sobie-Curry harmonized (hurs, psl) closes HUSS at station elevation and uses native huss when supplied", {
    ctx_psl <- sobie_test__context(
        temperature_shift = 2,
        dtr_shift = 1.5,
        relative_humidity_ratio = 0.9,
        pressure_shift = 125,
        psl_offset = 15000,
        variables = c("tas", "tasmin", "tasmax", "hurs", "psl"),
        policy = "harmonized"
    )
    res_psl <- morpher__run_context(ctx_psl)
    expect_true(all(
        res_psl$data$relative_humidity >= 0 &
            res_psl$data$relative_humidity <= 100
    ))
    expect_true(all(
        res_psl$data$dew_point_temperature <= res_psl$data$dry_bulb_temperature
    ))
    expect_identical(
        res_psl$parts$settings$specific_humidity_source,
        "derived_from_hurs_station_pressure"
    )

    # When daily huss is also present alongside (hurs, psl), harmonized uses it directly.
    ctx_with_huss <- sobie_test__context(
        temperature_shift = 2,
        dtr_shift = 1.5,
        relative_humidity_ratio = 0.9,
        pressure_shift = 125,
        psl_offset = 15000,
        variables = c("tas", "tasmin", "tasmax", "hurs", "psl", "huss"),
        policy = "harmonized"
    )
    res_with_huss <- morpher__run_context(ctx_with_huss)
    expect_identical(res_with_huss$parts$settings$humidity_source, "hurs")
    expect_identical(res_with_huss$parts$settings$pressure_source, "psl")
    expect_identical(
        res_with_huss$parts$settings$specific_humidity_source,
        "huss"
    )

    # When both (huss, ps) and (hurs, psl) exist, published (huss, ps) takes priority.
    ctx_all <- sobie_test__context(
        temperature_shift = 2,
        variables = c("tas", "tasmin", "tasmax", "huss", "hurs", "ps", "psl"),
        policy = "paper_faithful"
    )
    res_all <- morpher__run_context(ctx_all)
    expect_identical(res_all$parts$settings$humidity_source, "huss")
    expect_identical(res_all$parts$settings$pressure_source, "ps")
    expect_identical(res_all$parts$settings$specific_humidity_source, "huss")
})

test_that("Sobie-Curry rejects physically invalid (huss, psl) and mismatched future/historical pairs", {
    # (huss, psl) without hurs or ps is rejected at input validation and resolver.
    ctx_bad <- sobie_test__context(
        variables = c("tas", "tasmin", "tasmax", "huss", "psl")
    )
    expect_error(
        morpher__run_context(ctx_bad),
        "lacks variable alternative"
    )
    expect_error(
        sobie__resolve_inputs(
            weather__get_input(ctx_bad$inputs, "model_future")@source,
            weather__get_input(ctx_bad$inputs, "model_historical")@source
        ),
        "cannot pair daily.*huss.*psl"
    )

    # Future (hurs, psl) vs historical (huss, ps) shares no valid pair and must fail.
    ctx_asym <- sobie_test__context(
        variables = c("tas", "tasmin", "tasmax", "hurs", "psl"),
        historical_variables = c("tas", "tasmin", "tasmax", "huss", "ps")
    )
    expect_error(
        morpher__run_context(ctx_asym),
        "requires aligned daily tas, tasmin, tasmax paired with"
    )

    # Negative hurs and non-positive psl are rejected.
    ctx_neg <- sobie_test__context(
        variables = c("tas", "tasmin", "tasmax", "hurs", "psl")
    )
    fut_dt <- data.table::copy(
        weather__get_input(ctx_neg$inputs, "model_future")@source
    )
    fut_dt[variable_id == "hurs", value := -1]
    expect_error(
        sobie__climate(
            fut_dt,
            "future climate",
            input_spec = list(
                humidity_source = "hurs",
                pressure_source = "psl",
                required_variables = c(
                    "tas",
                    "tasmin",
                    "tasmax",
                    "hurs",
                    "psl"
                ),
                optional_huss = FALSE
            )
        ),
        "negative or non-finite daily.*hurs"
    )
})

# vim: fdm=marker :
