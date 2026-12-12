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
    hurs_psl_spec <- list(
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
    fut_dt <- data.table::copy(
        weather__get_input(ctx_neg$inputs, "model_future")@source
    )
    fut_dt[variable_id == "hurs", value := -1]
    expect_error(
        sobie__climate(fut_dt, "future climate", input_spec = hurs_psl_spec),
        "negative or non-finite daily.*hurs"
    )

    fut_psl0 <- data.table::copy(
        weather__get_input(ctx_neg$inputs, "model_future")@source
    )
    fut_psl0[variable_id == "psl", value := 0]
    expect_error(
        sobie__climate(fut_psl0, "future climate", input_spec = hurs_psl_spec),
        "non-positive or non-finite.*psl"
    )

    # Missing/non-positive baseline EPW pressure and non-positive derived
    # effective station pressure under (hurs, psl) are explicitly rejected.
    clim_ok <- sobie__climate(
        weather__get_input(ctx_neg$inputs, "model_future")@source,
        "future climate",
        input_spec = hurs_psl_spec
    )
    base_ok <- temperature__epw_template(
        weather__get_input(ctx_neg$inputs, "weather_template")@source
    )
    base_bad <- list(weather = data.table::copy(base_ok$weather))
    data.table::set(base_bad$weather, j = "atmospheric_pressure", value = 0)
    expect_error(
        sobie__populate_specific_humidity(
            clim_ok,
            clim_ok,
            base_bad,
            hurs_psl_spec
        ),
        "Baseline EPW must provide positive atmospheric pressure"
    )

    clim_drop <- data.table::copy(clim_ok)
    data.table::set(clim_drop, i = 1L, j = "pressure", value = 1)
    base_low <- list(weather = data.table::copy(base_ok$weather))
    data.table::set(
        base_low$weather,
        j = "atmospheric_pressure",
        value = 50000
    )
    expect_error(
        sobie__populate_specific_humidity(
            clim_drop,
            clim_ok,
            base_low,
            hurs_psl_spec
        ),
        "Effective station pressure.*must remain positive"
    )
})

test_that("Sobie-Curry falls back cleanly when optional huss under (hurs, psl) is unaligned", {
    ctx <- sobie_test__context(
        temperature_shift = 2,
        relative_humidity_ratio = 0.9,
        pressure_shift = 125,
        psl_offset = 15000,
        variables = c("tas", "tasmin", "tasmax", "hurs", "psl", "huss"),
        policy = "harmonized"
    )
    # Drop one day of future huss and shift another timestamp so optional huss
    # is unaligned with the required (hurs, psl) lattice.
    fut_src <- data.table::copy(
        weather__get_input(ctx$inputs, "model_future")@source
    )
    hist_src <- data.table::copy(
        weather__get_input(ctx$inputs, "model_historical")@source
    )
    huss_rows <- which(fut_src$variable_id == "huss")
    fut_src[huss_rows[[2L]], time := time + 3600]
    fut_src <- fut_src[-huss_rows[[1L]]]
    ctx_unaligned <- morph_test__context(
        climate = fut_src,
        reference_climate = hist_src,
        recipe = epw_morph_recipe("sobie_curry_daily", policy = "harmonized")
    )

    res <- morpher__run_context(ctx_unaligned)
    expect_identical(res$parts$settings$humidity_source, "hurs")
    expect_identical(res$parts$settings$pressure_source, "psl")
    expect_identical(
        res$parts$settings$specific_humidity_source,
        "derived_from_hurs_station_pressure"
    )
    expect_true(all(
        res$data$relative_humidity >= 0 & res$data$relative_humidity <= 100
    ))

    # Harmonized clipping diagnostic reports the active humidity/pressure source.
    ctx_clip <- sobie_test__context(
        temperature_shift = -15,
        relative_humidity_ratio = 1.5,
        variables = c("tas", "tasmin", "tasmax", "hurs", "psl"),
        policy = "harmonized"
    )
    res_clip <- morpher__run_context(ctx_clip)
    clip_diag <- res_clip$diagnostics[
        res_clip$diagnostics$code == "sobie_curry_humidity_clipped"
    ]
    expect_gt(nrow(clip_diag), 0L)
    expect_identical(clip_diag$variable_id[[1L]], "tas,hurs,psl")
})

test_that("Sobie-Curry preflight, case fulfilment, and EpwMorpher workflow work end-to-end with (hurs, psl)", {
    recipe <- epw_morph_recipe("sobie_curry_daily")

    # Preflight variable resolution accepts valid sets and rejects (huss, psl).
    expect_setequal(
        morpher__resolve_preflight_variables(
            recipe,
            c("tas", "tasmin", "tasmax", "huss", "ps")
        ),
        c("tas", "tasmin", "tasmax", "huss", "ps")
    )
    expect_setequal(
        morpher__resolve_preflight_variables(
            recipe,
            c("tas", "tasmin", "tasmax", "hurs", "ps")
        ),
        c("tas", "tasmin", "tasmax", "hurs", "ps")
    )
    expect_setequal(
        morpher__resolve_preflight_variables(
            recipe,
            c("tas", "tasmin", "tasmax", "hurs", "psl")
        ),
        c("tas", "tasmin", "tasmax", "hurs", "psl")
    )
    bad_preflight <- morpher__resolve_preflight_variables(
        recipe,
        c("tas", "tasmin", "tasmax", "huss", "psl")
    )
    expect_true("ps" %in% bad_preflight)

    # Case fulfilment enforces symmetric pairs across future and reference.
    reqs <- morpher__variable_requirements(recipe)
    req_vars <- epw_morph_variables(recipe)
    make_cov <- function(vars, exp) {
        data.table::data.table(
            source_id = "ModelA",
            experiment_id = exp,
            variant_label = "r1i1p1f1",
            grid_label = "gn",
            variable_id = vars,
            plan_id = paste0("p_", vars),
            complete = TRUE
        )
    }
    cases <- data.table::data.table(
        source_id = "ModelA",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        grid_label = "gn",
        period = "2060s"
    )
    sym_ok <- shift_run__case_fulfilment(
        cases = cases,
        future_coverage = make_cov(
            c("tas", "tasmin", "tasmax", "hurs", "psl"),
            "ssp585"
        ),
        reference_coverage = make_cov(
            c("tas", "tasmin", "tasmax", "hurs", "psl"),
            "historical"
        ),
        required_variables = req_vars,
        requires_reference = TRUE,
        requirements = reqs
    )
    expect_identical(sym_ok$status[[1L]], "ready")

    asym_bad <- shift_run__case_fulfilment(
        cases = cases,
        future_coverage = make_cov(
            c("tas", "tasmin", "tasmax", "hurs", "psl"),
            "ssp585"
        ),
        reference_coverage = make_cov(
            c("tas", "tasmin", "tasmax", "huss", "ps"),
            "historical"
        ),
        required_variables = req_vars,
        requires_reference = TRUE,
        requirements = reqs
    )
    expect_identical(asym_bad$status[[1L]], "missing")
    expect_match(asym_bad$missing_reason[[1L]], "paired/")

    invalid_huss_psl <- shift_run__case_fulfilment(
        cases = cases,
        future_coverage = make_cov(
            c("tas", "tasmin", "tasmax", "huss", "psl"),
            "ssp585"
        ),
        reference_coverage = make_cov(
            c("tas", "tasmin", "tasmax", "huss", "psl"),
            "historical"
        ),
        required_variables = req_vars,
        requires_reference = TRUE,
        requirements = reqs
    )
    expect_identical(invalid_huss_psl$status[[1L]], "missing")

    # End-to-end store-backed EpwMorpher$workflow() with strict = TRUE on (hurs, psl).
    skip_on_cran()
    build_store_plan <- function(vars, label) {
        tmp_dir <- tempfile(paste0("sobie-e2e-", label, "-"))
        dir.create(tmp_dir, recursive = TRUE)
        ncs <- vapply(
            vars,
            function(v) {
                p <- file.path(
                    tmp_dir,
                    sprintf(
                        "%s_day_TestModel_ssp585_r1i1p1f1_gn_20610101-20621231.nc",
                        v
                    )
                )
                write_local_cmip6_netcdf_fixture(
                    p,
                    year = 2061L,
                    variable_id = v,
                    n_years = 2L
                )
                p
            },
            character(1L)
        )
        store <- EsgStore$new(file.path(tmp_dir, "store"))
        docs <- data.table::rbindlist(
            lapply(seq_along(vars), function(i) {
                esgf_test__file_docs(
                    basename(ncs[[i]]),
                    opendap_url = ncs[[i]],
                    download_url = ncs[[i]],
                    variable_id = vars[[i]],
                    datetime_start = "2061-01-01T00:00:00Z",
                    datetime_end = "2062-12-31T23:59:59Z"
                )
            }),
            use.names = TRUE,
            fill = TRUE
        )
        query_id <- store$add_files(esgf_test__file_result(docs))
        extraction <- store$plan_region(
            query_id = query_id,
            lon = 103.98,
            lat = 1.37,
            time = c("2061-01-01T00:00:00Z", "2062-12-31T23:59:59Z"),
            site_id = "SIN",
            variable_id = vars
        )
        expect_true(all(
            store$extract(plan_id = extraction$plan_id)$status == "done"
        ))
        list(store = store, plan_id = extraction$plan_id, tmp_dir = tmp_dir)
    }

    env_hurs_psl <- build_store_plan(
        c("tas", "tasmin", "tasmax", "hurs", "psl"),
        "hurs-psl"
    )
    on.exit(
        {
            env_hurs_psl$store$close()
            unlink(env_hurs_psl$tmp_dir, recursive = TRUE)
        },
        add = TRUE
    )
    morpher_ok <- epw_morpher(
        env_hurs_psl$store,
        epw = get_cache_epw(),
        site_id = "SIN",
        transform = daily_transform("sobie_curry")
    )
    periods <- epw_morph_periods(`2060s` = 2061L:2062L)
    wf_ok <- suppressWarnings(morpher_ok$workflow(
        plan_id = env_hurs_psl$plan_id,
        periods = periods,
        reference_plan_id = env_hurs_psl$plan_id,
        reference_periods = periods,
        strict = TRUE,
        dir = "outputs/sobie-hurs-psl",
        separate = FALSE,
        overwrite = TRUE
    ))
    epw_out <- store_abs_path(
        wf_ok$outputs$path,
        root = env_hurs_psl$store$path
    )
    expect_true(file.exists(epw_out))

    # Store-backed strict preflight must reject invalid (huss, psl).
    env_huss_psl <- build_store_plan(
        c("tas", "tasmin", "tasmax", "huss", "psl"),
        "huss-psl"
    )
    on.exit(
        {
            env_huss_psl$store$close()
            unlink(env_huss_psl$tmp_dir, recursive = TRUE)
        },
        add = TRUE
    )
    morpher_bad <- epw_morpher(
        env_huss_psl$store,
        epw = get_cache_epw(),
        site_id = "SIN",
        transform = daily_transform("sobie_curry")
    )
    expect_error(
        morpher_bad$workflow(
            plan_id = env_huss_psl$plan_id,
            periods = periods,
            reference_plan_id = env_huss_psl$plan_id,
            reference_periods = periods,
            strict = TRUE,
            dir = NULL,
            overwrite = TRUE
        ),
        "ps"
    )
})

# vim: fdm=marker :
