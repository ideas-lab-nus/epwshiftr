# Build a compact EPW-shaped state for policy-level tests without involving
# calendar mapping or a complete morphing backend.
# epwphys_test__weather {{{
epwphys_test__weather <- function(rows = 2L) {
    data.table::data.table(
        dry_bulb_temperature = rep(c(20, 25), length.out = rows),
        dew_point_temperature = rep(c(10, 15), length.out = rows),
        relative_humidity = rep(c(50, 55), length.out = rows),
        atmospheric_pressure = rep(101325, rows),
        wind_direction = rep(c(90, 180), length.out = rows),
        wind_speed = rep(2, rows),
        global_horizontal_radiation = rep(0, rows),
        direct_normal_radiation = rep(0, rows),
        diffuse_horizontal_radiation = rep(0, rows),
        total_sky_cover = rep(c(0L, 8L), length.out = rows),
        opaque_sky_cover = rep(c(0L, 4L), length.out = rows),
        horizontal_infrared_radiation_intensity_from_sky = rep(300, rows)
    )
}
# }}}

# Construct the minimum geometry columns consumed by the shortwave policy.
# epwphys_test__geometry {{{
epwphys_test__geometry <- function(projection = c(0, 0.5)) {
    data.table::data.table(
        effective_solar_projection = projection,
        extraterrestrial_direct_normal_radiation = rep(1000, length(projection))
    )
}
# }}}

test_that("all registered complete recipes resolve a physical policy", {
    recipes <- epw_morph_recipes()
    resolved <- lapply(seq_len(nrow(recipes)), function(index) {
        recipe <- epw_morph_recipe(
            recipes$name[[index]],
            policy = recipes$default_policy[[index]]
        )
        epwphys__recipe_policy(recipe)
    })

    expect_length(resolved, nrow(recipes))
    expect_true(all(vapply(
        resolved,
        S7::S7_inherits,
        logical(1L),
        class = EpwPhysicalPolicy
    )))
    expected <- stats::setNames(
        vapply(
            seq_len(nrow(recipes)),
            function(index) {
                spec <- recipe__get(recipes$name[[index]])
                unname(spec@physical_policies[[spec@default_policy]])
            },
            character(1L)
        ),
        recipes$name
    )
    expect_identical(
        stats::setNames(
            vapply(
                resolved,
                function(policy) policy@name,
                character(1L)
            ),
            recipes$name
        ),
        expected
    )
    expect_identical(
        epwphys__recipe_policy(
            epw_morph_recipe(
                "quantile_mapping_morphing_daily",
                policy = "paper_faithful"
            )
        )@name,
        "preserve_humidity_fields"
    )
    expect_identical(
        epwphys__recipe_policy(
            epw_morph_recipe(
                "quantile_mapping_morphing_daily",
                policy = "harmonized"
            )
        )@name,
        "preserve_specific_humidity"
    )
    expect_identical(
        epwphys__recipe_policy(
            epw_morph_recipe(
                "sobie_curry_daily",
                policy = "harmonized"
            )
        )@name,
        "specific_humidity_delta"
    )
    expect_identical(
        epwphys__policy("absolute_model_fields")@name,
        "absolute_model_fields"
    )
    expect_identical(
        epwphys__policy("bws_btws_weather")@name,
        "bws_btws_weather"
    )
})

test_that("BWS/BTWS physical policy closes all method candidates together", {
    template <- epwphys_test__weather()
    result <- epwphys__apply(
        EpwPhysicalRequest(
            template = template,
            fields = list(
                dry_bulb_temperature = c(5, 25),
                total_sky_cover = c(12, 7),
                opaque_sky_cover = c(11, 9)
            ),
            shortwave = list(
                global_horizontal = c(100, 800),
                diffuse_horizontal = c(50, 900)
            ),
            geometry = epwphys_test__geometry()
        ),
        epwphys__policy("bws_btws_weather")
    )

    expect_identical(result@weather$total_sky_cover, c(10L, 7L))
    expect_identical(result@weather$opaque_sky_cover, c(10L, 7L))
    expect_identical(result@corrections$total_sky_cover_clipped, 1L)
    expect_identical(result@corrections$opaque_sky_cover_clipped, 2L)
    expect_equal(
        result@weather$global_horizontal_radiation,
        result@weather$diffuse_horizontal_radiation +
            result@weather$direct_normal_radiation * c(0, 0.5),
        tolerance = 1e-12
    )
    expect_identical(result@corrections$radiation_night_values_zeroed, 1L)
    expect_named(result@state$humidity)
})

test_that("opaque sky cover preserves baseline proportions", {
    expect_identical(
        epwphys__opaque_sky_cover(
            total = c(6L, 4L),
            baseline_total = c(8L, 0L),
            baseline_opaque = c(4L, 0L)
        ),
        c(3L, 2L)
    )
})

# Optional opaque cloud observations must retain unknown rows, including when
# total cover is zero; only a known clear-sky row can use the established fallback.
test_that("opaque sky cover preserves missing observations without inventing fractions", {
    expect_identical(
        epwphys__opaque_sky_cover(
            c(6, 4, 4, NA, 6),
            c(8, 0, 0, 8, NA),
            c(4, NA, 0, 4, 3)
        ),
        c(3L, NA_integer_, 2L, NA_integer_, NA_integer_)
    )
    expect_identical(
        epwphys__opaque_sky_cover(c(4, 6), c(0, 8), c(NA, NA)),
        c(NA_integer_, NA_integer_)
    )
    expect_identical(
        epwphys__opaque_sky_cover(numeric(), numeric(), numeric()),
        integer()
    )
    expect_identical(epwphys__opaque_sky_cover(5, 8, 3, integer = FALSE), 1.875)
    expect_error(epwphys__opaque_sky_cover(4, 8, Inf), "finite or missing")
    expect_error(epwphys__opaque_sky_cover(4, 8, NaN), "finite or missing")
    expect_error(epwphys__opaque_sky_cover(4, c(8, 8), 3), "matching lengths")
})

test_that("paper-faithful preservation diagnoses without changing humidity", {
    template <- epwphys_test__weather()
    result <- epwphys__apply(
        EpwPhysicalRequest(
            template = template,
            fields = list(dry_bulb_temperature = c(5, 25))
        ),
        epwphys__policy("preserve_humidity_fields")
    )

    expect_identical(
        result@weather$relative_humidity,
        template$relative_humidity
    )
    expect_identical(
        result@weather$dew_point_temperature,
        template$dew_point_temperature
    )
    expect_identical(result@corrections$humidity_inconsistent, 1L)
    expect_identical(
        result@state$inconsistency$humidity,
        c(TRUE, FALSE)
    )
    expect_identical(
        result@state$inconsistency$thermodynamic,
        c(TRUE, FALSE)
    )
})

test_that("temperature candidates share one physical-policy entry point", {
    template <- epwphys_test__weather()
    projected <- c(5, 25)
    preserved <- epwphys__apply_temperature(
        template = template,
        temperature = projected,
        policy = epwphys__policy("preserve_humidity_fields"),
        adapter = "paper_temperature"
    )
    harmonized <- epwphys__apply_temperature(
        template = template,
        temperature = projected,
        policy = epwphys__policy("preserve_specific_humidity"),
        adapter = "harmonized_temperature"
    )

    expect_true(S7::S7_inherits(preserved, EpwPhysicalResult))
    expect_true(S7::S7_inherits(harmonized, EpwPhysicalResult))
    expect_identical(preserved@weather$dry_bulb_temperature, projected)
    expect_identical(harmonized@weather$dry_bulb_temperature, projected)
    expect_identical(
        preserved@weather$relative_humidity,
        template$relative_humidity
    )
    expect_null(preserved@state$humidity)
    expect_named(harmonized@state$humidity)
    expect_identical(preserved@provenance$adapter, "paper_temperature")
    expect_identical(
        harmonized@provenance$adapter,
        "harmonized_temperature"
    )
})

test_that("paper-faithful diagnostics retain pressure and union row masks", {
    template <- epwphys_test__weather(3L)
    template$relative_humidity[[1L]] <- 120
    template$atmospheric_pressure[c(1L, 2L)] <- c(-1, 0)
    result <- epwphys__apply(
        EpwPhysicalRequest(template = template),
        epwphys__policy("independent_thermodynamic_fields")
    )

    expect_identical(
        result@state$inconsistency$humidity,
        c(TRUE, FALSE, FALSE)
    )
    expect_identical(
        result@state$inconsistency$pressure,
        c(TRUE, TRUE, FALSE)
    )
    expect_identical(
        result@state$inconsistency$thermodynamic,
        c(TRUE, TRUE, FALSE)
    )
    expect_identical(result@corrections$humidity_inconsistent, 1L)
})

test_that("specific-humidity policies retain targets and both clipping states", {
    template <- epwphys_test__weather()
    target <- c(-0.01, 0.05)
    result <- epwphys__apply(
        EpwPhysicalRequest(
            template = template,
            humidity = list(target_specific_humidity = target)
        ),
        epwphys__policy("specific_humidity_delta")
    )
    humidity <- result@state$humidity

    expect_identical(
        humidity$status,
        c(
            "zero_clipped",
            "saturation_clipped"
        )
    )
    expect_equal(humidity$target_specific_humidity, target)
    expect_true(all(result@weather$relative_humidity >= 0))
    expect_true(all(result@weather$relative_humidity <= 100))
    expect_true(all(
        result@weather$dew_point_temperature <=
            result@weather$dry_bulb_temperature
    ))
})

test_that("preserved specific humidity closes only valid baseline rows", {
    template <- epwphys_test__weather()
    template$relative_humidity[[2L]] <- NA_real_
    result <- epwphys__apply(
        EpwPhysicalRequest(
            template = template,
            fields = list(dry_bulb_temperature = c(-20, 30))
        ),
        epwphys__policy("preserve_specific_humidity")
    )

    expect_true(
        result@state$humidity$status[[1L]] %in%
            c("inherited", "saturation_clipped")
    )
    expect_identical(
        result@state$humidity$status[[2L]],
        "missing_baseline_state"
    )
    expect_true(is.na(result@weather$relative_humidity[[2L]]))
})

test_that("absolute policy derives vector wind and closes shortwave fields", {
    template <- epwphys_test__weather()
    result <- epwphys__apply(
        EpwPhysicalRequest(
            template = template,
            fields = list(
                dry_bulb_temperature = c(20, 100),
                atmospheric_pressure = c(101325, 101325)
            ),
            humidity = list(relative_humidity = c(50, 120)),
            wind = list(
                eastward = c(0, -3),
                northward = c(-2, 0)
            ),
            shortwave = list(
                global_horizontal = c(100, 800),
                diffuse_horizontal = c(50, 100)
            ),
            geometry = epwphys_test__geometry()
        ),
        epwphys__policy("absolute_model_fields")
    )

    expect_identical(
        result@state$wind$direction_policy,
        "derive_from_uas_vas"
    )
    expect_equal(result@weather$wind_direction, c(0, 90), tolerance = 1e-12)
    expect_equal(
        result@weather$global_horizontal_radiation,
        result@weather$diffuse_horizontal_radiation +
            result@weather$direct_normal_radiation * c(0, 0.5),
        tolerance = 1e-12
    )
    expect_identical(result@corrections$radiation_night_values_zeroed, 1L)
    expect_identical(result@corrections$humidity_saturation_clipped, 1L)
    expect_identical(result@corrections$temperature_clipped, 1L)
})

test_that("absolute policy accepts method-supplied wind direction", {
    template <- epwphys_test__weather()
    result <- epwphys__apply(
        EpwPhysicalRequest(
            template = template,
            fields = list(
                dry_bulb_temperature = c(20, 25),
                atmospheric_pressure = c(101325, 101325)
            ),
            humidity = list(relative_humidity = c(50, 55)),
            wind = list(speed = c(2, 3), direction = c(-10, 370)),
            shortwave = list(
                global_horizontal = c(100, 800),
                diffuse_horizontal = c(50, 100)
            ),
            geometry = epwphys_test__geometry()
        ),
        epwphys__policy("absolute_model_fields")
    )

    expect_identical(
        result@state$wind$direction_policy,
        "supplied_wind_direction"
    )
    expect_equal(result@weather$wind_direction, c(350, 10))
})

test_that("grouped physical execution preserves case and row order", {
    weather <- data.table::rbindlist(list(
        data.table::data.table(case = "b", epwphys_test__weather()),
        data.table::data.table(case = "a", epwphys_test__weather())
    ))
    result <- epwphys__apply_groups(
        weather,
        epwphys__policy("legacy_independent_fields"),
        group_columns = "case",
        expected_rows = 2L
    )

    expect_identical(result$weather$case, weather$case)
    expect_equal(result$weather, weather)
    expect_length(result$results, 2L)
})

test_that("epwphys__apply_groups and solar__epw_interval_geometry handle 0-row, single-group, fractional hours, and NA dates", {
    empty_weather <- epwphys_test__weather()[0L]
    empty_weather[, case := character()]
    empty_res <- epwphys__apply_groups(
        empty_weather,
        epwphys__policy("legacy_independent_fields"),
        group_columns = "case",
        expected_rows = 2L
    )
    expect_identical(nrow(empty_res$weather), 0L)
    expect_identical(empty_res$results, list())

    # Single-group fast path (N.groups == 1L with group_columns non-empty)
    single_weather <- data.table::data.table(
        case = "only",
        epwphys_test__weather()
    )
    single_res <- epwphys__apply_groups(
        single_weather,
        epwphys__policy("legacy_independent_fields"),
        group_columns = "case",
        expected_rows = 2L
    )
    expect_identical(length(single_res$results), 1L)
    expect_identical(single_res$weather$case, single_weather$case)

    # solar__epw_interval_geometry 0-row
    expect_identical(
        nrow(solar__epw_interval_geometry(empty_weather, 1.37, 103.98, 8)),
        0L
    )

    # Fractional hours & NA dates trigger !fast_key cleanly without crash
    frac_tbl <- data.table::data.table(
        year = c(2020L, 2020L, NA_integer_),
        month = c(6L, 6L, 6L),
        day = c(21L, 21L, 21L),
        hour = c(12.5, 12.5, 12)
    )
    geom_frac <- solar__epw_interval_geometry(frac_tbl, 1.37, 103.98, 8)
    expect_identical(nrow(geom_frac), 3L)
    expect_identical(
        geom_frac$solar_altitude[[1L]],
        geom_frac$solar_altitude[[2L]]
    )
    expect_true(is.na(geom_frac$solar_altitude[[3L]]))
})

test_that("psychrometric saturation helpers and epwphys__hurs_from_huss_si handle NA and empty inputs", {
    expect_identical(epwphys__psychro_ln_pws(NA_real_), NA_real_)
    expect_identical(epwphys__psychro_d_ln_pws(NA_real_), NA_real_)
    expect_identical(epwphys__psychro_ln_pws(numeric(0)), numeric(0))
    expect_identical(epwphys__psychro_d_ln_pws(numeric(0)), numeric(0))

    mixed_temps <- c(-5, NA_real_, 20)
    ln_pws <- epwphys__psychro_ln_pws(mixed_temps)
    d_ln_pws <- epwphys__psychro_d_ln_pws(mixed_temps)
    expect_length(ln_pws, 3L)
    expect_length(d_ln_pws, 3L)
    expect_true(is.na(ln_pws[[2L]]))
    expect_true(is.na(d_ln_pws[[2L]]))
    expect_identical(
        ln_pws[c(1L, 3L)],
        c(epwphys__psychro_ln_pws(-5), epwphys__psychro_ln_pws(20))
    )
    expect_identical(
        d_ln_pws[c(1L, 3L)],
        c(epwphys__psychro_d_ln_pws(-5), epwphys__psychro_d_ln_pws(20))
    )

    rh <- epwphys__hurs_from_huss_si(
        huss = c(0.01, 0.01, 0.002),
        tas = c(295, NA_real_, 268.15),
        ps = c(101325, 101325, 101325)
    )
    expect_length(rh, 3L)
    expect_true(is.na(rh[[2L]]))
    expect_identical(
        rh[c(1L, 3L)],
        epwphys__hurs_from_huss_si(
            huss = c(0.01, 0.002),
            tas = c(295, 268.15),
            ps = c(101325, 101325)
        )
    )
    expect_identical(
        epwphys__hurs_from_huss_si(numeric(0), numeric(0), numeric(0)),
        numeric(0)
    )
})

test_that("dew_point_from_rh, close_relative_humidity, and absolute policy handle non-finite and empty inputs", {
    expect_no_warning({
        expect_identical(epwphys__dew_point_from_rh(NA_real_, 0.5), NA_real_)
        expect_identical(epwphys__dew_point_from_rh(NaN, 0.5), NA_real_)
        expect_identical(epwphys__dew_point_from_rh(Inf, 0.5), NA_real_)
        expect_identical(epwphys__dew_point_from_rh(-Inf, 0.5), NA_real_)
        expect_identical(epwphys__dew_point_from_rh(20, NA_real_), NA_real_)
        expect_identical(epwphys__dew_point_from_rh(20, NaN), NA_real_)
        expect_identical(epwphys__dew_point_from_rh(20, Inf), NA_real_)
        expect_identical(epwphys__dew_point_from_rh(20, -Inf), NA_real_)
        expect_identical(
            epwphys__dew_point_from_rh(numeric(0), numeric(0)),
            numeric(0)
        )
        expect_identical(epwphys__dew_point_from_rh(20, numeric(0)), numeric(0))
        expect_identical(
            epwphys__dew_point_from_rh(numeric(0), 0.5),
            numeric(0)
        )
    })

    mixed_t <- c(-5, NA_real_, 0.01, NaN, Inf, -Inf, 20)
    mixed_rh <- c(0.5, 0.5, 0.5, 0.5, 0.5, 0.5, 0.5)
    expect_no_warning(
        dew_mixed <- epwphys__dew_point_from_rh(mixed_t, mixed_rh)
    )
    expect_length(dew_mixed, length(mixed_t))
    expect_true(all(is.na(dew_mixed[c(2L, 4L, 5L, 6L)])))
    expect_identical(
        dew_mixed[c(1L, 3L, 7L)],
        epwphys__dew_point_from_rh(c(-5, 0.01, 20), 0.5)
    )

    expect_no_warning(
        dew_rh_mixed <- epwphys__dew_point_from_rh(
            20,
            c(0.5, NA_real_, NaN, Inf, -Inf, 0.8)
        )
    )
    expect_length(dew_rh_mixed, 6L)
    expect_true(all(is.na(dew_rh_mixed[2:5])))
    expect_identical(
        dew_rh_mixed[c(1L, 6L)],
        epwphys__dew_point_from_rh(c(20, 20), c(0.5, 0.8))
    )

    for (clip in c(FALSE, TRUE)) {
        expect_no_warning(
            closed_t <- epwphys__close_relative_humidity(
                c(-5, NA_real_, 0.01, NaN, Inf, -Inf, 20),
                rep(50, 7L),
                clip_relative = clip,
                bound_dew_point = clip
            )
        )
        expect_true(all(is.na(closed_t$dew_point_temperature[c(
            2L,
            4L,
            5L,
            6L
        )])))
        expect_true(all(is.finite(closed_t$dew_point_temperature[c(
            1L,
            3L,
            7L
        )])))

        expect_no_warning(
            closed_rh <- epwphys__close_relative_humidity(
                rep(20, 4L),
                c(50, NA_real_, NaN, Inf),
                clip_relative = clip,
                bound_dew_point = clip
            )
        )
        expect_true(all(is.na(closed_rh$dew_point_temperature[c(2L, 3L)])))
        if (clip) {
            expect_true(is.finite(closed_rh$dew_point_temperature[[4L]]))
        } else {
            expect_true(is.na(closed_rh$dew_point_temperature[[4L]]))
        }

        expect_no_warning(
            closed_empty <- epwphys__close_relative_humidity(
                numeric(0),
                numeric(0),
                clip_relative = clip,
                bound_dew_point = clip
            )
        )
        expect_identical(closed_empty$dew_point_temperature, numeric(0))
        expect_identical(closed_empty$dew_point_clipped, 0L)
    }

    template <- epwphys_test__weather(3L)
    expect_no_warning(
        applied <- epwphys__apply(
            EpwPhysicalRequest(
                template = template,
                fields = list(
                    dry_bulb_temperature = c(20, NA_real_, 25),
                    atmospheric_pressure = c(101325, 101325, 101325)
                ),
                humidity = list(relative_humidity = c(50, 60, NA_real_)),
                wind = list(speed = c(2, 2, 2)),
                shortwave = list(
                    global_horizontal = c(100, 200, 300),
                    diffuse_horizontal = c(50, 100, 150)
                ),
                geometry = epwphys_test__geometry(c(0, 0.5, 0.5))
            ),
            epwphys__policy("absolute_model_fields")
        )
    )
    expect_true(is.finite(applied@weather$dew_point_temperature[[1L]]))
    expect_true(all(is.na(applied@weather$dew_point_temperature[c(2L, 3L)])))
})

test_that("epwphys__close_shortwave handles empty and all-NA inputs without -Inf warnings", {
    empty_geom <- epwphys_test__geometry(numeric(0))
    expect_no_warning(
        res_empty <- epwphys__close_shortwave(
            numeric(0),
            numeric(0),
            empty_geom
        )
    )
    expect_identical(res_empty$ghi, numeric(0))
    expect_identical(res_empty$dhi, numeric(0))
    expect_identical(res_empty$dni, numeric(0))
    expect_identical(res_empty$maximum_closure_error, 0)

    na_geom <- epwphys_test__geometry(c(0.5, 0.5))
    for (zn in c(FALSE, TRUE)) {
        expect_no_warning(
            res_na <- epwphys__close_shortwave(
                c(NA_real_, NA_real_),
                c(NA_real_, NA_real_),
                na_geom,
                zero_night = zn
            )
        )
        expect_identical(res_na$maximum_closure_error, 0)
    }
})

test_that("radiation__direct_normal derives midpoint DNI, caps beam values, and handles empty inputs", {
    expect_identical(
        radiation__direct_normal(
            numeric(),
            numeric(),
            integer(),
            numeric(),
            latitude = 0,
            longitude = 0,
            timezone = 0
        ),
        numeric()
    )

    dni <- radiation__direct_normal(
        ghi = c(800, 800, 0, -5),
        dhi = c(200, 200, 0, 0),
        day_of_year = c(80L, 80L, 80L, 80L),
        hour = c(8L, 1L, 12L, 12L),
        latitude = 0,
        longitude = 0,
        timezone = NULL
    )
    expect_gt(dni[[1L]], 800)
    expect_lte(dni[[1L]], 2400)
    expect_identical(dni[2:4], c(0, 0, 0))

    # Repeated (lat, lon, day_of_year, hour) rows exercise the GRP dedup path.
    dni_rep <- radiation__direct_normal(
        ghi = c(800, 400),
        dhi = c(200, 100),
        day_of_year = c(80L, 80L),
        hour = c(8L, 8L),
        latitude = 0,
        longitude = 0,
        timezone = NA_real_
    )
    expect_equal(dni_rep[[1L]], dni[[1L]], tolerance = 0)
    expect_equal(dni_rep[[2L]], dni_rep[[1L]] / 2, tolerance = 1e-14)

    dni_spencer <- radiation__direct_normal(
        ghi = 800,
        dhi = 200,
        day_of_year = 80L,
        hour = 8L,
        latitude = 0,
        longitude = 0,
        timezone = 0,
        equation_of_time = "spencer"
    )
    expect_true(is.finite(dni_spencer) && dni_spencer > 800)
    expect_false(isTRUE(all.equal(dni_spencer, dni[[1L]], tolerance = 1e-6)))
})

test_that("illuminance__perez_bin and radiation__enhanced_chain cover bins, closure, and caller immutability", {
    expect_identical(
        illuminance__perez_bin(c(1.0, 1.065, 1.23, 1.5, 1.95, 2.8, 4.5, 6.2)),
        1:8
    )

    fake_epw <- list(
        location = function() {
            list(latitude = 0, longitude = 0, time_zone = 0)
        }
    )
    expect_identical(
        morpher__epw_location(fake_epw),
        list(latitude = 0, longitude = 0, timezone = 0)
    )

    dt <- seq(
        as.POSIXct("2001-03-21 01:00:00", tz = "UTC"),
        as.POSIXct("2001-03-22 00:00:00", tz = "UTC"),
        by = "1 hour"
    )
    base_epw <- data.table::data.table(
        datetime = dt,
        year = 2001L,
        month = 3L,
        day = 21L,
        hour = 1:24,
        minute = 60L,
        global_horizontal_radiation = c(
            rep(0, 6L),
            seq(100, 900, length.out = 6L),
            seq(900, 100, length.out = 6L),
            rep(0, 6L)
        ),
        diffuse_horizontal_radiation = c(
            rep(0, 6L),
            seq(30, 200, length.out = 6L),
            seq(200, 30, length.out = 6L),
            rep(0, 6L)
        ),
        dew_point_temperature = rep(15, 24L)
    )
    glob_rad <- data.table::copy(base_epw)
    glob_rad[, `:=`(
        source_id = "Model-A",
        experiment_id = "ssp585",
        member_id = "r1i1p1f1",
        interval = "future",
        delta = 0,
        alpha = 1,
        method_applied = "stretch",
        factor_status = "ok"
    )]
    glob_rad[1L, global_horizontal_radiation := -10]
    glob_snapshot <- data.table::copy(glob_rad)

    empty_chain <- radiation__enhanced_chain(
        base_epw,
        glob_rad[0L],
        fake_epw,
        data.table::data.table()
    )
    expect_true(all(vapply(empty_chain, nrow, integer(1L)) == 0L))

    chain <- radiation__enhanced_chain(
        base_epw,
        glob_rad,
        fake_epw,
        data.table::data.table(),
        diffuse_model = "rbl_2010",
        illuminance_model = "perez_1990"
    )
    expect_identical(glob_rad, glob_snapshot)
    expect_equal(chain$glob_rad$global_horizontal_radiation[[1L]], 0)
    expect_false("method_applied" %in% names(chain$diff_rad))
    expect_false("factor_status" %in% names(chain$norm_rad))
    expect_identical(nrow(chain$illuminance), 24L)

    geom <- solar__epw_interval_geometry(base_epw, 0, 0, 0)
    expect_equal(
        chain$glob_rad$global_horizontal_radiation,
        chain$diff_rad$diffuse_horizontal_radiation +
            chain$norm_rad$direct_normal_radiation *
                geom$effective_solar_projection,
        tolerance = 1e-10
    )

    preserved <- radiation__enhanced_chain(
        base_epw,
        glob_rad,
        fake_epw,
        data.table::data.table(),
        diffuse_model = "preserve_fraction",
        illuminance_model = "preserve"
    )
    expect_identical(nrow(preserved$illuminance), 0L)
    expect_equal(
        preserved$glob_rad$global_horizontal_radiation,
        preserved$diff_rad$diffuse_horizontal_radiation +
            preserved$norm_rad$direct_normal_radiation *
                geom$effective_solar_projection,
        tolerance = 1e-10
    )
})

# vim: fdm=marker :
