test_that("morph_planner__factor_rows() returns typed empty table when backend lacks monthly factors", {
    recipe <- transform__recipe(hourly_transform("kernel_qdm"))
    climate <- data.table::data.table(
        source_id = "Model-A",
        experiment_id = "ssp370",
        variant_label = "r1i1p1f1",
        period = "2050s",
        variable_id = "tas",
        month = 1L,
        stat = "mean",
        value = 300,
        units = "K",
        years_json = "[2050]"
    )
    baseline <- data.table::data.table(
        epw_field = "dry_bulb_temperature",
        month = 1L,
        value = 20,
        units = "degC"
    )
    by <- c("source_id", "experiment_id", "variant_label", "period")

    factors <- morph_planner__factor_rows(
        recipe = recipe,
        morph_id = "morph-kqdm",
        climate = climate,
        baseline = baseline,
        by = by
    )

    expect_s3_class(factors, "data.table")
    expect_identical(nrow(factors), 0L)
    expect_identical(
        names(factors),
        c(
            "factor_id",
            "morph_id",
            "case_id",
            "epw_field",
            "variable_id",
            "source_id",
            "experiment_id",
            "variant_label",
            "period",
            "month",
            "method",
            "baseline",
            "reference",
            "future",
            "delta",
            "alpha",
            "units",
            "status"
        )
    )
})

test_that("morph_planner__factor_rows() computes vectorized multi-case factors and guards without a store", {
    recipe <- transform__recipe(monthly_transform("original_morphing"))
    rules <- morpher__recipe_rules(recipe)[required == TRUE & !derived]
    by <- c("source_id", "experiment_id", "variant_label", "period")

    # Build two cases across all 12 months for tas and pr plus unit/precip edge cases.
    climate <- data.table::rbindlist(list(
        data.table::data.table(
            source_id = "Model-A",
            experiment_id = "ssp245",
            variant_label = "r1i1p1f1",
            period = "2050s",
            variable_id = "tas",
            month = 1:12,
            stat = "mean",
            value = 295.15,
            units = "K",
            years_json = "[2050]"
        ),
        data.table::data.table(
            source_id = "Model-A",
            experiment_id = "ssp245",
            variant_label = "r1i1p1f1",
            period = "2050s",
            variable_id = "pr",
            month = c(1L, 2L, 3L),
            stat = "mean",
            value = c(1e-5, 1e-5, 1e-5),
            units = c("kg m-2 s-1", "kg m-2 s-1", "bad_unit"),
            years_json = "[2050]"
        ),
        data.table::data.table(
            source_id = "Model-B",
            experiment_id = "ssp585",
            variant_label = "r1i1p1f1",
            period = "2080s",
            variable_id = "tas",
            month = 1L,
            stat = "mean",
            value = 300.15,
            units = "K",
            years_json = "[2080]"
        )
    ))
    reference <- data.table::rbindlist(list(
        data.table::data.table(
            source_id = "Model-A",
            experiment_id = "historical",
            variant_label = "r1i1p1f1",
            period = "ref",
            variable_id = "tas",
            month = 1:12,
            stat = "mean",
            value = 293.15,
            units = "K",
            years_json = "[2000]"
        ),
        data.table::data.table(
            source_id = "Model-A",
            experiment_id = "historical",
            variant_label = "r1i1p1f1",
            period = "ref",
            variable_id = "pr",
            month = c(1L, 2L, 3L),
            stat = "mean",
            value = c(1e-5, 0, 1e-5),
            units = "kg m-2 s-1",
            years_json = "[2000]"
        )
    ))
    baseline <- data.table::rbindlist(list(
        data.table::data.table(
            epw_field = "dry_bulb_temperature",
            month = 1:11,
            value = 20,
            units = "degC"
        ),
        data.table::data.table(
            epw_field = "liquid_precip_depth",
            month = c(1L, 2L, 3L),
            value = c(0, 0.2, 0.2),
            units = "mm"
        )
    ))

    factors <- morph_planner__factor_rows(
        recipe = recipe,
        morph_id = "morph-pure-1",
        climate = climate,
        baseline = baseline,
        by = by,
        reference = reference
    )

    expect_identical(nrow(factors), 2L * nrow(rules) * 12L)

    tdb_a1 <- factors[
        source_id == "Model-A" &
            epw_field == "dry_bulb_temperature" &
            month == 1L
    ]
    expect_identical(tdb_a1$status, "ok")
    expect_equal(tdb_a1$future, 22, tolerance = 1e-10)
    expect_equal(tdb_a1$reference, 20, tolerance = 1e-10)
    expect_equal(tdb_a1$delta, 2, tolerance = 1e-10)
    expect_equal(tdb_a1$alpha, 1.1, tolerance = 1e-10)
    expect_identical(tdb_a1$units, "degC")

    # Month 12 lacks baseline for dry_bulb_temperature -> missing_baseline.
    tdb_a12 <- factors[
        source_id == "Model-A" &
            epw_field == "dry_bulb_temperature" &
            month == 12L
    ]
    expect_identical(tdb_a12$status, "missing_baseline")

    # Model-B has future tas in month 1 but no reference -> missing_reference.
    tdb_b1 <- factors[
        source_id == "Model-B" &
            epw_field == "dry_bulb_temperature" &
            month == 1L
    ]
    expect_identical(tdb_b1$status, "missing_reference")

    # Model-B month 2 has no future tas -> missing_climate.
    tdb_b2 <- factors[
        source_id == "Model-B" &
            epw_field == "dry_bulb_temperature" &
            month == 2L
    ]
    expect_identical(tdb_b2$status, "missing_climate")

    # Precipitation guards: month 1 dry baseline, month 2 zero reference,
    # month 3 unsupported unit.
    pr_a <- factors[
        source_id == "Model-A" &
            epw_field == "liquid_precip_depth" &
            month %in% 1:3
    ]
    expect_identical(
        pr_a$status,
        c(
            "dry_baseline_precip",
            "zero_reference_precip",
            "unit_conversion_failed"
        )
    )
    expect_identical(pr_a$units, rep("mm", 3L))
})

test_that("morph_planner__factor_rows() handles EPW-baseline mode and zero reference alpha", {
    recipe <- transform__recipe(monthly_transform("original_morphing"))
    climate <- data.table::data.table(
        source_id = "Model-A",
        period = "2050s",
        variable_id = "tas",
        month = c(1L, 2L),
        stat = "mean",
        value = c(275.15, 283.15),
        units = "K",
        years_json = "[2050]"
    )
    baseline <- data.table::data.table(
        epw_field = "dry_bulb_temperature",
        month = c(1L, 2L),
        value = c(0, 5),
        units = "degC"
    )
    factors <- morph_planner__factor_rows(
        recipe = recipe,
        morph_id = "morph-base-only",
        climate = climate,
        baseline = baseline,
        by = c("source_id", "period"),
        reference = NULL
    )
    tdb <- factors[epw_field == "dry_bulb_temperature" & month %in% 1:2]
    expect_identical(tdb$status, c("ok", "ok"))
    expect_true(all(is.na(tdb$experiment_id)))
    expect_true(all(is.na(tdb$variant_label)))
    expect_equal(tdb$reference, c(0, 5), tolerance = 1e-10)
    expect_equal(tdb$delta, c(2, 5), tolerance = 1e-10)
    expect_true(is.na(tdb$alpha[[1L]]))
    expect_equal(tdb$alpha[[2L]], 2, tolerance = 1e-10)
})

test_that("morph_planner__factor_diagnostics() maps all status codes vectorized", {
    factors <- data.table::data.table(
        status = c(
            "ok",
            "missing_climate",
            "missing_reference",
            "missing_baseline",
            "dry_baseline_precip",
            "zero_reference_precip",
            "unit_conversion_failed",
            "unit_conversion_failed",
            "custom_unknown"
        ),
        case_id = paste0("c", seq_len(9L)),
        variable_id = c(
            "tas",
            "tas",
            "hurs",
            "rsds",
            "pr",
            "pr",
            "pr",
            "tas",
            "psl"
        ),
        epw_field = c(
            "dry_bulb_temperature",
            "dry_bulb_temperature",
            "relative_humidity",
            "global_horizontal_radiation",
            "liquid_precip_depth",
            "liquid_precip_depth",
            "liquid_precip_depth",
            "dry_bulb_temperature",
            "atmospheric_pressure"
        ),
        period = "2050s",
        month = seq_len(9L)
    )

    diag_strict <- morph_planner__factor_diagnostics(
        factors,
        strict = TRUE,
        morph_id = "m-1"
    )
    expect_identical(nrow(diag_strict), 8L)
    expect_identical(unique(diag_strict$severity), "error")
    expect_identical(diag_strict$code, factors$status[-1L])
    expect_match(
        diag_strict$message[[1L]],
        "Future climate input tas is missing for month 2."
    )
    expect_match(
        diag_strict$message[[2L]],
        "Historical climate reference hurs is missing for month 3."
    )
    expect_match(
        diag_strict$message[[3L]],
        "Baseline EPW has no valid monthly value for global_horizontal_radiation in month 4."
    )
    expect_match(
        diag_strict$action[[6L]],
        "kg m-2 s-1"
    )
    expect_match(
        diag_strict$action[[7L]],
        "climate and baseline units that can be converted"
    )
    expect_match(
        diag_strict$message[[8L]],
        "Morphing factor is not available for atmospheric_pressure from psl."
    )

    diag_relaxed <- morph_planner__factor_diagnostics(
        factors,
        strict = FALSE,
        morph_id = "m-1"
    )
    expect_identical(unique(diag_relaxed$severity), "warning")

    expect_identical(
        nrow(morph_planner__factor_diagnostics(factors[1L])),
        0L
    )
})

test_that("morph_planner__target_years() derives padding from capability flags", {
    period_years <- data.table::data.table(
        period = "2050s",
        year = c(2050L, 2051L)
    )
    monthly_recipe <- transform__recipe(monthly_transform("original_morphing"))
    hourly_recipe <- transform__recipe(hourly_transform("kernel_qdm"))

    monthly_win <- morph_planner__target_years(period_years, monthly_recipe)
    expect_false(monthly_win$retain_padding)
    expect_identical(monthly_win$target_years, c(2050L, 2051L))

    hourly_win <- morph_planner__target_years(period_years, hourly_recipe)
    expect_true(hourly_win$retain_padding)
    expect_identical(hourly_win$target_years, c(2049L, 2050L, 2051L, 2052L))
})

test_that("pure preflight planners report extraction, summary, baseline, and role diagnostics", {
    recipe <- transform__recipe(monthly_transform("original_morphing"))

    # Empty coverage stops immediately.
    empty_cov <- morph_planner__preflight_extraction_coverage(
        recipe = recipe,
        plan_id = c("p1", "p2"),
        coverage = data.table::data.table()
    )
    expect_true(empty_cov$stop)
    expect_identical(empty_cov$diagnostics$code, "no_extraction_plan")

    # Partial coverage flags missing plan, incomplete plan, and missing required variables.
    cov <- data.table::data.table(
        plan_id = "p1",
        variable_id = "tas",
        frequency = "mon",
        complete = FALSE
    )
    cov_res <- morph_planner__preflight_extraction_coverage(
        recipe = recipe,
        plan_id = c("p1", "p2"),
        coverage = cov,
        strict = FALSE
    )
    expect_false(cov_res$stop)
    expect_true("missing_extraction_plan" %in% cov_res$diagnostics$code)
    expect_true("incomplete_extraction" %in% cov_res$diagnostics$code)
    expect_true("missing_required_variable" %in% cov_res$diagnostics$code)

    # Calendar check flags no_period_rows and missing_month cleanly.
    periods <- epw_morph_periods(`2050s` = 2050L)
    no_rows <- morph_planner__preflight_extraction_calendar(
        recipe = recipe,
        climate = data.table::data.table(
            variable_id = "tas",
            year = 2040L,
            month = 1L
        ),
        periods = periods
    )
    expect_identical(no_rows$code, "no_period_rows")

    partial_cal <- morph_planner__preflight_extraction_calendar(
        recipe = recipe,
        climate = data.table::data.table(
            variable_id = "tas",
            year = 2050L,
            month = 1:6
        ),
        periods = periods,
        strict = FALSE
    )
    expect_true(all(partial_cal$code == "missing_month"))
    expect_true(all(partial_cal$severity == "warning"))
    expect_identical(
        sort(partial_cal[variable_id == "tas", month]),
        7:12
    )

    # Summary preflight flags missing summary and missing grouping columns.
    empty_sum <- morph_planner__preflight_summary(
        recipe = recipe,
        summary_id = "s-empty",
        climate = data.table::data.table(),
        by = c("source_id", "period")
    )
    expect_identical(empty_sum$code, "missing_climate_summary")

    missing_by <- morph_planner__preflight_summary(
        recipe = recipe,
        summary_id = "s-by",
        climate = data.table::data.table(
            source_id = "M",
            variable_id = "tas",
            month = 1L,
            value = 290
        ),
        by = c("source_id", "period")
    )
    expect_identical(missing_by$code, "missing_group_column")

    # Baseline preflight checks missing columns without a store when baseline_id is NULL.
    raw_weather <- data.table::data.table(
        month = rep(1:12, each = 2L),
        dry_bulb_temperature = 20
    )
    base_diags <- morph_planner__preflight_baseline(
        recipe = recipe,
        raw_weather = raw_weather,
        baseline_id = NULL,
        strict = FALSE
    )
    expect_true("missing_epw_field" %in% base_diags$code)
    expect_false("dry_bulb_temperature" %in% base_diags$epw_field)

    # Reference-role diagnostics switch message action between plan and summary modes.
    daily_recipe <- transform__recipe(daily_transform("qdm"))
    ref_plan <- morph_planner__reference_role_diagnostics(
        daily_recipe,
        reference_supplied = FALSE,
        observed_supplied = FALSE,
        mode = "plan"
    )
    ref_sum <- morph_planner__reference_role_diagnostics(
        daily_recipe,
        reference_supplied = FALSE,
        observed_supplied = FALSE,
        mode = "summary"
    )
    expect_identical(
        ref_plan$code,
        c("missing_reference_climate", "missing_observed_reference")
    )
    expect_match(
        ref_plan[code == "missing_reference_climate", action],
        "reference_plan_id"
    )
    expect_match(
        ref_plan[code == "missing_observed_reference", action],
        "observed_plan_id"
    )
    expect_match(
        ref_sum[code == "missing_reference_climate", action],
        "reference_summary_id"
    )
    expect_match(
        ref_sum[code == "missing_observed_reference", action],
        "observed_summary_id"
    )
})

test_that("morph_planner__index_role_climate() matches morph_planner__filter_case_climate() bit-for-bit", {
    expect_null(morph_planner__index_role_climate(
        NULL,
        c("source_id", "period")
    ))
    expect_null(morph_planner__lookup_case_climate(
        NULL,
        data.table::data.table(source_id = "M1")
    ))

    # Multi-column table covering normal keys, NA keys, empty strings, literal
    # "NA", delimiter characters ("|", ":", "\r"), and non-character columns.
    climate <- data.table::data.table(
        source_id = c(
            "Model-A",
            "Model-A",
            NA_character_,
            "NA",
            "",
            "A|B:1",
            "A",
            NA_character_
        ),
        experiment_id = c(
            "ssp245",
            "ssp245",
            "ssp245",
            "ssp245",
            "ssp245",
            "C",
            "B:1|C",
            NA_character_
        ),
        period = c(
            "2050s",
            "2080s",
            "2050s",
            "2050s",
            "2050s",
            "2050s",
            "2050s",
            NA_character_
        ),
        year = c(2050L, 2080L, 2050L, 2050L, 2050L, 2050L, 2050L, NA_integer_),
        value = as.numeric(seq_len(8L))
    )

    # Multi-column key parity across all present rows + missing + tricky keys.
    by_multi <- c("source_id", "experiment_id", "period")
    idx_multi <- morph_planner__index_role_climate(climate, by_multi)
    test_cases <- data.table::data.table(
        source_id = c(
            "Model-A",
            "Model-A",
            NA_character_,
            "NA",
            "",
            "A|B:1",
            "A",
            NA_character_,
            "Absent"
        ),
        experiment_id = c(
            "ssp245",
            "ssp245",
            "ssp245",
            "ssp245",
            "ssp245",
            "C",
            "B:1|C",
            NA_character_,
            "ssp245"
        ),
        period = c(
            "2050s",
            "2080s",
            "2050s",
            "2050s",
            "2050s",
            "2050s",
            "2050s",
            NA_character_,
            "2050s"
        )
    )
    for (i in seq_len(nrow(test_cases))) {
        one_case <- test_cases[i]
        expect_identical(
            morph_planner__lookup_case_climate(idx_multi, one_case),
            morph_planner__filter_case_climate(climate, one_case, by_multi)
        )
    }

    # Single-column key parity including NA, "", literal "NA", and integer key.
    idx_single <- morph_planner__index_role_climate(climate, "source_id")
    for (val in c("Model-A", NA_character_, "NA", "", "Absent")) {
        one_case <- data.table::data.table(source_id = val)
        expect_identical(
            morph_planner__lookup_case_climate(idx_single, one_case),
            morph_planner__filter_case_climate(climate, one_case, "source_id")
        )
    }
    idx_int <- morph_planner__index_role_climate(climate, "year")
    for (yr in c(2050L, 2080L, NA_integer_, 2099L)) {
        one_case <- data.table::data.table(year = yr)
        expect_identical(
            morph_planner__lookup_case_climate(idx_int, one_case),
            morph_planner__filter_case_climate(climate, one_case, "year")
        )
    }

    # Partial case missing one of role_by columns falls back cleanly.
    partial_case <- data.table::data.table(source_id = "Model-A")
    expect_identical(
        morph_planner__lookup_case_climate(idx_multi, partial_case),
        morph_planner__filter_case_climate(climate, partial_case, by_multi)
    )

    # Empty role_by, NULL role_by, and absent role_by columns return all rows.
    for (empty_by in list(character(), NULL, "nonexistent_col")) {
        idx_all <- morph_planner__index_role_climate(climate, empty_by)
        got <- morph_planner__lookup_case_climate(idx_all, test_cases[1L])
        expect_identical(
            got,
            morph_planner__filter_case_climate(
                climate,
                test_cases[1L],
                empty_by
            )
        )
    }

    # 0-row climate table preserves schema and types across all key shapes.
    empty_climate <- climate[0L]
    for (by_shape in list(by_multi, "source_id", character())) {
        idx_empty <- morph_planner__index_role_climate(empty_climate, by_shape)
        expect_identical(
            morph_planner__lookup_case_climate(idx_empty, test_cases[1L]),
            morph_planner__filter_case_climate(
                empty_climate,
                test_cases[1L],
                by_shape
            )
        )
    }
})

test_that("morph_planner__assign_periods ignores extra period columns and preserves data.table output", {
    climate <- data.table::data.table(
        year = c(2050L, 2051L),
        value = c(299.5, 300.5)
    )
    periods_df <- data.frame(
        period = c(2050L, 2050L),
        year = c(2050L, 2051L),
        value = c(2, 2),
        stringsAsFactors = FALSE
    )
    assigned <- morph_planner__assign_periods(climate, periods_df)
    expect_true(data.table::is.data.table(assigned))
    expect_identical(assigned$value, c(299.5, 300.5))
    expect_identical(assigned$period, c(2050L, 2050L))
})

# vim: fdm=marker :
