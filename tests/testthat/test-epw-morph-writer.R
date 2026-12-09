test_that("morph_writer__materialize_epw() builds an EpwFile purely in memory", {
    template <- epw_file_read(get_cache_epw())
    orig_comment1 <- template$comment1()
    orig_tdb <- template$data()$dry_bulb_temperature

    hourly <- data.table::copy(template$data())
    hourly[, dry_bulb_temperature := dry_bulb_temperature + 2.5]
    # Add extra morph metadata columns and permute column order to verify
    # trimming and schema alignment without mutating caller data.
    hourly[, `:=`(
        source_id = "Model-A",
        experiment_id = "ssp585",
        variant_label = "r1i1p1f1",
        period = "2080s"
    )]
    data.table::setcolorder(hourly, rev(names(hourly)))
    caller_names_before <- as.character(names(hourly))

    spec <- morph_writer__template_spec(template)
    epw_out <- morph_writer__materialize_epw(
        epw_template = template,
        hourly_dt = hourly,
        header_options = list(
            design_conditions = "drop",
            ground_temperatures = "recalculate",
            typical_extreme_periods = "recalculate"
        ),
        case_label = "Model-A-ssp585-r1i1p1f1-2080s",
        template_spec = spec,
        copy_data = TRUE
    )

    expect_s3_class(epw_out, "EpwFile")
    expect_identical(names(hourly), caller_names_before)
    expect_identical(template$comment1(), orig_comment1)
    expect_equal(template$data()$dry_bulb_temperature, orig_tdb)

    expect_equal(
        epw_out$data()$dry_bulb_temperature,
        orig_tdb + 2.5,
        tolerance = 1e-6
    )
    expect_identical(names(epw_out$data()), spec$cols)
    expect_match(
        epw_out$comment1(),
        "Model-A-ssp585-r1i1p1f1-2080s",
        fixed = TRUE
    )
    expect_identical(epw_out$header("DESIGN CONDITIONS"), "0")
})

test_that("morph_writer__materialize_epw() validates template schema and row counts", {
    template <- epw_file_read(get_cache_epw())
    hourly <- data.table::copy(template$data())

    # Truncated hourly series fails with member identity context.
    expect_error(
        morph_writer__materialize_epw(
            epw_template = template,
            hourly_dt = hourly[1:24],
            sequence_id = "seq-1",
            weather_year = 2055L
        ),
        "has 24 rows; the template has"
    )

    # Missing required template column fails cleanly.
    bad_cols <- data.table::copy(hourly)
    bad_cols[, dry_bulb_temperature := NULL]
    expect_error(
        morph_writer__materialize_epw(
            epw_template = template,
            hourly_dt = bad_cols
        ),
        "missing EPW template column"
    )
})

test_that("morph_writer__target(), metadata helpers, and save_epw() work without a store", {
    case_row <- data.table::data.table(
        source_id = "EC-Earth3",
        experiment_id = "ssp370",
        variant_label = "r1i1p1f1",
        period = "2050s"
    )
    meta_case <- morph_writer__case_metadata_from_case(
        case_row,
        data.table::data.table(frequency = "mon", table_id = "Amon")
    )
    expect_identical(meta_case$source_id, "EC-Earth3")
    expect_identical(meta_case$frequency, "mon")
    expect_identical(meta_case$table_id, "Amon")

    meta_res <- morph_writer__case_metadata_from_result(case_row)
    expect_named(
        meta_res,
        c("source_id", "experiment_id", "variant_label", "period")
    )

    rep_row <- data.table::data.table(
        output_type = "representative_year",
        sequence_id = NA_character_,
        weather_year = NA_integer_
    )
    seq_row <- data.table::data.table(
        output_type = "multi_year",
        sequence_id = "realization/1",
        weather_year = 2061L
    )
    expect_identical(morph_writer__sequence_meta(rep_row), list())
    seq_meta <- morph_writer__sequence_meta(seq_row)
    expect_identical(
        seq_meta,
        list(sequence_id = "realization/1", weather_year = 2061L)
    )

    root <- withr::local_tempdir()
    sep_target <- morph_writer__target(
        meta = meta_res,
        sequence_meta = seq_meta,
        epw_stem = "SGP_Singapore",
        root = root,
        separate = TRUE
    )
    flat_target <- morph_writer__target(
        meta = meta_res,
        sequence_meta = list(),
        epw_stem = "SGP_Singapore",
        root = root,
        separate = FALSE
    )

    expect_identical(
        sep_target$display_label,
        "ssp370 | r1i1p1f1 | 2050s | realization/1 | 2061"
    )
    expect_match(sep_target$output_path, "realization-1")
    expect_identical(
        normalizePath(
            dirname(flat_target$output_path),
            winslash = "/",
            mustWork = FALSE
        ),
        normalizePath(root, winslash = "/", mustWork = FALSE)
    )
    expect_identical(
        basename(flat_target$output_path),
        "SGP_Singapore.EC-Earth3.ssp370.r1i1p1f1.2050s.epw"
    )

    template <- epw_file_read(get_cache_epw())
    epw_out <- morph_writer__materialize_epw(
        epw_template = template,
        hourly_dt = template$data(),
        case_label = flat_target$case_label
    )
    saved_path <- file.path(root, "nested", "dir", "future.epw")
    morph_writer__save_epw(epw_out, saved_path, overwrite = FALSE)
    expect_true(file.exists(saved_path))
    reloaded <- epw_file_read(saved_path)
    expect_identical(nrow(reloaded$data()), nrow(template$data()))
    expect_match(reloaded$comment1(), flat_target$case_label, fixed = TRUE)
})

test_that("morph_writer__validate_timeline() validates 8760/8784 calendars and aborts on corruption", {
    template <- epw_file_read(get_cache_epw())
    dt <- template$data()

    # Valid standard 8760-hour EPW (including TMYx-style mixed years by month).
    tmy_dt <- data.table::copy(dt)
    data.table::set(
        tmy_dt,
        j = "year",
        value = 1990L + as.integer(tmy_dt[["month"]])
    )
    res_std <- morph_writer__validate_timeline(tmy_dt)
    expect_identical(res_std$row_count, 8760L)
    expect_false(res_std$is_leap_year)
    expect_true(res_std$timeline_valid)

    # Valid 8784-hour leap-year EPW (inserting Feb 29 hours 1..24 after Feb 28).
    feb28_idx <- which(dt[["month"]] == 2L & dt[["day"]] == 28L)
    feb29 <- data.table::copy(dt[feb28_idx])
    data.table::set(feb29, j = "year", value = rep.int(2020L, 24L))
    data.table::set(feb29, j = "day", value = rep.int(29L, 24L))
    last_feb28 <- max(feb28_idx)
    leap_dt <- data.table::rbindlist(list(
        dt[seq_len(last_feb28)],
        feb29,
        dt[seq.int(last_feb28 + 1L, nrow(dt))]
    ))
    data.table::set(leap_dt, j = "year", value = rep.int(2020L, nrow(leap_dt)))
    res_leap <- morph_writer__validate_timeline(leap_dt)
    expect_identical(res_leap$row_count, 8784L)
    expect_true(res_leap$is_leap_year)

    # Wrong row count strictly aborts.
    expect_error(
        morph_writer__validate_timeline(dt[seq_len(8759L)]),
        "row count must be 8760"
    )

    # Duplicate / skipped hour strictly aborts.
    dup_hr <- data.table::copy(dt)
    data.table::set(dup_hr, i = 10L, j = "hour", value = 9L)
    expect_error(
        morph_writer__validate_timeline(dup_hr),
        "discontinuous or out of order"
    )

    # Swapped rows strictly abort.
    swapped <- data.table::copy(dt)
    swapped <- swapped[c(2L, 1L, seq.int(3L, nrow(swapped)))]
    expect_error(
        morph_writer__validate_timeline(swapped),
        "discontinuous or out of order"
    )

    # Missing year strictly aborts.
    na_yr <- data.table::copy(dt)
    data.table::set(na_yr, i = 5L, j = "year", value = NA_integer_)
    expect_error(
        morph_writer__validate_timeline(na_yr),
        "missing, non-finite, or non-integer"
    )
})

test_that("morph_writer__save_epw() produces lightweight QA without aborting on baseline sentinels or anomalies", {
    root <- withr::local_tempdir()
    base_epw <- epw_file_read(get_cache_epw())

    # 1. Baseline TMYx inherent missing sentinels must stay qa_status = "ok"
    # and never abort or trigger false abnormal replacement counts.
    tmyx_template <- base_epw$clone(deep = TRUE)
    tmyx_weather <- tmyx_template$data()
    data.table::set(
        tmyx_weather,
        j = "liquid_precip_depth",
        value = rep.int(999, nrow(tmyx_weather))
    )
    data.table::set(
        tmyx_weather,
        i = seq_len(100L),
        j = "total_sky_cover",
        value = rep.int(99L, 100L)
    )
    tmyx_template$set(tmyx_weather)

    # Simulate a backend that propagated baseline 999 precipitation as NA.
    morphed_tmyx <- data.table::copy(tmyx_weather)
    data.table::set(
        morphed_tmyx,
        j = "liquid_precip_depth",
        value = rep.int(NA_real_, nrow(morphed_tmyx))
    )
    tmyx_out <- morph_writer__materialize_epw(
        epw_template = tmyx_template,
        hourly_dt = morphed_tmyx,
        case_label = "tmyx-baseline-missing"
    )
    tmyx_saved <- morph_writer__save_epw(
        tmyx_out,
        file.path(root, "tmyx-clean.epw"),
        overwrite = FALSE,
        return_qa = TRUE
    )
    expect_true(file.exists(tmyx_saved$path))
    expect_identical(tmyx_saved$qa$qa_status, "ok")
    expect_true(isTRUE(tmyx_saved$qa$readback_verified))
    expect_identical(tmyx_saved$qa$row_count, 8760L)
    expect_identical(tmyx_saved$qa$summary$warning_count, 0L)
    expect_identical(tmyx_saved$qa$summary$abnormal_replaced_total, 0L)
    expect_identical(tmyx_saved$qa$summary$physical_anomaly_total, 0L)
    expect_identical(tmyx_saved$qa$summary$inherent_missing_total, 8860L)
    expect_identical(
        tmyx_saved$qa$fields$liquid_precip_depth$valid_hours,
        0L
    )
    expect_identical(
        tmyx_saved$qa$fields$liquid_precip_depth$missing_sentinel_hours,
        8760L
    )
    expect_identical(
        tmyx_saved$qa$fields$liquid_precip_depth$inherent_missing_hours,
        8760L
    )
    expect_identical(
        tmyx_saved$qa$fields$liquid_precip_depth$replaced_total_hours,
        0L
    )
    parsed_clean <- jsonlite::fromJSON(
        tmyx_saved$qa_json,
        simplifyVector = FALSE
    )
    expect_identical(parsed_clean$qa_status, "ok")
    expect_identical(length(parsed_clean$warnings), 0L)
    expect_identical(length(parsed_clean$abnormal_replacement), 0L)

    # 2. Injected NaN/Inf/out-of-range values and physical anomalies must NOT
    # abort write; they must be audited in the persisted QA summary.
    anomalous <- data.table::copy(base_epw$data())
    data.table::set(
        anomalous,
        i = c(1L, 2L, 3L),
        j = "dry_bulb_temperature",
        value = c(NaN, Inf, 88.5)
    )
    data.table::set(
        anomalous,
        i = c(10L, 11L),
        j = "global_horizontal_radiation",
        value = c(-25, -5)
    )
    # Physical checks on surviving valid values: dew point > dry bulb & RH > 100.
    data.table::set(
        anomalous,
        i = c(20L, 21L),
        j = "dew_point_temperature",
        value = anomalous[["dry_bulb_temperature"]][c(20L, 21L)] + 3.0
    )
    data.table::set(
        anomalous,
        i = c(30L, 31L, 32L),
        j = "relative_humidity",
        value = c(105, 108, 110)
    )
    anom_epw <- morph_writer__materialize_epw(
        epw_template = base_epw,
        hourly_dt = anomalous,
        case_label = "anomalous-loose-audit"
    )
    anom_saved <- morph_writer__save_epw(
        anom_epw,
        file.path(root, "anomalous.epw"),
        overwrite = FALSE,
        return_qa = TRUE
    )
    expect_true(file.exists(anom_saved$path))
    expect_identical(anom_saved$qa$qa_status, "warning")
    expect_true(isTRUE(anom_saved$qa$readback_verified))
    expect_identical(
        anom_saved$qa$summary$abnormal_replaced_nonfinite_total,
        2L
    )
    expect_identical(
        anom_saved$qa$summary$abnormal_replaced_out_of_range_total,
        3L
    )
    expect_identical(anom_saved$qa$summary$abnormal_replaced_total, 5L)
    expect_identical(
        anom_saved$qa$fields$dry_bulb_temperature$replaced_nonfinite_hours,
        2L
    )
    expect_identical(
        anom_saved$qa$fields$dry_bulb_temperature$replaced_out_of_range_hours,
        1L
    )
    expect_identical(
        anom_saved$qa$fields$global_horizontal_radiation$replaced_out_of_range_hours,
        2L
    )
    expect_identical(
        anom_saved$qa$physical_checks$dew_point_exceeds_dry_bulb,
        2L
    )
    expect_identical(
        anom_saved$qa$physical_checks$relative_humidity_out_of_range,
        3L
    )
    expect_identical(anom_saved$qa$summary$physical_anomaly_total, 5L)
    expect_identical(anom_saved$qa$summary$warning_count, 4L)
    parsed_anom <- jsonlite::fromJSON(
        anom_saved$qa_json,
        simplifyVector = FALSE
    )
    expect_identical(parsed_anom$qa_status, "warning")
    expect_identical(length(parsed_anom$warnings), 4L)
    expect_true(
        "dry_bulb_temperature" %in% names(parsed_anom$abnormal_replacement)
    )

    # 3. Corrupted timeline strictly aborts and never publishes an output file.
    bad_timeline <- base_epw$clone(deep = TRUE)
    bad_dt <- bad_timeline$data()
    data.table::set(bad_dt, i = 100L, j = "hour", value = 1L)
    bad_timeline$set(bad_dt)
    bad_path <- file.path(root, "broken-timeline.epw")
    expect_error(
        morph_writer__save_epw(bad_timeline, bad_path, overwrite = FALSE),
        "EPW timeline validation failed"
    )
    expect_false(file.exists(bad_path))

    # 4. Readback parse failure strictly aborts and never publishes an output file.
    rb_path <- file.path(root, "readback-fail.epw")
    testthat::with_mocked_bindings(
        expect_error(
            morph_writer__save_epw(tmyx_out, rb_path, overwrite = FALSE),
            "EPW readback verification failed"
        ),
        epw_file__readback_read = function(path) {
            cli::cli_abort("simulated disk truncation")
        },
        .package = "epwshiftr"
    )
    expect_false(file.exists(rb_path))
})

test_that("morph_writer__materialize_epw() audits pre-filled sentinels on valid baseline rows and integer NaN/Inf on missing baseline rows", {
    root <- withr::local_tempdir()
    base_epw <- epw_file_read(get_cache_epw())

    # Construct a baseline template with rows 1..3 missing in total_sky_cover
    # (99L), while dry_bulb_temperature and wind_speed are valid everywhere.
    template <- base_epw$clone(deep = TRUE)
    base_dt <- template$data()
    data.table::set(
        base_dt,
        i = 1:3,
        j = "total_sky_cover",
        value = c(99L, 99L, 99L)
    )
    template$set(base_dt)

    # Simulate:
    # - Pre-filled EPW sentinels on baseline-valid rows (as produced when a
    #   backend like daily morphing fills sentinels prior to EPW write).
    # - NaN and Inf in integer field total_sky_cover on baseline-missing rows
    #   (rows 1-2), alongside a propagated plain NA on row 3.
    morphed <- data.table::copy(base_dt)
    data.table::set(
        morphed,
        i = c(10L, 11L),
        j = "dry_bulb_temperature",
        value = c(99.9, 99.9)
    )
    data.table::set(
        morphed,
        i = 20L,
        j = "wind_speed",
        value = 999
    )
    sky_num <- as.numeric(morphed[["total_sky_cover"]])
    sky_num[1:3] <- c(NaN, Inf, NA_real_)
    data.table::set(morphed, j = "total_sky_cover", value = sky_num)

    # Must not emit integer coercion warnings for Inf in total_sky_cover.
    mat_epw <- expect_no_warning(
        morph_writer__materialize_epw(
            epw_template = template,
            hourly_dt = morphed,
            case_label = "sentinel-and-int-nonfinite"
        )
    )
    audit <- mat_epw$fill_audit()
    expect_s3_class(audit, "data.table")
    expect_identical(
        audit[epw_field == "dry_bulb_temperature", inherent_missing],
        0L
    )
    expect_identical(
        audit[epw_field == "dry_bulb_temperature", replaced_sentinel],
        2L
    )
    expect_identical(
        audit[epw_field == "dry_bulb_temperature", replaced_total],
        2L
    )
    expect_identical(audit[epw_field == "wind_speed", replaced_sentinel], 1L)
    expect_identical(audit[epw_field == "wind_speed", replaced_total], 1L)
    expect_identical(
        audit[epw_field == "total_sky_cover", inherent_missing],
        1L
    )
    expect_identical(
        audit[epw_field == "total_sky_cover", replaced_nonfinite],
        2L
    )
    expect_identical(audit[epw_field == "total_sky_cover", replaced_total], 2L)
    expect_identical(mat_epw$data()$total_sky_cover[1:3], c(99L, 99L, 99L))

    saved <- morph_writer__save_epw(
        mat_epw,
        file.path(root, "sentinel-and-int.epw"),
        overwrite = FALSE,
        return_qa = TRUE
    )
    expect_identical(saved$qa$qa_status, "warning")
    expect_true(isTRUE(saved$qa$readback_verified))
    expect_identical(saved$qa$summary$abnormal_replaced_nonfinite_total, 2L)
    expect_identical(saved$qa$summary$abnormal_replaced_sentinel_total, 3L)
    expect_identical(saved$qa$summary$abnormal_replaced_total, 5L)
    expect_identical(
        saved$qa$fields$dry_bulb_temperature$inherent_missing_hours,
        0L
    )
    expect_identical(
        saved$qa$fields$dry_bulb_temperature$replaced_total_hours,
        2L
    )
    expect_identical(
        saved$qa$fields$total_sky_cover$replaced_nonfinite_hours,
        2L
    )
    expect_identical(
        saved$qa$fields$total_sky_cover$inherent_missing_hours,
        1L
    )
})

test_that("daily-morphing pre-filled sentinels on baseline-valid rows surface as write-time QA warnings", {
    root <- withr::local_tempdir()
    base_epw <- epw_file_read(get_cache_epw())

    # Inject a single missing baseline GHI at daytime hour 12 while baseline
    # DHI and DNI at hour 12 remain valid; daily morphing fills GHI/DHI/DNI
    # with 9999 via epw_file_fill_abnormal() before write.
    epw_rad <- base_epw$clone(deep = TRUE)
    dt_rad <- data.table::copy(epw_rad$data())
    data.table::set(
        dt_rad,
        i = 12L,
        j = "global_horizontal_radiation",
        value = 9999
    )
    epw_rad$set(dt_rad)

    make_daily_clim <- function(years, tas_c) {
        vals <- list(
            tas = tas_c + 273.15,
            tasmin = tas_c - 3.0 + 273.15,
            tasmax = tas_c + 3.0 + 273.15,
            huss = 0.018,
            psl = 101000,
            rlds = 410,
            rsds = 200,
            sfcWind = 3.0,
            clt = 60.0,
            pr = 2.0 / 86400
        )
        units <- c(
            tas = "K",
            tasmin = "K",
            tasmax = "K",
            huss = "1",
            psl = "Pa",
            rlds = "W m-2",
            rsds = "W m-2",
            sfcWind = "m s-1",
            clt = "%",
            pr = "kg m-2 s-1"
        )
        data.table::rbindlist(lapply(years, function(yr) {
            dates <- seq(
                as.Date(sprintf("%04d-01-01", yr)),
                as.Date(sprintf("%04d-12-31", yr)),
                by = "day"
            )
            dates <- dates[format(dates, "%m-%d") != "02-29"]
            n_days <- length(dates)
            months <- as.integer(format(dates, "%m"))
            days <- as.integer(format(dates, "%d"))
            phase <- (seq_len(n_days) - 0.5) / n_days
            times <- as.POSIXct(
                paste0(format(dates, "%Y-%m-%d"), " 12:00:00"),
                tz = "UTC"
            )
            data.table::rbindlist(lapply(names(vals), function(v) {
                data.table::data.table(
                    variable_id = rep.int(v, n_days),
                    time = times,
                    year = rep.int(as.integer(yr), n_days),
                    month = months,
                    day = days,
                    cf_calendar = rep.int("365_day", n_days),
                    cf_year = rep.int(as.integer(yr), n_days),
                    cf_month = months,
                    cf_day = days,
                    cf_day_of_year = seq_len(n_days),
                    cf_year_days = rep.int(as.integer(n_days), n_days),
                    annual_phase = phase,
                    calendar = rep.int("365_day", n_days),
                    units = rep.int(units[[v]], n_days),
                    frequency = rep.int("day", n_days),
                    value = rep.int(as.numeric(vals[[v]]), n_days)
                )
            }))
        }))
    }

    res_daily <- suppressWarnings(morpher__run_context(morpher__context(
        climate = make_daily_clim(2050:2051, 29.0),
        recipe = transform__recipe(daily_transform(
            "epwshiftr",
            illuminance_model = "preserve"
        )),
        reference_climate = make_daily_clim(2015:2016, 27.0),
        epw = epw_rad
    )))
    expect_identical(res_daily$data$global_horizontal_radiation[[12L]], 9999)
    expect_identical(res_daily$data$diffuse_horizontal_radiation[[12L]], 9999)
    expect_identical(res_daily$data$direct_normal_radiation[[12L]], 9999)

    mat_daily <- morph_writer__materialize_epw(
        epw_template = epw_rad,
        hourly_dt = res_daily$data,
        case_label = "daily-morph-sentinel-audit"
    )
    saved_daily <- morph_writer__save_epw(
        mat_daily,
        file.path(root, "daily-morph-sentinel.epw"),
        overwrite = FALSE,
        return_qa = TRUE
    )
    # GHI hour 12 was already 9999 in baseline -> inherent_missing.
    expect_identical(
        saved_daily$qa$fields$global_horizontal_radiation$inherent_missing_hours,
        1L
    )
    expect_identical(
        saved_daily$qa$fields$global_horizontal_radiation$replaced_total_hours,
        0L
    )
    # DHI and DNI hour 12 were valid in baseline and became 9999 -> warning!
    expect_identical(
        saved_daily$qa$fields$diffuse_horizontal_radiation$inherent_missing_hours,
        0L
    )
    expect_identical(
        saved_daily$qa$fields$diffuse_horizontal_radiation$replaced_sentinel_hours,
        1L
    )
    expect_identical(
        saved_daily$qa$fields$diffuse_horizontal_radiation$replaced_total_hours,
        1L
    )
    expect_identical(
        saved_daily$qa$fields$direct_normal_radiation$inherent_missing_hours,
        0L
    )
    expect_identical(
        saved_daily$qa$fields$direct_normal_radiation$replaced_sentinel_hours,
        1L
    )
    expect_identical(
        saved_daily$qa$fields$direct_normal_radiation$replaced_total_hours,
        1L
    )
    expect_identical(saved_daily$qa$qa_status, "warning")
    expect_gte(saved_daily$qa$summary$abnormal_replaced_total, 2L)
})

test_that("morph_writer__qa_scalars() unpacks serialized QA JSON and handles empty, NA, and malformed inputs", {
    expected_names <- c(
        "qa_warning_count",
        "qa_abnormal_replaced",
        "qa_physical_issues"
    )

    empty_chr <- morph_writer__qa_scalars(character())
    expect_named(empty_chr, expected_names)
    expect_identical(empty_chr$qa_warning_count, integer())
    expect_identical(empty_chr$qa_abnormal_replaced, integer())
    expect_identical(empty_chr$qa_physical_issues, integer())

    empty_null <- morph_writer__qa_scalars(NULL)
    expect_named(empty_null, expected_names)
    expect_identical(
        lengths(empty_null),
        c(
            qa_warning_count = 0L,
            qa_abnormal_replaced = 0L,
            qa_physical_issues = 0L
        )
    )

    base_epw <- epw_file_read(get_cache_epw())
    clean_epw <- morph_writer__materialize_epw(
        epw_template = base_epw,
        hourly_dt = base_epw$data(),
        case_label = "qa-scalars-clean"
    )
    clean_qa <- morph_writer__qa_epw(
        clean_epw,
        fill_audit = clean_epw$fill_audit(),
        readback_verified = TRUE
    )
    clean_json <- morph_writer__qa_json(clean_qa)

    anom_dt <- data.table::copy(base_epw$data())
    data.table::set(
        anom_dt,
        i = c(1L, 2L),
        j = "dry_bulb_temperature",
        value = c(NaN, 85)
    )
    data.table::set(
        anom_dt,
        i = c(10L, 11L, 12L),
        j = "relative_humidity",
        value = c(105, 106, 107)
    )
    anom_epw <- morph_writer__materialize_epw(
        epw_template = base_epw,
        hourly_dt = anom_dt,
        case_label = "qa-scalars-warn"
    )
    anom_qa <- morph_writer__qa_epw(
        anom_epw,
        fill_audit = anom_epw$fill_audit(),
        readback_verified = TRUE
    )
    anom_json <- morph_writer__qa_json(anom_qa)

    partial_json <- '{"summary":{"warning_count":4}}'
    no_summary_json <- '{"qa_status":"ok"}'
    inputs <- c(
        clean_json,
        anom_json,
        NA_character_,
        "",
        "{malformed-json",
        no_summary_json,
        partial_json
    )
    unpacked <- morph_writer__qa_scalars(inputs)

    expect_named(unpacked, expected_names)
    expect_identical(
        unpacked$qa_warning_count,
        c(
            as.integer(clean_qa$summary$warning_count),
            as.integer(anom_qa$summary$warning_count),
            NA_integer_,
            NA_integer_,
            NA_integer_,
            NA_integer_,
            4L
        )
    )
    expect_identical(
        unpacked$qa_abnormal_replaced,
        c(
            as.integer(clean_qa$summary$abnormal_replaced_total),
            as.integer(anom_qa$summary$abnormal_replaced_total),
            NA_integer_,
            NA_integer_,
            NA_integer_,
            NA_integer_,
            NA_integer_
        )
    )
    expect_identical(
        unpacked$qa_physical_issues,
        c(
            as.integer(clean_qa$summary$physical_anomaly_total),
            as.integer(anom_qa$summary$physical_anomaly_total),
            NA_integer_,
            NA_integer_,
            NA_integer_,
            NA_integer_,
            NA_integer_
        )
    )
})

# vim: fdm=marker :
