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

# vim: fdm=marker :
