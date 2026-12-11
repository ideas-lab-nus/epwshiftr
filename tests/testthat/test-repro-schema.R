# schema loading & pure Draft 2020-12 compliance {{{
test_that("SCHEMA_REPRO_SPEC and SCHEMA_REPRO_LOCK load and compile cleanly as pure Draft 2020-12", {
    expect_true(S7::S7_inherits(SCHEMA_REPRO_SPEC, SchemaDoc))
    expect_true(S7::S7_inherits(SCHEMA_REPRO_LOCK, SchemaDoc))
    expect_true(S7::S7_inherits(schema__compiled("REPRO_SPEC"), SchemaFlat))
    expect_true(S7::S7_inherits(schema__compiled("REPRO_LOCK"), SchemaFlat))

    for (file in c("spec.schema.json", "lock.schema.json")) {
        raw <- jsonlite::fromJSON(schema__extdata(file), simplifyVector = FALSE)
        expect_identical(
            raw[["$schema"]],
            "https://json-schema.org/draft/2020-12/schema",
            info = file
        )
        expect_false("x-schemate" %in% names(raw), info = file)
    }

    expect_false(
        "x-schemate" %in%
            names(to_json_schema(
                SCHEMA_REPRO_SPEC,
                representation = "json",
                extensions = FALSE
            ))
    )
    expect_false(
        "x-schemate" %in%
            names(to_json_schema(
                SCHEMA_REPRO_LOCK,
                representation = "json",
                extensions = FALSE
            ))
    )
})
# }}}

# valid fixtures across all 5 pipelines {{{
test_that("spec.schema.json and lock.schema.json validate all 5 pipelines directly, round-tripped, and minimal", {
    pipelines <- c(
        "future_epw",
        "extract_cmip6",
        "extract_era5",
        "reanalysis_epw",
        "aggregate_epw"
    )
    for (p in pipelines) {
        spec <- repro_test__spec(p)
        min_spec <- spec
        min_spec[[
            "$schema"
        ]] <- min_spec$external_references <- min_spec$control <- NULL
        expect_true(
            schema__validate_spec(spec, mode = "test", name = p),
            info = paste("spec direct:", p)
        )
        expect_true(
            schema__validate_spec(
                repro_test__json_roundtrip(spec),
                mode = "test",
                name = p
            ),
            info = paste("spec rt:", p)
        )
        expect_true(
            schema__validate_spec(min_spec, mode = "test", name = p),
            info = paste("spec minimal:", p)
        )

        lock <- repro_test__lock(p)
        min_lock <- lock
        min_lock[["$schema"]] <- min_lock$external_references <- NULL
        expect_true(
            schema__validate_lock(lock, mode = "test", name = p),
            info = paste("lock direct:", p)
        )
        expect_true(
            schema__validate_lock(
                repro_test__json_roundtrip(lock),
                mode = "test",
                name = p
            ),
            info = paste("lock rt:", p)
        )
        expect_true(
            schema__validate_lock(min_lock, mode = "test", name = p),
            info = paste("lock minimal:", p)
        )

        lock_parent <- lock
        lock_parent$parent_lock_sha256 <- repro_test__sha("b")
        lock_parent_null <- lock
        lock_parent_null["parent_lock_sha256"] <- list(NULL)
        expect_true(
            schema__validate_lock(lock_parent, mode = "test", name = p),
            info = paste("lock parent_lock_sha256:", p)
        )
        expect_true(
            schema__validate_lock(
                repro_test__json_roundtrip(lock_parent),
                mode = "test",
                name = p
            ),
            info = paste("lock parent_lock_sha256 rt:", p)
        )
        expect_true(
            schema__validate_lock(lock_parent_null, mode = "test", name = p),
            info = paste("lock parent_lock_sha256 null:", p)
        )
        expect_true(
            schema__validate_lock(
                repro_test__json_roundtrip(lock_parent_null),
                mode = "test",
                name = p
            ),
            info = paste("lock parent_lock_sha256 null rt:", p)
        )
    }
})
# }}}

# negative validation & security/portability boundaries {{{
test_that("spec.schema.json rejects absolute paths, runtime/credential keys, and invalid structures", {
    spec <- repro_test__spec("future_epw")
    bs <- rawToChar(as.raw(92L))
    abs_paths <- c(
        "/Users/alice/baselines/cq.epw",
        paste0(bs, bs, "server", bs, "share", bs, "cq.epw"),
        paste0(bs, "baselines", bs, "cq.epw"),
        "C:/baselines/cq.epw",
        paste0("C:", bs, "baselines", bs, "cq.epw")
    )
    for (ap in abs_paths) {
        bad <- spec
        bad$sites[[1L]]$epw_hint <- ap
        expect_false(
            schema__validate_spec(bad, mode = "test"),
            info = paste("epw_hint:", ap)
        )
    }
    for (k in c(
        "dir",
        "resume",
        "overwrite",
        "refresh",
        "dry_run",
        "background",
        "write_lock",
        "cds_key",
        "api_key",
        "token"
    )) {
        bad <- spec
        bad$control[[k]] <- "value"
        expect_false(
            schema__validate_spec(bad, mode = "test"),
            info = paste("forbidden control:", k)
        )
    }

    bad_cases <- list(
        version = modifyList(spec, list(schema_version = "2.0.0")),
        pipeline = modifyList(spec, list(pipeline = "unknown_pipeline")),
        extra = c(spec, list(secret_token = "abc")),
        future_no_tr = {
            x <- spec
            x$transforms <- NULL
            x
        },
        extract_tr = {
            x <- repro_test__spec("extract_cmip6")
            x$transforms <- list(list(method = "morph"))
            x
        },
        agg_no_agg = {
            x <- repro_test__spec("aggregate_epw")
            x$aggregate <- NULL
            x
        },
        agg_abs = {
            x <- repro_test__spec("aggregate_epw")
            x$sources$input_epws[[1L]]$path_hint <- "/abs/cq.epw"
            x
        },
        bad_sha = {
            x <- spec
            x$sites[[1L]]$epw_sha256 <- "NOT_A_SHA256"
            x
        },
        bad_lat = {
            x <- spec
            x$sites[[1L]]$lat <- 95
            x
        }
    )
    for (nm in names(bad_cases)) {
        expect_false(
            schema__validate_spec(bad_cases[[nm]], mode = "test"),
            info = nm
        )
    }
})

test_that("lock.schema.json rejects absolute paths, invalid hashes/timestamps/enums, and missing provenance", {
    lock <- repro_test__lock("future_epw")
    bs <- rawToChar(as.raw(92L))
    for (ap in c(
        "/abs/out.epw",
        paste0(bs, bs, "server", bs, "share", bs, "out.epw"),
        "D:/abs/out.epw",
        paste0("D:", bs, "abs", bs, "out.epw")
    )) {
        b1 <- lock
        b1$outputs[[1L]]$path_hint <- ap
        b2 <- lock
        b2$inputs$baseline_epws[[1L]]$path_hint <- ap
        expect_false(
            schema__validate_lock(b1, mode = "test"),
            info = paste("output path_hint:", ap)
        )
        expect_false(
            schema__validate_lock(b2, mode = "test"),
            info = paste("baseline path_hint:", ap)
        )
    }

    re_lock <- repro_test__lock("reanalysis_epw")
    agg_lock <- repro_test__lock("aggregate_epw")
    bad_qa <- {
        x <- lock
        x$outputs[[1L]]$qa$status <- "warning"
        x
    }
    bad_cases <- list(
        re_asset_abs = {
            x <- re_lock
            x$inputs$reanalysis$assets[[1L]]$filename_hint <- "/abs/era5.nc"
            x
        },
        agg_in_abs = {
            x <- agg_lock
            x$inputs$input_epws[[1L]]$filename_hint <- "C:/abs/2020.epw"
            x
        },
        upper_sha = {
            x <- lock
            x$spec_sha256 <- toupper(repro_test__sha("a"))
            x
        },
        bad_ts = {
            x <- lock
            x$created_at <- "2026-12-09 18:50:00"
            x
        },
        bad_pid = {
            x <- lock
            x$outputs[[1L]]$product_id <- "no-hash-segment"
            x
        },
        bad_acq = {
            x <- lock
            x$outputs[[1L]]$acquisition_status <- "done"
            x
        },
        bad_use = {
            x <- lock
            x$outputs[[1L]]$usability_status <- "ok"
            x
        },
        bad_qa = bad_qa,
        bad_weight = {
            x <- lock
            x$inputs$spatial_neighborhoods[[1L]]$corners[[1L]]$weight <- 1.5
            x
        },
        neg_size = {
            x <- lock
            x$outputs[[1L]]$file_size <- -1L
            x
        },
        re_no_in = {
            x <- re_lock
            x$inputs$reanalysis <- NULL
            x
        },
        re_no_opts = {
            x <- re_lock
            x$resolved_execution$reanalysis_options <- NULL
            x
        },
        agg_empty = {
            x <- agg_lock
            x$inputs$input_epws <- list()
            x
        },
        json_atype = {
            x <- lock
            x$outputs[[1L]]$artifact_type <- "json"
            x
        },
        bad_parent_sha = {
            x <- lock
            x$parent_lock_sha256 <- "not-a-sha256"
            x
        },
        upper_parent_sha = {
            x <- lock
            x$parent_lock_sha256 <- toupper(repro_test__sha("b"))
            x
        },
        int_parent_sha = {
            x <- lock
            x$parent_lock_sha256 <- 12345L
            x
        }
    )
    for (nm in names(bad_cases)) {
        expect_false(
            schema__validate_lock(bad_cases[[nm]], mode = "test"),
            info = nm
        )
    }

    for (p in c(
        "future_epw",
        "extract_cmip6",
        "extract_era5",
        "reanalysis_epw",
        "aggregate_epw"
    )) {
        bad_p <- repro_test__lock(p)
        bad_p$parent_lock_sha256 <- "not-a-valid-sha256"
        expect_false(
            schema__validate_lock(bad_p, mode = "test"),
            info = paste("bad parent_lock_sha256:", p)
        )
    }

    expect_error(
        shift_lock(list(), parent_lock_sha256 = "not-a-sha256"),
        "parent_lock_sha256"
    )
    expect_error(
        shift_lock(list(), parent_lock_sha256 = toupper(repro_test__sha("b"))),
        "parent_lock_sha256"
    )
    expect_error(
        shift_lock(list(), parent_lock_sha256 = 123L),
        "parent_lock_sha256"
    )
    expect_error(
        shift_lock(
            list(),
            parent_lock_sha256 = c(repro_test__sha("a"), repro_test__sha("b"))
        ),
        "parent_lock_sha256"
    )

    # Multi-site inputs$reanalysis$sites validation (positive & negative)
    re_multi <- re_lock
    re_multi$inputs$reanalysis$sites <- list(
        list(
            site_id = "chongqing",
            elevation_source = "era5_geopotential",
            elevation_m = 261.4,
            geopotential_asset_sha256 = repro_test__sha("3"),
            spatial = list(grid_lon = 106.5, grid_lat = 29.5)
        ),
        list(
            site_id = "guangzhou",
            elevation_source = "explicit",
            elevation_m = 42.0,
            geopotential_asset_sha256 = NULL,
            spatial = list(
                grid_lon = 113.25,
                grid_lat = 23.25,
                corners = list(list(role = "sw", weight = 1))
            )
        )
    )
    expect_true(schema__validate_lock(re_multi, mode = "test"))
    expect_true(schema__validate_lock(
        repro_test__json_roundtrip(re_multi),
        mode = "test"
    ))
    re_null <- re_lock
    re_null$inputs$reanalysis$sites <- NULL
    expect_true(schema__validate_lock(re_null, mode = "test"))

    site_bad <- list(
        missing_id = {
            x <- re_multi
            x$inputs$reanalysis$sites[[1L]]$site_id <- NULL
            x
        },
        bad_elev_src = {
            x <- re_multi
            x$inputs$reanalysis$sites[[1L]]$elevation_source <- "dem"
            x
        },
        bad_geo_sha = {
            x <- re_multi
            x$inputs$reanalysis$sites[[1L]]$geopotential_asset_sha256 <- "bad"
            x
        },
        extra_key = {
            x <- re_multi
            x$inputs$reanalysis$sites[[1L]]$extra_key <- "nope"
            x
        }
    )
    for (nm in names(site_bad)) {
        expect_false(
            schema__validate_lock(site_bad[[nm]], mode = "test"),
            info = nm
        )
    }

    expect_error(schema__validate_lock(bad_qa, mode = "assert", name = "lock"))
    expect_identical(
        schema__validate_lock(lock, mode = "assert", name = "lock"),
        lock
    )
})
# }}}

# conditional external Draft 2020-12 cross-validation {{{
repro_schema_test__external_validator <- function(spec_schema, lock_schema) {
    py <- Sys.which("python3")
    if (nzchar(py)) {
        has_js <- suppressWarnings(system2(
            py,
            c("-c", "from jsonschema import Draft202012Validator"),
            stdout = FALSE,
            stderr = FALSE
        ))
        if (identical(as.integer(has_js), 0L)) {
            py_code <- paste(
                "import json, sys",
                "from jsonschema import Draft202012Validator",
                "s = json.load(open(sys.argv[1], encoding='utf-8'))",
                "i = json.load(open(sys.argv[2], encoding='utf-8'))",
                "Draft202012Validator.check_schema(s)",
                "sys.exit(0 if Draft202012Validator(s).is_valid(i) else 1)",
                sep = "\n"
            )
            return(list(
                kind = "python-jsonschema",
                validate = function(kind, path) {
                    schema <- if (identical(kind, "spec")) {
                        spec_schema
                    } else {
                        lock_schema
                    }
                    identical(
                        as.integer(suppressWarnings(system2(
                            py,
                            c("-c", py_code, schema, path),
                            stdout = FALSE,
                            stderr = FALSE
                        ))),
                        0L
                    )
                }
            ))
        }
    }
    NULL
}

test_that("external Draft 2020-12 validator agrees with schemate on positive and negative fixtures", {
    ext <- repro_schema_test__external_validator(
        schema__extdata("spec.schema.json"),
        schema__extdata("lock.schema.json")
    )
    if (is.null(ext)) {
        skip(
            "No external JSON Schema Draft 2020-12 validator available (python3 jsonschema)."
        )
    }

    tmp <- withr::local_tempdir("repro-ext-schema-")
    write_inst <- function(obj, name) {
        p <- file.path(tmp, name)
        jsonlite::write_json(
            obj,
            path = p,
            auto_unbox = TRUE,
            null = "null",
            na = "null"
        )
        p
    }
    for (p in c(
        "future_epw",
        "extract_cmip6",
        "extract_era5",
        "reanalysis_epw",
        "aggregate_epw"
    )) {
        expect_true(
            ext$validate(
                "spec",
                write_inst(repro_test__spec(p), paste0("spec-", p, ".json"))
            ),
            info = paste(ext$kind, p)
        )
        expect_true(
            ext$validate(
                "lock",
                write_inst(repro_test__lock(p), paste0("lock-", p, ".json"))
            ),
            info = paste(ext$kind, p)
        )
        lock_p <- repro_test__lock(p)
        lock_p$parent_lock_sha256 <- repro_test__sha("b")
        expect_true(
            ext$validate(
                "lock",
                write_inst(lock_p, paste0("lock-parent-", p, ".json"))
            ),
            info = paste(ext$kind, "parent_lock_sha256:", p)
        )
    }

    bad_spec_abs <- {
        x <- repro_test__spec("future_epw")
        x$sites[[1L]]$epw_hint <- "/abs/path.epw"
        x
    }
    bad_spec_ctrl <- {
        x <- repro_test__spec("future_epw")
        x$control$cds_key <- "secret"
        x
    }
    bad_lock_abs <- {
        x <- repro_test__lock("future_epw")
        x$outputs[[1L]]$path_hint <- "/abs/out.epw"
        x
    }
    bad_lock_type <- {
        x <- repro_test__lock("future_epw")
        x$outputs[[1L]]$artifact_type <- "json"
        x
    }
    bad_lock_re <- {
        x <- repro_test__lock("reanalysis_epw")
        x$inputs$reanalysis <- NULL
        x
    }
    bad_lock_parent <- {
        x <- repro_test__lock("future_epw")
        x$parent_lock_sha256 <- "not-a-sha256"
        x
    }

    expect_false(ext$validate(
        "spec",
        write_inst(bad_spec_abs, "bad-spec-abs.json")
    ))
    expect_false(ext$validate(
        "spec",
        write_inst(bad_spec_ctrl, "bad-spec-ctrl.json")
    ))
    expect_false(ext$validate(
        "lock",
        write_inst(bad_lock_abs, "bad-lock-abs.json")
    ))
    expect_false(ext$validate(
        "lock",
        write_inst(bad_lock_type, "bad-lock-type.json")
    ))
    expect_false(ext$validate(
        "lock",
        write_inst(bad_lock_re, "bad-lock-re.json")
    ))
    expect_false(ext$validate(
        "lock",
        write_inst(bad_lock_parent, "bad-lock-parent.json")
    ))
})
# }}}

# vim: fdm=marker :
