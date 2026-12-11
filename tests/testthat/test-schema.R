# schema__load_lazy() {{{
test_that("schema__load_lazy() exposes standalone SchemaDoc constants", {
    expect_true(S7::S7_inherits(SCHEMA_QUERY, SchemaDoc))
    expect_true(S7::S7_inherits(SCHEMA_RESPONSE, SchemaDoc))
    expect_true(S7::S7_inherits(SCHEMA_RESULT_DATASET, SchemaDoc))
    expect_true(S7::S7_inherits(SCHEMA_RESULT_FILE, SchemaDoc))
    expect_true(S7::S7_inherits(SCHEMA_RESULT_AGGREGATION, SchemaDoc))
    expect_true(S7::S7_inherits(SCHEMA_ESG_DICT, SchemaDoc))
    expect_true(S7::S7_inherits(SCHEMA_DOWNLOADER_CONFIG, SchemaDoc))
    expect_true(S7::S7_inherits(SCHEMA_REPRO_SPEC, SchemaDoc))
    expect_true(S7::S7_inherits(SCHEMA_REPRO_LOCK, SchemaDoc))
})
# }}}
# compiled schema structure {{{
test_that("compiled package schemas expose expected fields", {
    binding_target <- function(node, key) {
        idx <- match(key, schema_flat__binding_names(node@exact))
        expect_false(is.na(idx), info = key)
        node@exact[[idx]]@target
    }

    expect_true(
        "parameter" %in%
            schema_flat__binding_names(schema__compiled("QUERY")@root@exact)
    )

    response_root <- schema__compiled("RESPONSE")@root
    expect_true(
        "params" %in%
            schema_flat__binding_names(
                binding_target(response_root, "responseHeader")@exact
            )
    )
    expect_true(
        "docs" %in%
            schema_flat__binding_names(
                binding_target(response_root, "response")@exact
            )
    )
    expect_true(
        "facet_fields" %in%
            schema_flat__binding_names(
                binding_target(response_root, "facet_counts")@exact
            )
    )

    dataset_root <- schema__compiled("RESULT_DATASET")@root
    expect_true(all(
        c("parameter", "response") %in%
            schema_flat__binding_names(dataset_root@exact)
    ))
    expect_true(all(
        c("response_header", "response_body", "facet_counts") %in%
            names(SCHEMA_RESULT_DATASET@defs)
    ))
    expect_true(
        "parameter" %in%
            schema_flat__binding_names(
                schema__compiled("RESULT_FILE")@root@exact
            )
    )
    expect_true(
        "parameter" %in%
            schema_flat__binding_names(
                schema__compiled("RESULT_AGGREGATION")@root@exact
            )
    )

    dict_root <- schema__compiled("ESG_DICT")@root
    expect_true(all(
        c("project", "profile", "payload") %in%
            schema_flat__binding_names(dict_root@exact)
    ))
    payload_branch <- binding_target(dict_root, "payload")@branches[[2L]]
    expect_true(all(
        c("vocab", "request") %in%
            schema_flat__binding_names(payload_branch@exact)
    ))

    dl_root <- schema__compiled("DOWNLOADER_CONFIG")@root
    expect_true(all(
        c(
            "schema_version",
            "manifest",
            "workers",
            "ssl_verifypeer",
            "connect_timeout",
            "node_policy"
        ) %in%
            schema_flat__binding_names(dl_root@exact)
    ))
    expect_true(
        "cooldown_after_failures" %in%
            schema_flat__binding_names(
                binding_target(dl_root, "node_policy")@exact
            )
    )
})
# }}}
# SCHEMA_DOWNLOADER_CONFIG {{{
test_that("SCHEMA_DOWNLOADER_CONFIG validates persistent downloader config", {
    config <- list(
        schema_version = "1.0.0",
        dest = tempdir(),
        temp = file.path(tempdir(), "downloads"),
        manifest = file.path(tempdir(), "manifest.duckdb"),
        retries = 3L,
        timeout = 3600L,
        ssl_verifypeer = TRUE,
        proxy = NULL,
        connect_timeout = 5L,
        useragent = "epwshiftr-test",
        cleanup = TRUE,
        workers = 0L,
        node_policy = list(
            cooldown_after_failures = 3L,
            cooldown_seconds = 3600L,
            history_ttl_seconds = 14L * 24L * 3600L,
            min_attempts = 2L
        )
    )

    expect_true(schema_validate(
        SCHEMA_DOWNLOADER_CONFIG,
        config,
        mode = "test",
        name = "downloader-config"
    ))

    bad <- config
    bad$retries <- -1L
    expect_false(schema_validate(
        SCHEMA_DOWNLOADER_CONFIG,
        bad,
        mode = "test",
        name = "bad-downloader-config"
    ))

    bad <- config
    bad$connect_timeout <- 0L
    expect_false(schema_validate(
        SCHEMA_DOWNLOADER_CONFIG,
        bad,
        mode = "test",
        name = "bad-downloader-config"
    ))
})
# }}}
# SCHEMA_RESULT_DATASET / SCHEMA_RESULT_FILE / SCHEMA_RESULT_AGGREGATION {{{
test_that("SCHEMA_RESULT_DATASET / SCHEMA_RESULT_FILE / SCHEMA_RESULT_AGGREGATION use local reusable definitions", {
    required_defs <- c(
        "index_node",
        "parameter",
        "parameter_type",
        "parameter_entry",
        "response",
        "response_header",
        "response_body",
        "response_docs",
        "facet_counts",
        "timestamp",
        "context",
        "context_query_url",
        "context_selection",
        "context_time_filter"
    )

    for (filename in c(
        "result-dataset.json",
        "result-file.json",
        "result-aggregation.json"
    )) {
        schema_file <- system.file(
            "extdata",
            "schema",
            filename,
            package = "epwshiftr",
            mustWork = TRUE
        )
        json <- jsonlite::fromJSON(
            schema_file,
            simplifyVector = TRUE,
            simplifyMatrix = FALSE
        )

        expect_named(
            json$fields,
            c("index_node", "parameter", "response", "context")
        )
        expect_identical(json$fields$index_node$`$ref`, "#/$defs/index_node")
        expect_identical(json$fields$parameter$`$ref`, "#/$defs/parameter")
        expect_identical(json$fields$response$`$ref`, "#/$defs/response")
        expect_identical(json$fields$context$`$ref`, "#/$defs/context")
        expect_true(all(required_defs %in% names(json[["$defs"]])))
        expect_false(any(
            c(
                "parameter_facet",
                "parameter_query",
                "parameter_control",
                "parameter_others"
            ) %in%
                names(json[["$defs"]])
        ))
    }
})
# }}}
# SCHEMA_QUERY {{{
test_that("SCHEMA_QUERY validates saved query JSON fixtures", {
    query_file <- test_path("_snaps", "query", "query_empty.json")
    query_json <- jsonlite::fromJSON(
        query_file,
        simplifyVector = TRUE,
        simplifyMatrix = FALSE
    )

    expect_true(schema_validate(
        SCHEMA_QUERY,
        query_json,
        mode = "test",
        name = query_file
    ))

    query_json$parameter <- "not a parameter list"
    expect_false(schema_validate(
        SCHEMA_QUERY,
        query_json,
        mode = "test",
        name = "bad-query"
    ))

    bad_file <- tempfile(fileext = ".json")
    jsonlite::write_json(query_json, bad_file, null = "null", auto_unbox = TRUE)
    expect_error(esg_query()$load(bad_file))
})
# }}}
# schema_test_response() {{{
# schema_test_response {{{
schema_test_response <- function(docs) {
    esgf_test__response(
        docs,
        timestamp = format.POSIXct(
            Sys.time(),
            digits = 6,
            tz = "UTC",
            format = "%Y-%m-%dT%H:%M:%S:%OS6Z"
        )
    )
}
# }}}
# }}}
# schema_test_result_json() {{{
# schema_test_result_json {{{
schema_test_result_json <- function(type, docs, context = NULL) {
    result <- list(
        index_node = "https://example.org",
        parameter = query_param__as_store(list(
            type = type,
            format = QUERY_PARAM__FORMAT_JSON
        ))$serialize(null = TRUE),
        response = schema_test_response(docs)
    )
    if (!is.null(context)) {
        result$context <- context
    }

    result
}
# }}}
# }}}
# schema_test_dataset_docs() {{{
# schema_test_dataset_docs {{{
schema_test_dataset_docs <- function() {
    data.frame(
        id = "dataset-1",
        size = 1,
        source_id = "source-a",
        check.names = FALSE
    )
}
# }}}
# }}}
# schema_test_file_docs() {{{
# schema_test_file_docs {{{
schema_test_file_docs <- function() {
    docs <- data.frame(
        id = "file-1",
        dataset_id = "dataset-1",
        size = 1,
        checksum = "abc",
        checksum_type = "SHA256",
        instance_id = "file-instance-1",
        master_id = "master-file-1",
        replica = FALSE,
        tracking_id = "hdl:21.14100/mock-file",
        title = "file.nc",
        version = 20260101L,
        data_node = "example.org",
        check.names = FALSE
    )
    docs$url <- I(list(c(
        "https://example.org/dods/file.nc.html|application/netcdf|OPENDAP",
        "https://example.org/file.nc|application/netcdf|HTTPServer"
    )))
    docs
}
# }}}
# }}}
# SCHEMA_RESULT_DATASET / SCHEMA_RESULT_FILE / SCHEMA_RESULT_AGGREGATION {{{
test_that("SCHEMA_RESULT_DATASET / SCHEMA_RESULT_FILE / SCHEMA_RESULT_AGGREGATION validate saved query result JSON fixtures", {
    skip_on_cran()
    result_file <- test_path("_snaps", "query-result", "dataset.json")
    dataset_json <- jsonlite::fromJSON(
        result_file,
        simplifyVector = TRUE,
        simplifyMatrix = FALSE
    )
    file_json <- schema_test_result_json("File", schema_test_file_docs())
    aggregation_json <- schema_test_result_json(
        "Aggregation",
        schema_test_file_docs()
    )

    expect_true(schema_validate(
        SCHEMA_RESULT_DATASET,
        dataset_json,
        mode = "test",
        name = result_file
    ))
    expect_true(schema_validate(
        SCHEMA_RESULT_FILE,
        file_json,
        mode = "test",
        name = "file-result"
    ))
    expect_true(schema_validate(
        SCHEMA_RESULT_AGGREGATION,
        aggregation_json,
        mode = "test",
        name = "aggregation-result"
    ))

    # Current bridge nodes may ignore `fields` and return these legitimate Solr
    # columns, which must remain distinct from arbitrary unknown saved fields.
    provider_json <- dataset_json
    provider_json$response$response$docs$datetime_stop <-
        "2100-12-31T23:59:59Z"
    provider_json$response$response$docs$geo <- "POINT (0 0)"
    provider_json$response$response$docs$mod_time <-
        "2026-07-24T00:00:00Z"
    expect_true(schema_validate(
        SCHEMA_RESULT_DATASET,
        provider_json,
        mode = "test",
        name = "current-provider-fields"
    ))
    expect_true(schema_validate(
        SCHEMA_RESPONSE,
        provider_json$response,
        mode = "test",
        name = "current-provider-response-fields"
    ))
    provider_file_json <- file_json
    provider_file_json$response$response$docs$datetime_stop <-
        "2100-12-31T23:59:59Z"
    provider_file_json$response$response$docs$geo <- "POINT (0 0)"
    provider_file_json$response$response$docs$mod_time <-
        "2026-07-24T00:00:00Z"
    expect_true(schema_validate(
        SCHEMA_RESULT_FILE,
        provider_file_json,
        mode = "test",
        name = "current-provider-file-fields"
    ))
    provider_aggregation_json <- aggregation_json
    provider_aggregation_json$response$response$docs <-
        provider_file_json$response$response$docs
    expect_true(schema_validate(
        SCHEMA_RESULT_AGGREGATION,
        provider_aggregation_json,
        mode = "test",
        name = "current-provider-aggregation-fields"
    ))

    expect_false(schema_validate(
        SCHEMA_RESULT_DATASET,
        file_json,
        mode = "test",
        name = "file-as-dataset"
    ))
    expect_false(schema_validate(
        SCHEMA_RESULT_FILE,
        aggregation_json,
        mode = "test",
        name = "aggregation-as-file"
    ))

    dataset_json$response$response$docs$not_a_solr_field <- seq_len(nrow(
        dataset_json$response$response$docs
    ))
    expect_false(schema_validate(
        SCHEMA_RESULT_DATASET,
        dataset_json,
        mode = "test",
        name = "bad-result"
    ))

    file_missing_required <- file_json
    file_missing_required$response$response$docs$dataset_id <- NULL
    expect_false(schema_validate(
        SCHEMA_RESULT_FILE,
        file_missing_required,
        mode = "test",
        name = "bad-file-result"
    ))

    aggregation_missing_required <- aggregation_json
    aggregation_missing_required$response$response$docs$title <- NULL
    expect_false(schema_validate(
        SCHEMA_RESULT_AGGREGATION,
        aggregation_missing_required,
        mode = "test",
        name = "bad-aggregation-result"
    ))

    empty_file_json <- schema_test_result_json(
        "File",
        schema_test_file_docs()[0L, ]
    )
    empty_file_json$response$response$docs <- data.frame()
    expect_true(schema_validate(
        SCHEMA_RESULT_FILE,
        empty_file_json,
        mode = "test",
        name = "empty-file-result"
    ))

    time_context <- list(
        time_filter = list(
            start = "2050-01-01T00:00:00Z",
            stop = "2050-12-31T23:59:59Z",
            method = "drs",
            unknown = "kept",
            total = 2L,
            selected = 1L,
            unknown_count = 0L
        )
    )
    file_with_context <- schema_test_result_json(
        "File",
        schema_test_file_docs(),
        context = time_context
    )
    expect_true(schema_validate(
        SCHEMA_RESULT_FILE,
        file_with_context,
        mode = "test",
        name = "file-result-context"
    ))
    file_with_context$context$time_filter$method <- "metadata"
    expect_false(schema_validate(
        SCHEMA_RESULT_FILE,
        file_with_context,
        mode = "test",
        name = "bad-result-context"
    ))

    query_url_context <- list(
        query_url = c(
            "https://example.org/search?page=1",
            "https://example.org/search?page=2"
        )
    )
    dataset_with_context <- schema_test_result_json(
        "Dataset",
        schema_test_dataset_docs(),
        context = query_url_context
    )
    expect_true(schema_validate(
        SCHEMA_RESULT_DATASET,
        dataset_with_context,
        mode = "test",
        name = "dataset-result-query-url-context"
    ))
    dataset_with_context$context$query_url[[1L]] <- NA_character_
    expect_false(schema_validate(
        SCHEMA_RESULT_DATASET,
        dataset_with_context,
        mode = "test",
        name = "bad-result-query-url-context"
    ))

    selection_context <- list(
        selection = list(
            source_count = 3L,
            source_num_found = 10L,
            source_indices = c(3L, 1L)
        )
    )
    aggregation_with_context <- schema_test_result_json(
        "Aggregation",
        schema_test_file_docs(),
        context = selection_context
    )
    expect_true(schema_validate(
        SCHEMA_RESULT_AGGREGATION,
        aggregation_with_context,
        mode = "test",
        name = "aggregation-result-selection-context"
    ))
    aggregation_with_context$context$selection$source_indices[[
        1L
    ]] <- NA_integer_
    expect_false(schema_validate(
        SCHEMA_RESULT_AGGREGATION,
        aggregation_with_context,
        mode = "test",
        name = "bad-result-selection-context-missing"
    ))
    aggregation_with_context <- schema_test_result_json(
        "Aggregation",
        schema_test_file_docs(),
        context = selection_context
    )
    aggregation_with_context$context$selection$source_count <- NULL
    expect_false(schema_validate(
        SCHEMA_RESULT_AGGREGATION,
        aggregation_with_context,
        mode = "test",
        name = "bad-result-selection-context-fields"
    ))

    bad_file <- tempfile(fileext = ".json")
    jsonlite::write_json(
        file_missing_required,
        bad_file,
        null = "null",
        auto_unbox = TRUE
    )
    expect_error(esg_result("file")$load(bad_file))

    bad_file <- tempfile(fileext = ".json")
    jsonlite::write_json(
        dataset_json,
        bad_file,
        null = "null",
        auto_unbox = TRUE
    )
    expect_error(esg_result()$load(bad_file))
})
# }}}
# SCHEMA_RESULT_DATASET {{{
test_that("SCHEMA_RESULT_DATASET validates local minimal results", {
    result_json <- schema_test_result_json(
        "Dataset",
        schema_test_dataset_docs()
    )

    expect_true(schema_validate(
        SCHEMA_RESULT_DATASET,
        result_json,
        mode = "test",
        name = "local-dataset-result"
    ))

    bad_file <- tempfile(fileext = ".json")
    result_json$response$response$docs$not_a_solr_field <- seq_len(nrow(
        result_json$response$response$docs
    ))
    jsonlite::write_json(
        result_json,
        bad_file,
        null = "null",
        auto_unbox = TRUE
    )
    expect_error(esg_result()$load(bad_file))
})
# }}}
# schema__compiled() {{{
test_that("schema__compiled() compiles each package schema once per process", {
    for (name in names(schema__compiled_documents)) {
        first <- schema__compiled(name)
        expect_true(
            S7::S7_inherits(first, SchemaFlat),
            info = name
        )
        # Reuse must return the stored object, not a recompiled copy.
        expect_identical(schema__compiled(name), first, info = name)
    }
})

test_that("schema__compiled() rejects unknown schema names", {
    expect_error(schema__compiled("NOT_A_SCHEMA"))
    expect_error(schema__compiled(NA_character_))
    expect_error(schema__compiled(c("QUERY", "ESG_DICT")))
})

test_that("compiled validation reports the same diagnostics as document validation", {
    skip_on_cran()
    # An empty list violates every package schema's required structure; the
    # message must not depend on whether the compiled form was cached.
    for (name in names(schema__compiled_documents)) {
        document <- get(schema__compiled_documents[[name]])
        expected <- schema_validate(
            document,
            list(),
            mode = "check",
            name = "payload"
        )
        actual <- schema_validate(
            schema__compiled(name),
            list(),
            mode = "check",
            name = "payload"
        )
        expect_identical(actual, expected, info = name)
        expect_type(actual, "character")
    }
})

test_that("a failed compilation is not cached and can be retried", {
    saved <- as.list(schema__compiled_cache, all.names = TRUE)
    withr::defer({
        rm(
            list = ls(schema__compiled_cache, all.names = TRUE),
            envir = schema__compiled_cache
        )
        list2env(saved, envir = schema__compiled_cache)
    })
    rm(
        list = ls(schema__compiled_cache, all.names = TRUE),
        envir = schema__compiled_cache
    )

    with_mocked_bindings(
        expect_error(schema__compiled("QUERY"), "compile failed"),
        schema_flat__compile = function(x) stop("compile failed")
    )
    expect_false(exists(
        "QUERY",
        envir = schema__compiled_cache,
        inherits = FALSE
    ))

    # Outside the mock the real compiler runs, so the same name now succeeds and
    # the completed result is stored.
    compiled <- schema__compiled("QUERY")
    expect_true(S7::S7_inherits(compiled, SchemaFlat))
    expect_identical(
        get("QUERY", envir = schema__compiled_cache, inherits = FALSE),
        compiled
    )
})
# }}}
# JSON Schema (Draft 2020-12) bridge {{{
test_that("JSON Schema Draft 2020-12 import, compile, and validate work end-to-end", {
    js_text <- '{
      "$schema": "https://json-schema.org/draft/2020-12/schema",
      "$id": "https://epwshiftr.example/schemas/workflow-spec.json",
      "title": "Workflow Spec",
      "description": "Minimal Draft 2020-12 test schema.",
      "$defs": {
        "non_empty_id": {
          "type": "string",
          "minLength": 1,
          "pattern": "^[a-z0-9_-]+$"
        },
        "site_item": {
          "type": "object",
          "required": ["id", "lat", "lon"],
          "properties": {
            "id": { "$ref": "#/$defs/non_empty_id" },
            "lat": { "type": "number", "minimum": -90, "maximum": 90 },
            "lon": { "type": "number", "minimum": -180, "maximum": 180 }
          },
          "additionalProperties": false
        }
      },
      "type": "object",
      "required": ["schema_version", "run_id", "pipeline", "sites"],
      "properties": {
        "schema_version": { "const": "1.0.0" },
        "run_id": { "$ref": "#/$defs/non_empty_id" },
        "pipeline": { "type": "string", "enum": ["future_epw", "extract"] },
        "note": { "type": ["string", "null"] },
        "tags": {
          "type": "array",
          "items": { "type": "string", "minLength": 1 },
          "minItems": 1,
          "maxItems": 4,
          "uniqueItems": true
        },
        "bounds": {
          "type": "array",
          "prefixItems": [
            { "type": "integer", "minimum": 1950 },
            { "type": "integer", "maximum": 2100 }
          ],
          "items": false
        },
        "sites": {
          "type": "array",
          "minItems": 1,
          "items": { "$ref": "#/$defs/site_item" }
        },
        "selector": {
          "oneOf": [
            {
              "type": "object",
              "required": ["kind", "ssp"],
              "properties": {
                "kind": { "const": "cmip6" },
                "ssp": { "type": "string", "enum": ["ssp245", "ssp585"] }
              },
              "additionalProperties": false
            },
            {
              "type": "object",
              "required": ["kind", "dataset"],
              "properties": {
                "kind": { "const": "era5" },
                "dataset": { "type": "string", "minLength": 1 }
              },
              "additionalProperties": false
            }
          ]
        },
        "excluded": {
          "allOf": [
            { "type": "string", "minLength": 1 },
            { "not": { "const": "forbidden" } }
          ]
        }
      },
      "additionalProperties": false
    }'

    doc_auto <- schema_read(js_text)
    doc_explicit <- schema_read(js_text, format = "json_schema")
    expect_true(S7::S7_inherits(doc_auto, SchemaDoc))
    expect_identical(as.list(doc_auto), as.list(doc_explicit))
    expect_setequal(names(doc_auto@defs), c("non_empty_id", "site_item"))

    flat <- schema_flatten(doc_auto)
    expect_true(S7::S7_inherits(flat, SchemaFlat))

    good <- list(
        schema_version = "1.0.0",
        run_id = "run_01",
        pipeline = "future_epw",
        note = NULL,
        tags = c("baseline", "qc"),
        bounds = list(2020L, 2050L),
        sites = list(
            list(id = "site_a", lat = 29.56, lon = 106.55)
        ),
        selector = list(kind = "cmip6", ssp = "ssp585"),
        excluded = "allowed"
    )
    expect_true(schema_validate(flat, good, mode = "test", name = "spec"))
    expect_identical(
        schema_validate(flat, good, mode = "assert", name = "spec"),
        good
    )

    # Validation error paths
    bad_const <- good
    bad_const$schema_version <- "2.0.0"
    expect_false(schema_validate(flat, bad_const, mode = "test", name = "spec"))

    bad_pattern <- good
    bad_pattern$run_id <- "INVALID SPACE"
    msg_pat <- schema_validate(flat, bad_pattern, mode = "check", name = "spec")
    expect_type(msg_pat, "character")
    expect_match(msg_pat, "spec\\$run_id")

    bad_extra <- good
    bad_extra$unexpected <- TRUE
    msg_extra <- schema_validate(flat, bad_extra, mode = "check", name = "spec")
    expect_match(msg_extra, "unexpected")

    bad_bounds <- good
    bad_bounds$sites[[1L]]$lat <- 120
    msg_lat <- schema_validate(flat, bad_bounds, mode = "check", name = "spec")
    expect_match(msg_lat, "spec\\$sites\\[\\[1\\]\\]\\$lat")

    bad_unique <- good
    bad_unique$tags <- c("dup", "dup")
    expect_false(schema_validate(
        flat,
        bad_unique,
        mode = "test",
        name = "spec"
    ))

    bad_tuple <- good
    bad_tuple$bounds <- list(2020L, 2050L, 2080L)
    expect_false(schema_validate(flat, bad_tuple, mode = "test", name = "spec"))

    bad_oneof <- good
    bad_oneof$selector <- list(kind = "cmip6", dataset = "era5-single-levels")
    msg_oneof <- schema_validate(flat, bad_oneof, mode = "check", name = "spec")
    expect_match(msg_oneof, "failed `one`")

    bad_not <- good
    bad_not$excluded <- "forbidden"
    msg_not <- schema_validate(flat, bad_not, mode = "check", name = "spec")
    expect_match(msg_not, "forbidden branch")
})

test_that("JSON Schema Draft 2020-12 supports representation = 'r' vs 'json' and empty objects", {
    arr_js <- list(
        `$schema` = "https://json-schema.org/draft/2020-12/schema",
        type = "object",
        required = list("tags", "meta"),
        properties = list(
            tags = list(
                type = "array",
                items = list(type = "string", minLength = 1L)
            ),
            meta = list(
                type = "object",
                additionalProperties = list(type = "string")
            )
        ),
        additionalProperties = FALSE
    )

    r_doc <- from_json_schema(arr_js, representation = "r")
    json_doc <- from_json_schema(arr_js, representation = "json")

    empty_obj <- stats::setNames(list(), character())
    expect_true(schema_validate(
        r_doc,
        list(tags = c("alpha", "beta"), meta = empty_obj),
        mode = "test"
    ))
    expect_false(schema_validate(
        r_doc,
        list(tags = list("alpha", "beta"), meta = empty_obj),
        mode = "test"
    ))
    # Plain unnamed list() fails `type: "object"` (`keys$type = "named"`).
    expect_false(schema_validate(
        r_doc,
        list(tags = c("alpha"), meta = list()),
        mode = "test"
    ))

    # `representation = "json"` matches jsonlite::fromJSON(..., simplifyVector = FALSE)
    parsed <- jsonlite::fromJSON(
        '{"tags": ["alpha"], "meta": {}}',
        simplifyVector = FALSE
    )
    expect_true(schema_validate(json_doc, parsed, mode = "test"))
    expect_true(schema_validate(
        json_doc,
        list(tags = list(), meta = empty_obj),
        mode = "test"
    ))
    expect_false(schema_validate(
        json_doc,
        list(tags = c("alpha", "beta"), meta = empty_obj),
        mode = "test"
    ))
})

test_that("JSON Schema Draft 2020-12 export, write, and round-trip obey zero-noise and extensions modes", {
    pure_doc <- schema_doc(list(
        check = list(kind = "list"),
        keys = list(
            type = "named",
            must.include = "id",
            subset.of = c("id", "tags")
        ),
        fields = list(
            id = list(check = list(kind = "int", lower = 1L)),
            tags = list(
                check = list(
                    kind = "character",
                    any.missing = FALSE,
                    unique = TRUE
                )
            )
        )
    ))

    exported <- to_json_schema(
        pure_doc,
        id = "https://epwshiftr.example/schemas/pure.json",
        title = "Pure Schema"
    )
    expect_identical(
        exported[["$schema"]],
        "https://json-schema.org/draft/2020-12/schema"
    )
    expect_false("x-schemate" %in% names(exported))
    expect_true(is.list(exported$required) && is.null(names(exported$required)))

    out_path <- tempfile(fileext = ".json")
    withr::defer(unlink(out_path))
    schema_write(
        pure_doc,
        out_path,
        format = "json_schema",
        title = "Pure Schema"
    )

    raw_json <- jsonlite::fromJSON(out_path, simplifyVector = FALSE)
    expect_true(is.list(raw_json$required) && length(raw_json$required) == 1L)

    restored <- schema_read(out_path)
    expect_identical(as.list(restored), as.list(pure_doc))
    expect_true(schema_validate(
        restored,
        list(id = 1L, tags = c("a", "b")),
        mode = "test"
    ))
    expect_false(schema_validate(
        restored,
        list(id = 0L, tags = c("a", "b")),
        mode = "test"
    ))

    # R-specific schema: lossless with extensions = TRUE, strict error with extensions = FALSE
    r_doc <- schema_doc(list(
        version = "1.0.0",
        check = list(kind = "list"),
        keys = list(type = "named", must.include = c("tbl", "a", "b")),
        fields = list(
            tbl = list(
                check = list(kind = "data_frame", min.rows = 1L),
                fields = list(
                    x = list(check = list(kind = "double", any.missing = FALSE))
                )
            )
        ),
        groups = list(
            schema_group(
                c("a", "b"),
                schema_check("string", min.chars = 1L)
            )
        )
    ))

    js_ext <- to_json_schema(r_doc, extensions = TRUE)
    expect_true("x-schemate" %in% names(js_ext))
    expect_identical(
        as.list(from_json_schema(js_ext, extensions = TRUE)),
        as.list(r_doc)
    )

    pure_import <- from_json_schema(js_ext, extensions = FALSE)
    expect_null(pure_import@version)

    expect_error(
        to_json_schema(r_doc, extensions = FALSE),
        "extensions = FALSE"
    )
})

test_that("JSON Schema Draft 2020-12 import rejects unsupported keywords and invalid schemas loudly", {
    expect_error(
        from_json_schema(list(
            `$schema` = "http://json-schema.org/draft-07/schema#",
            type = "object"
        )),
        "Unsupported `\\$schema`"
    )

    for (bad_schema in list(
        list(type = "string", format = "date-time"),
        list(
            type = "object",
            `if` = list(type = "object"),
            `then` = list(type = "object")
        ),
        list(type = "object", unevaluatedProperties = FALSE),
        list(type = "integer", multipleOf = 2L),
        list(type = "number", exclusiveMinimum = 0),
        list(type = "object", dependentRequired = list(a = list("b")))
    )) {
        expect_error(
            from_json_schema(bad_schema),
            "Unsupported JSON Schema keyword"
        )
    }

    expect_error(
        schema_read('{"type": "object", "check": {"kind": "list"}}'),
        "Cannot auto-detect schema format"
    )

    expect_error(
        from_json_schema(list(
            `$defs` = list(a = list(type = "string")),
            `$ref` = "#/$defs/a",
            minLength = 1L
        )),
        "sibling validation keyword"
    )

    expect_error(
        from_json_schema(list(`$ref` = "https://example.org/other.json")),
        "only local `#/\\$defs/<name>`"
    )

    expect_error(
        from_json_schema(list(
            type = "object",
            patternProperties = list("^x_" = list(type = "string")),
            additionalProperties = FALSE
        )),
        "cannot be combined with `patternProperties`"
    )

    expect_error(
        from_json_schema(
            list(
                type = "array",
                items = list(type = "string"),
                uniqueItems = TRUE
            ),
            representation = "json"
        ),
        "uniqueItems"
    )

    expect_error(
        from_json_schema(list(type = "array", items = TRUE)),
        "items: true"
    )
})
# }}}

# vim: fdm=marker :
