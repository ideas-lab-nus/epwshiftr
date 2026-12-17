#' @include store.R weather-transform.R epw-morph-context.R backend-original-morphing.R utils.R epw-morph-store.R epw-morph-planner.R epw-morph-writer.R
NULL

# Store-native EPW morpher
#' Create an EPW morpher
#'
#' @param store An `EsgStore` object.
#' @param epw Baseline EPW path, internal `EpwFile`, or an external object
#'   inheriting from `"Epw"`.
#' @param site_id Optional site identifier.
#' @param transform A reusable weather transformation created by
#'   [monthly_transform()], [daily_transform()], or [hourly_transform()].
#' @param label Optional source label.
#'
#' @return An `EpwMorpher` object.
#' @keywords internal
# epw_morpher {{{
epw_morpher <- function(
    store,
    epw,
    site_id = NULL,
    transform = monthly_transform("original_morphing"),
    label = NULL
) {
    EpwMorpher$new(
        store = store,
        epw = epw,
        site_id = site_id,
        transform = transform,
        label = label
    )
}
# }}}

# Forward reporter events when an optional workflow reporter is attached.
# morpher__report {{{
morpher__report <- function(reporter, method, ...) {
    if (!is.null(reporter)) {
        do.call(reporter[[method]], list(...))
    }
    invisible(NULL)
}
# }}}

# Compute a deterministic output_id from morph_id, case/result identity, and path.
# morpher__epw_output_id {{{
morpher__epw_output_id <- function(
    morph_id,
    output_type,
    case_id,
    result_id,
    id_path
) {
    key <- if (identical(output_type, "representative_year")) {
        case_id
    } else {
        result_id
    }
    state__hash(morph_id, key, id_path)
}
# }}}

# Build a canonical artifact registration spec for one written or reused EPW file.
# morpher__epw_artifact_spec {{{
morpher__epw_artifact_spec <- function(
    morph_id,
    case_id,
    result_id,
    qa_status,
    readback_verified,
    spec_path,
    direct_external,
    meta_fields,
    exp_sha = NULL,
    exp_size = NULL
) {
    spec <- list(
        kind = "output",
        path = spec_path,
        role = "output",
        project = "CMIP6",
        metadata = c(
            list(
                morph_id = morph_id,
                case_id = case_id,
                result_id = result_id,
                qa_status = qa_status,
                readback_verified = isTRUE(readback_verified)
            ),
            meta_fields
        )
    )
    if (isTRUE(direct_external)) {
        spec$storage_state <- "external"
        spec$checksum <- exp_sha
        spec$size <- exp_size
    }
    spec
}
# }}}

# EpwMorpher
#' Store-native EPW morpher
#'
#' @description
#' `EpwMorpher` consumes completed `EsgStore` extraction outputs and creates
#' future EPW files through a store-backed morphing workflow.
#'
#' @author Hongyuan Jia
#' @name EpwMorpher
#' @keywords internal
# EpwMorpher {{{
EpwMorpher <- R6::R6Class(
    "EpwMorpher",
    lock_class = TRUE,
    lock_objects = FALSE,
    public = list(
        #' @description
        #' Create an EPW morpher.
        #'
        #' @param store An `EsgStore` object.
        #' @param epw Baseline EPW path, internal `EpwFile`, or an external
        #'   object inheriting from `"Epw"`.
        #' @param site_id Optional site identifier.
        #' @param transform A reusable weather transformation created by a
        #'   scale-specific transform constructor.
        #' @param label Optional source label.
        # initialize {{{
        initialize = function(
            store,
            epw,
            site_id = NULL,
            transform = monthly_transform("original_morphing"),
            label = NULL
        ) {
            if (!S7::S7_inherits(transform, WeatherTransformSpec)) {
                cli::cli_abort(
                    "{.arg transform} must be a {.cls WeatherTransformSpec}."
                )
            }
            if (!inherits(store, "EsgStore")) {
                cli::cli_abort("`store` must be an {.cls EsgStore} object.")
            }
            store__check_open(store)
            private$store <- store
            private$transform <- transform
            private$recipe <- transform__recipe(transform)
            checkmate::assert_string(site_id, null.ok = TRUE)
            checkmate::assert_string(label, null.ok = TRUE)
            private$site_id <- site_id
            private$label <- label

            private$register_epw(epw)
            self
        },
        # }}}

        #' @description
        #' Return transform-required CMIP variable IDs.
        # required_variables {{{
        required_variables = function() {
            epw_morph_variables(private$recipe)
        },
        # }}}

        #' @description
        #' Preflight EPW morphing inputs without writing store state.
        #'
        #' @param plan_id Optional extraction plan IDs.
        #' @param periods Optional period table from `epw_morph_periods()`.
        #' @param reference_plan_id Optional reference extraction plan IDs for
        #'   change-factor backends.
        #' @param reference_periods Optional reference period table from
        #'   `epw_morph_periods()`.
        #' @param summary_id Optional climate summary ID.
        #' @param reference_summary_id Optional reference climate summary ID for
        #'   change-factor backends.
        #' @param observed_plan_id Optional observed-weather extraction plan
        #'   IDs.
        #' @param observed_periods Optional observed-weather period table.
        #' @param observed_summary_id Optional observed-weather summary ID.
        #' @param baseline_id Optional baseline summary ID.
        #' @param by Climate grouping columns.
        #' @param strict Whether required-data issues are errors.
        # preflight {{{
        preflight = function(
            plan_id = NULL,
            periods = NULL,
            reference_plan_id = NULL,
            reference_periods = NULL,
            summary_id = NULL,
            reference_summary_id = NULL,
            observed_plan_id = NULL,
            observed_periods = NULL,
            observed_summary_id = NULL,
            baseline_id = NULL,
            by = c("source_id", "experiment_id", "variant_label", "period"),
            strict = TRUE
        ) {
            morph_planner__assert_plan_args(
                plan_id = plan_id,
                periods = periods,
                reference_plan_id = reference_plan_id,
                reference_periods = reference_periods,
                observed_plan_id = observed_plan_id,
                observed_periods = observed_periods,
                summary_id = summary_id,
                reference_summary_id = reference_summary_id,
                observed_summary_id = observed_summary_id,
                baseline_id = baseline_id,
                by = by,
                strict = strict,
                require_any = TRUE
            )
            reference_supplied <- !is.null(reference_plan_id) ||
                !is.null(reference_summary_id)
            observed_supplied <- !is.null(observed_plan_id) ||
                !is.null(observed_summary_id)
            extraction_roles <- list(
                list(plan_id, periods, "model_future"),
                list(reference_plan_id, reference_periods, "model_historical"),
                list(observed_plan_id, observed_periods, "observed_reference")
            )
            extraction_diags <- lapply(extraction_roles, function(role) {
                if (is.null(role[[1L]])) {
                    return(morpher__empty_diagnostics())
                }
                private$preflight_extraction(
                    role[[1L]],
                    role[[2L]],
                    strict = strict,
                    input_role = role[[3L]]
                )
            })
            morpher__bind_diagnostics(
                extraction_diags,
                private$preflight_role_summaries(
                    summary_id,
                    reference_summary_id,
                    observed_summary_id,
                    by,
                    strict = strict
                ),
                morph_planner__reference_role_diagnostics(
                    private$recipe,
                    reference_supplied,
                    observed_supplied,
                    mode = "plan"
                ),
                private$preflight_baseline(baseline_id, strict = strict)
            )
        },
        # }}}

        #' @description
        #' Summarise extracted climate data by period and month.
        #'
        #' @param input_role Source role used to validate raw variables and
        #'   frequencies, one of `model_future`, `model_historical`, or
        #'   `observed_reference`. Workflow calls select this automatically.
        #'
        #' @param plan_id Extraction plan IDs.
        #' @param periods Period table from `epw_morph_periods()`.
        #' @param strict Whether incomplete extraction coverage is an error.
        #' @param overwrite Whether to replace existing rows for this summary.
        # summarise_climate {{{
        summarise_climate = function(
            plan_id,
            periods,
            strict = TRUE,
            overwrite = FALSE,
            input_role = "model_future"
        ) {
            morph_planner__assert_id_vec(plan_id, null_ok = FALSE)
            morph_planner__assert_periods(periods)
            checkmate::assert_flag(strict)
            checkmate::assert_flag(overwrite)
            checkmate::assert_choice(
                input_role,
                c("model_future", "model_historical", "observed_reference")
            )
            diagnostics <- private$preflight_extraction(
                plan_id,
                periods,
                strict = strict,
                input_role = input_role
            )
            if (isTRUE(strict)) {
                morpher__abort_diagnostics(
                    diagnostics,
                    "Cannot summarise climate data because selected extraction plans have blocking issues."
                )
            }

            summary_id <- private$summary_id(
                plan_id,
                periods,
                input_role = input_role
            )
            current_summary <- morph_store__summary_rows(
                private$store,
                summary_id
            )
            current_usable <- nrow(current_summary) &&
                all(
                    c("years_json", "lon", "lat") %in% names(current_summary)
                ) &&
                all(
                    !is.na(current_summary$years_json) &
                        nzchar(current_summary$years_json)
                )
            if (!isTRUE(overwrite) && isTRUE(current_usable)) {
                return(current_summary)
            }

            periods <- data.table::as.data.table(data.table::copy(periods))
            data.table::set(
                periods,
                j = "year",
                value = as.integer(periods[["year"]])
            )
            load_years <- if (!is.null(private$workflow_cache)) {
                morph_planner__target_years(
                    periods,
                    private$recipe
                )$target_years
            } else {
                collapse::funique(
                    collapse::na_rm(periods[["year"]]),
                    sort = FALSE
                )
            }
            climate <- private$read_extraction_cached(
                plan_id,
                empty_message = "No extraction results were found for the selected plan IDs.",
                ensure_units = TRUE,
                years = load_years
            )
            climate <- morpher__resolve_calendar_columns(climate, month = TRUE)
            period_years <- periods[,
                .(
                    years_json = morpher__json(as.integer(sort(unique(year))))
                ),
                by = "period"
            ]
            climate <- morph_planner__assign_periods(climate, periods)
            if (!nrow(climate)) {
                cli::cli_abort(
                    "No extracted climate rows matched the supplied EPW morphing periods."
                )
            }
            source_plan_ids <- sort(state__chr_nonempty(unique(
                climate$plan_id
            )))

            rows <- morph_planner__stat_rows(
                climate,
                climate_aggregate = climate_agg__for_role(
                    private$climate_aggregate(),
                    role = input_role,
                    available_years = periods[["year"]]
                )
            )
            rows <- collapse::join(
                rows,
                period_years,
                on = "period",
                how = "left",
                multiple = TRUE,
                verbose = 0L
            )
            created_at <- state__now_utc()
            n_rows <- nrow(rows)
            data.table::set(
                rows,
                j = "summary_id",
                value = rep.int(summary_id, n_rows)
            )
            data.table::set(rows, j = "coverage", value = rep.int(1, n_rows))
            data.table::set(
                rows,
                j = "created_at",
                value = rep(created_at, n_rows)
            )
            data.table::set(
                rows,
                j = "summary_row_id",
                value = morph_store__hash_rows(
                    rows[["summary_id"]],
                    rows[["site_id"]],
                    rows[["source_id"]],
                    rows[["experiment_id"]],
                    rows[["variant_label"]],
                    rows[["frequency"]],
                    rows[["table_id"]],
                    rows[["variable_id"]],
                    rows[["period"]],
                    rows[["month"]],
                    rows[["stat"]],
                    rows[["units"]]
                )
            )
            data.table::setcolorder(
                rows,
                c(
                    "summary_row_id",
                    "summary_id",
                    "plan_id",
                    "site_id",
                    "source_id",
                    "experiment_id",
                    "variant_label",
                    "frequency",
                    "table_id",
                    "variable_id",
                    "period",
                    "month",
                    "stat",
                    "value",
                    "units",
                    "lon",
                    "lat",
                    "years_json",
                    "coverage",
                    "n_records",
                    "n_valid",
                    "created_at"
                )
            )
            lineage <- data.table::data.table(
                summary_id = summary_id,
                plan_id = source_plan_ids,
                created_at = created_at
            )
            data.table::set(
                lineage,
                j = "summary_plan_id",
                value = morph_store__hash_rows(
                    lineage[["summary_id"]],
                    lineage[["plan_id"]]
                )
            )
            data.table::setcolorder(
                lineage,
                c("summary_plan_id", "summary_id", "plan_id", "created_at")
            )
            morph_store__save_climate_summary(
                private$store,
                summary_id,
                rows,
                lineage
            )
            rows[]
        },
        # }}}

        #' @description
        #' Summarise baseline EPW weather by month.
        #'
        #' @param overwrite Whether to replace existing rows.
        # summarise_baseline {{{
        summarise_baseline = function(overwrite = FALSE) {
            checkmate::assert_flag(overwrite)
            baseline_id <- private$baseline_id()
            current_baseline <- morph_store__baseline_rows(
                private$store,
                baseline_id
            )
            if (!isTRUE(overwrite) && nrow(current_baseline)) {
                return(current_baseline)
            }

            epw <- private$epw$clone()
            suppressMessages(epw$add_unit())
            rules <- morpher__recipe_rules(private$recipe)
            fields <- unique(rules[required == TRUE & !derived, epw_field])
            data <- epw_file__calculation_weather(
                epw$data(),
                intersect(fields, names(EPW_FILE_FIELD_SPECS))
            )
            fields <- intersect(fields, names(data))
            units_map <- stats::setNames(
                lapply(fields, epw_file_unit),
                fields
            )
            rows <- morph_planner__monthly_long(
                data,
                character(),
                fields,
                units_map
            )
            if (!nrow(rows)) {
                cli::cli_abort(
                    "No recipe EPW fields were found in the baseline EPW."
                )
            }
            n_rows <- nrow(rows)
            data.table::set(
                rows,
                j = "baseline_id",
                value = rep.int(baseline_id, n_rows)
            )
            data.table::set(
                rows,
                j = "epw_id",
                value = rep.int(private$epw_id, n_rows)
            )
            data.table::set(
                rows,
                j = "created_at",
                value = rep(state__now_utc(), n_rows)
            )
            data.table::set(
                rows,
                j = "baseline_row_id",
                value = morph_store__hash_rows(
                    rows[["baseline_id"]],
                    rows[["epw_field"]],
                    rows[["month"]],
                    rows[["stat"]]
                )
            )
            data.table::setcolorder(
                rows,
                c(
                    "baseline_row_id",
                    "baseline_id",
                    "epw_id",
                    "epw_field",
                    "month",
                    "stat",
                    "value",
                    "units",
                    "created_at"
                )
            )
            morph_store__save_baseline_summary(private$store, baseline_id, rows)
            rows[]
        },
        # }}}

        #' @description
        #' Create a morphing plan and monthly factors.
        #'
        #' @param summary_id Climate summary ID.
        #' @param reference_summary_id Optional reference climate summary ID for
        #'   change-factor backends.
        #' @param observed_summary_id Optional observed-weather summary ID.
        #' @param baseline_id Baseline summary ID. If `NULL`, baseline summary is created.
        #' @param by Climate grouping columns.
        #' @param strict Whether missing required variables are blocking errors.
        #' @param overwrite Whether to replace an existing plan.
        # plan {{{
        plan = function(
            summary_id,
            reference_summary_id = NULL,
            observed_summary_id = NULL,
            baseline_id = NULL,
            by = c("source_id", "experiment_id", "variant_label", "period"),
            strict = TRUE,
            overwrite = FALSE
        ) {
            morph_planner__assert_plan_args(
                summary_id = summary_id,
                reference_summary_id = reference_summary_id,
                observed_summary_id = observed_summary_id,
                baseline_id = baseline_id,
                by = by,
                strict = strict,
                require_summary = TRUE
            )
            checkmate::assert_flag(overwrite)

            preview <- self$preview_plan(
                summary_id = summary_id,
                reference_summary_id = reference_summary_id,
                observed_summary_id = observed_summary_id,
                baseline_id = baseline_id,
                by = by,
                strict = strict
            )
            morph_id <- preview$plan$morph_id[[1L]]
            current_plan <- morph_store__read_morph_rows(
                private$store,
                "epw_morph_plan",
                morph_id
            )
            if (!isTRUE(overwrite) && nrow(current_plan)) {
                return(current_plan)
            }

            morph_store__save_plan(
                private$store,
                morph_id = morph_id,
                plan = preview$plan,
                factors = preview$factors,
                observed_summary_id = observed_summary_id
            )
            data.table::as.data.table(preview$plan)
        },
        # }}}

        #' @description
        #' Preview a morphing plan and monthly factors without writing store state.
        #'
        #' @param summary_id Climate summary ID.
        #' @param reference_summary_id Optional reference climate summary ID for
        #'   change-factor backends.
        #' @param observed_summary_id Optional observed-weather summary ID.
        #' @param baseline_id Baseline summary ID. If `NULL`, baseline summary is created.
        #' @param by Climate grouping columns.
        #' @param strict Whether missing required variables are blocking errors.
        # preview_plan {{{
        preview_plan = function(
            summary_id,
            reference_summary_id = NULL,
            observed_summary_id = NULL,
            baseline_id = NULL,
            by = c("source_id", "experiment_id", "variant_label", "period"),
            strict = TRUE
        ) {
            morph_planner__assert_plan_args(
                summary_id = summary_id,
                reference_summary_id = reference_summary_id,
                observed_summary_id = observed_summary_id,
                baseline_id = baseline_id,
                by = by,
                strict = strict,
                require_summary = TRUE
            )
            if (is.null(baseline_id)) {
                baseline_id <- unique(self$summarise_baseline()$baseline_id)[[
                    1L
                ]]
            }

            climate <- morph_store__read_summary_mean(
                private$store,
                "epw_climate_summary",
                "summary_id",
                summary_id,
                "climate summary",
                "summary ID"
            )
            reference <- if (!is.null(reference_summary_id)) {
                morph_store__read_summary_mean(
                    private$store,
                    "epw_climate_summary",
                    "summary_id",
                    reference_summary_id,
                    "reference climate summary",
                    "summary ID"
                )
            }
            if (!is.null(observed_summary_id)) {
                morph_store__read_summary_mean(
                    private$store,
                    "epw_climate_summary",
                    "summary_id",
                    observed_summary_id,
                    "observed climate summary",
                    "summary ID"
                )
            }
            baseline <- morph_store__read_summary_mean(
                private$store,
                "epw_baseline_summary",
                "baseline_id",
                baseline_id,
                "baseline summary",
                "baseline ID"
            )

            morph_id <- private$morph_id(
                summary_id,
                reference_summary_id,
                observed_summary_id,
                baseline_id,
                by,
                strict
            )
            factors <- private$factor_rows(
                morph_id,
                climate,
                baseline,
                by,
                strict = strict,
                reference = reference
            )
            role_state <- morph_planner__reference_role_state(
                private$recipe,
                !is.null(reference_summary_id),
                !is.null(observed_summary_id)
            )
            diagnostics <- morpher__bind_diagnostics(
                private$preflight_role_summaries(
                    summary_id,
                    reference_summary_id,
                    observed_summary_id,
                    by,
                    strict = strict
                ),
                morph_planner__reference_role_diagnostics(
                    private$recipe,
                    !is.null(reference_summary_id),
                    !is.null(observed_summary_id),
                    morph_id = morph_id,
                    mode = "summary"
                ),
                private$preflight_baseline(baseline_id, strict = strict),
                private$factor_diagnostics(
                    factors,
                    strict = strict,
                    morph_id = morph_id
                )
            )
            structural_reference_error <- any(unlist(role_state))
            status <- if (
                structural_reference_error ||
                    (any(diagnostics$severity == "error") && isTRUE(strict))
            ) {
                "blocked"
            } else {
                "planned"
            }
            now <- state__now_utc()
            plan <- data.table::data.table(
                morph_id = morph_id,
                epw_id = private$epw_id,
                summary_id = summary_id,
                reference_summary_id = state__chr1(reference_summary_id),
                baseline_id = baseline_id,
                label = state__chr1(private$label),
                by_json = morpher__json(by),
                recipe_json = morpher__json(private$recipe),
                strict = strict,
                status = status,
                created_at = now,
                updated_at = now,
                last_error = NA_character_
            )
            list(plan = plan, factors = factors, diagnostics = diagnostics)
        },
        # }}}

        #' @description
        #' Diagnose a morphing plan.
        #'
        #' @param morph_id Morphing plan ID.
        # diagnose {{{
        diagnose = function(morph_id) {
            checkmate::assert_string(morph_id, min.chars = 1L)
            plan <- private$get_plan(morph_id)
            if (
                !isTRUE(weather_method__capability(
                    private$recipe,
                    "supports_monthly_factors"
                ))
            ) {
                # Revalidate role-specific inputs for a saved distribution-based
                # plan without requiring inapplicable monthly factors.
                return(self$preflight(
                    summary_id = plan$summary_id[[1L]],
                    reference_summary_id = plan$reference_summary_id[[1L]],
                    observed_summary_id = morph_store__observed_summary_id(
                        private$store,
                        morph_id
                    ),
                    baseline_id = plan$baseline_id[[1L]],
                    by = morph_planner__plan_by(plan),
                    strict = isTRUE(plan$strict[[1L]])
                ))
            }
            factors <- morph_store__read_morph_rows(
                private$store,
                "epw_morph_factor",
                morph_id
            )
            if (!nrow(factors)) {
                return(morpher__diagnostic(
                    stage = "plan",
                    severity = "error",
                    code = "no_factors",
                    message = "No morphing factors were found.",
                    morph_id = morph_id,
                    action = "Run EpwMorpher$plan() again."
                ))
            }
            private$factor_diagnostics(
                factors,
                strict = isTRUE(plan$strict[[1L]]),
                morph_id = morph_id
            )
        },
        # }}}

        #' @description
        #' Abort if a morphing plan has blocking diagnostics.
        #'
        #' @param morph_id Morphing plan ID.
        # check {{{
        check = function(morph_id) {
            diag <- self$diagnose(morph_id)
            bad <- diag[diag$severity == "error"]
            if (nrow(bad)) {
                cli::cli_abort(c(
                    "EPW morphing plan has blocking issues.",
                    "x" = "{bad$message[[1L]]}"
                ))
            }
            invisible(self)
        },
        # }}}

        #' @description
        #' Execute a morphing plan and write one hourly Parquet file per result
        #' member and weather year.
        #'
        #' @param morph_id Morphing plan ID.
        #' @param overwrite Whether to overwrite existing result files.
        #' @param resume Whether to reuse complete existing results.
        #' @param reporter Optional workflow reporter used by task-level runs.
        # run {{{
        run = function(
            morph_id,
            overwrite = FALSE,
            resume = TRUE,
            reporter = NULL
        ) {
            checkmate::assert_string(morph_id, min.chars = 1L)
            checkmate::assert_flag(overwrite)
            checkmate::assert_flag(resume)
            plan <- private$get_plan(morph_id)
            if (isTRUE(plan$strict[[1L]])) {
                self$check(morph_id)
            }

            plan_cases <- private$case_rows(plan)
            cases <- plan_cases$case_id
            if (!length(cases)) {
                cli::cli_abort(
                    "No morphing cases were found for morph ID {.val {morph_id}}."
                )
            }

            existing <- morph_store__read_morph_rows(
                private$store,
                "epw_morph_result",
                morph_id,
                normalize = TRUE
            )
            existing_index <- morph_planner__index_role_climate(
                existing,
                "case_id"
            )
            complete_cases <- if (isTRUE(overwrite)) {
                character()
            } else {
                cases[vapply(
                    seq_len(nrow(plan_cases)),
                    function(idx) {
                        rows <- morph_planner__lookup_case_climate(
                            existing_index,
                            plan_cases[idx]
                        )
                        morph_store__result_case_complete(
                            rows,
                            store_root = private$store$path,
                            store = private$store
                        )
                    },
                    logical(1L)
                )]
            }
            morph_store__reset_case_statuses(
                private$store,
                morph_id,
                plan_cases,
                complete_cases
            )
            if (
                !isTRUE(overwrite) &&
                    isTRUE(resume) &&
                    length(complete_cases) == length(cases)
            ) {
                morph_store__set_plan_status(
                    private$store,
                    morph_id,
                    "result_done",
                    plan = plan
                )
                if (!is.null(reporter)) {
                    for (case_index in seq_along(cases)) {
                        case <- plan_cases[case_index]
                        label <- private$report_case_label(case)
                        morpher__report(
                            reporter,
                            "unit_started",
                            label,
                            current = case_index,
                            total = length(cases),
                            details = private$report_case_details(
                                case,
                                "morph_case"
                            )
                        )
                        morpher__report(
                            reporter,
                            "unit_skipped",
                            sprintf("Reused %s", label),
                            current = case_index,
                            total = length(cases)
                        )
                    }
                }
                complete_existing <- existing[existing[["case_id"]] %in% cases]
                return(morph_store__order_result_rows(complete_existing, cases))
            }

            morph_store__set_plan_status(
                private$store,
                morph_id,
                "running",
                plan = plan
            )
            tryCatch(
                {
                    climate <- private$engine_climate_data(plan$summary_id[[
                        1L
                    ]])
                    reference_summary_id <- if (
                        "reference_summary_id" %in% names(plan)
                    ) {
                        state__chr1(plan$reference_summary_id[[1L]])
                    } else {
                        NA_character_
                    }
                    reference_climate <- private$load_role_climate(
                        reference_summary_id,
                        required = morpher__recipe_requires_reference(
                            private$recipe
                        ),
                        label = "reference climate data"
                    )
                    observed_climate <- private$load_role_climate(
                        morph_store__observed_summary_id(
                            private$store,
                            morph_id
                        ),
                        required = morpher__recipe_requires_observed_reference(
                            private$recipe
                        ),
                        label = "observed reference weather"
                    )
                    by <- morph_planner__plan_by(plan)
                    reference_by <- morpher__reference_case_by(by)
                    observed_by <- morpher__observed_case_by(by)
                    climate_index <- morph_planner__index_role_climate(
                        climate,
                        by
                    )
                    reference_index <- morph_planner__index_role_climate(
                        reference_climate,
                        reference_by
                    )
                    observed_index <- morph_planner__index_role_climate(
                        observed_climate,
                        observed_by
                    )
                    n_cases <- length(cases)
                    result_rows <- vector("list", n_cases)
                    result_count <- 0L
                    case_errors <- vector("list", n_cases)
                    error_count <- 0L
                    case_diagnostics <- vector("list", n_cases)
                    for (case_index in seq_along(cases)) {
                        morpher__report(reporter, "check_cancel", "morph")
                        case_id <- cases[[case_index]]
                        case <- plan_cases[case_index]
                        label <- private$report_case_label(case)
                        morpher__report(
                            reporter,
                            "unit_started",
                            label,
                            current = case_index,
                            total = length(cases),
                            details = private$report_case_details(
                                case,
                                "morph_case"
                            )
                        )
                        attempt <- tryCatch(
                            private$execute_case(
                                morph_id,
                                case,
                                climate,
                                reference_climate,
                                observed_climate,
                                by,
                                reference_by,
                                observed_by,
                                existing,
                                overwrite,
                                resume,
                                plan = plan,
                                climate_index = climate_index,
                                reference_index = reference_index,
                                observed_index = observed_index,
                                existing_index = existing_index
                            ),
                            error = identity
                        )
                        if (inherits(attempt, "error")) {
                            morph_store__delete_case_diagnostics(
                                private$store,
                                morph_id,
                                case_id
                            )
                            morph_store__set_case_status(
                                private$store,
                                morph_id,
                                case,
                                "failed",
                                error = attempt
                            )
                            case_diagnostics[[case_index]] <-
                                morpher__case_error_diagnostic(
                                    attempt,
                                    morph_id,
                                    case_id,
                                    case
                                )
                            error_count <- error_count + 1L
                            case_errors[[error_count]] <- attempt
                            morpher__report(
                                reporter,
                                "unit_completed",
                                sprintf("Failed %s", label),
                                current = case_index,
                                total = length(cases),
                                outcome = "failed",
                                details = c(
                                    private$report_case_details(
                                        case,
                                        "morph_case"
                                    ),
                                    list(
                                        error_class = class(attempt)[[1L]],
                                        error = conditionMessage(attempt)
                                    )
                                )
                            )
                            next
                        }
                        if (!isTRUE(attempt$reused)) {
                            morph_store__delete_case_diagnostics(
                                private$store,
                                morph_id,
                                case_id
                            )
                        }
                        result_count <- result_count + 1L
                        result_rows[[result_count]] <- attempt$rows
                        morph_store__set_case_status(
                            private$store,
                            morph_id,
                            case,
                            "completed"
                        )
                        case_diagnostics[[case_index]] <- attempt$diagnostics
                        if (isTRUE(attempt$reused)) {
                            morpher__report(
                                reporter,
                                "unit_skipped",
                                sprintf("Reused %s", label),
                                current = case_index,
                                total = length(cases)
                            )
                        } else {
                            morpher__report(
                                reporter,
                                "unit_completed",
                                sprintf("Morphed %s", label),
                                current = case_index,
                                total = length(cases),
                                outcome = "completed"
                            )
                        }
                    }
                    # Publish one coherent diagnostic set after all cases have
                    # attempted. Per-case deletion above preserves diagnostics
                    # for resumed siblings, while this batched write makes the
                    # result independent of successful/failed case order.
                    morph_store__persist_case_diagnostics(
                        private$store,
                        morpher__bind_diagnostics(case_diagnostics)
                    )
                    results <- data.table::rbindlist(
                        result_rows[seq_len(result_count)],
                        use.names = TRUE,
                        fill = TRUE
                    )
                    if (!nrow(results)) {
                        messages <- unique(vapply(
                            case_errors[seq_len(error_count)],
                            conditionMessage,
                            character(1L)
                        ))
                        cli::cli_abort(c(
                            "Every morphing case failed.",
                            "x" = messages
                        ))
                    }
                    morph_store__save_results(private$store, morph_id, results)
                    morph_store__set_plan_status(
                        private$store,
                        morph_id,
                        if (error_count > 0L) {
                            "result_partial"
                        } else {
                            "result_done"
                        },
                        if (error_count > 0L) {
                            sprintf(
                                "%d of %d morphing cases failed.",
                                error_count,
                                length(cases)
                            )
                        } else {
                            NA_character_
                        },
                        plan = plan
                    )
                    morph_store__order_result_rows(results, cases)
                },
                error = function(e) {
                    morph_store__set_plan_status(
                        private$store,
                        morph_id,
                        "failed",
                        conditionMessage(e),
                        plan = plan
                    )
                    stop(e)
                }
            )
        },
        # }}}

        #' @description
        #' Write one future EPW file for every persisted result member.
        #'
        #' @param morph_id Morphing plan ID.
        #' @param dir Output directory inside the store root. Relative paths are
        #'        resolved under the store root. If `NULL`, the workflow stops
        #'        after writing morph result Parquet files and does not write EPW
        #'        outputs.
        #' @param separate Whether to create case subdirectories.
        #' @param export_dir Optional external directory where EPW files are
        #'        published when `keep_internal_outputs` is `FALSE`.
        #' @param keep_internal_outputs Whether to keep store-internal EPW
        #'        outputs instead of publishing directly to `export_dir`.
        #' @param overwrite Whether to overwrite existing EPW files.
        #' @param resume Whether to reuse complete existing EPW outputs.
        #' @param reclaim_morph_parquet Whether to unlink each verified case's
        #'        intermediate morphed Parquet immediately after readback QA.
        #' @param repair_corrupted Logical; whether to atomically replace existing
        #'        manifest-owned EPW files that fail integrity verification.
        #' @param owned_output_paths Optional character vector of file paths already
        #'        owned by prior manifests of the same run that may be replaced
        #'        when `repair_corrupted = TRUE`.
        #' @param owned_output_ids Optional character vector of `output_id` values
        #'        already owned by prior manifests of the same run.
        #' @param exclude_run_ids Optional character vector of `run_id` values
        #'        belonging to the active run to exclude from cross-run checks.
        #' @param reporter Optional workflow reporter used by task-level runs.
        # write_epw {{{
        write_epw = function(
            morph_id,
            dir,
            separate = TRUE,
            export_dir = NULL,
            keep_internal_outputs = TRUE,
            overwrite = FALSE,
            resume = TRUE,
            reclaim_morph_parquet = FALSE,
            repair_corrupted = FALSE,
            owned_output_paths = character(),
            owned_output_ids = character(),
            exclude_run_ids = character(),
            reporter = NULL
        ) {
            checkmate::assert_string(morph_id, min.chars = 1L)
            checkmate::assert_string(dir, min.chars = 1L)
            checkmate::assert_flag(separate)
            checkmate::assert_string(export_dir, min.chars = 1L, null.ok = TRUE)
            checkmate::assert_flag(keep_internal_outputs)
            checkmate::assert_flag(overwrite)
            checkmate::assert_flag(resume)
            checkmate::assert_flag(reclaim_morph_parquet)
            checkmate::assert_flag(repair_corrupted)
            checkmate::assert_character(
                owned_output_paths,
                any.missing = FALSE
            )
            checkmate::assert_character(
                owned_output_ids,
                any.missing = FALSE
            )
            checkmate::assert_character(
                exclude_run_ids,
                any.missing = FALSE
            )
            owned_ids <- state__chr_nonempty(owned_output_ids)
            excl_runs <- state__chr_nonempty(exclude_run_ids)
            owned_norm <- owned_output_paths[nzchar(owned_output_paths)]
            if (length(owned_norm)) {
                owned_norm <- normalizePath(
                    path.expand(owned_norm),
                    winslash = "/",
                    mustWork = FALSE
                )
            }
            direct_external <- !is.null(export_dir) &&
                !isTRUE(keep_internal_outputs)
            plan <- private$get_plan(morph_id)
            results <- morph_store__read_morph_rows(
                private$store,
                "epw_morph_result",
                morph_id,
                normalize = TRUE
            )
            if (!nrow(results)) {
                cli::cli_abort(
                    "No morphing results were found. Run {.code EpwMorpher$run()} first."
                )
            }
            results <- morph_store__order_result_rows(
                results,
                private$case_rows(plan)$case_id
            )

            tryCatch(
                {
                    root <- if (direct_external) {
                        ext_root <- path.expand(export_dir)
                        dir.create(
                            ext_root,
                            recursive = TRUE,
                            showWarnings = FALSE
                        )
                        normalizePath(
                            ext_root,
                            winslash = "/",
                            mustWork = TRUE
                        )
                    } else {
                        int_root <- morph_store__epw_output_root(
                            dir,
                            private$store$path
                        )
                        dir.create(
                            int_root,
                            recursive = TRUE,
                            showWarnings = FALSE
                        )
                        int_root
                    }
                    epw_stem <- tools::file_path_sans_ext(basename(
                        morph_store__epw_path(private$epw)
                    ))
                    template_spec <- NULL
                    current_outputs <- morph_store__read_morph_rows(
                        private$store,
                        "epw_output",
                        morph_id,
                        normalize = TRUE
                    )
                    lookup_outputs <- private$index_outputs(
                        current_outputs,
                        results
                    )
                    n_results <- nrow(results)
                    pkg_version <- as.character(utils::packageVersion(
                        "epwshiftr"
                    ))
                    output_rows <- vector("list", n_results)
                    artifact_specs <- vector("list", n_results)
                    pending_idx <- integer(n_results)
                    pending_count <- 0L
                    for (i in seq_len(n_results)) {
                        morpher__report(reporter, "check_cancel", "write_epw")
                        result <- results[i]
                        result_path <- store_abs_path(
                            result$output_path[[1L]],
                            root = private$store$path
                        )
                        sequence_meta <- morph_writer__sequence_meta(result)
                        candidate_outputs <- lookup_outputs(result)
                        # Check resume skip from manifest metadata before
                        # reading the full 8,760-row morphed Parquet file.
                        if (
                            !isTRUE(overwrite) &&
                                isTRUE(resume) &&
                                nrow(candidate_outputs)
                        ) {
                            skip_meta <- morph_writer__case_metadata_from_result(
                                candidate_outputs[1L]
                            )
                            skip_target <- morph_writer__target(
                                skip_meta,
                                sequence_meta,
                                epw_stem = epw_stem,
                                root = root,
                                separate = separate
                            )
                            reused_row <- NULL
                            if (direct_external) {
                                skip_abs <- normalizePath(
                                    skip_target$output_path,
                                    winslash = "/",
                                    mustWork = FALSE
                                )
                                ext_idx <- collapse::whichv(
                                    candidate_outputs[["storage_state"]] ==
                                        "external" &
                                        candidate_outputs[["export_path"]] ==
                                            skip_abs,
                                    TRUE
                                )
                                existing_ext <- collapse::ss(
                                    candidate_outputs,
                                    ext_idx,
                                    check = FALSE
                                )
                                if (
                                    nrow(existing_ext) &&
                                        morph_store__export_file_valid(
                                            existing_ext[1L],
                                            private$store,
                                            export_path = skip_abs,
                                            verify_hash = TRUE,
                                            require_integrity = TRUE
                                        )
                                ) {
                                    reused_row <- existing_ext[1L]
                                } else if (file.exists(skip_abs)) {
                                    int_idx <- collapse::whichv(
                                        candidate_outputs[["storage_state"]] ==
                                            "internal",
                                        TRUE
                                    )
                                    existing_ints <- collapse::ss(
                                        candidate_outputs,
                                        int_idx,
                                        check = FALSE
                                    )
                                    if (nrow(existing_ints)) {
                                        exact_exp <- collapse::whichv(
                                            existing_ints[["export_path"]] ==
                                                skip_abs,
                                            TRUE
                                        )
                                        pick_int <- if (length(exact_exp)) {
                                            existing_ints[exact_exp[[1L]]]
                                        } else {
                                            existing_ints[1L]
                                        }
                                        matched_valid <- morph_store__export_file_valid(
                                            pick_int,
                                            private$store,
                                            export_path = skip_abs,
                                            verify_hash = TRUE,
                                            require_integrity = TRUE
                                        )
                                        if (isTRUE(matched_valid)) {
                                            abs_export <- normalizePath(
                                                skip_abs,
                                                winslash = "/",
                                                mustWork = TRUE
                                            )
                                            exp_sha <- state__chr1(
                                                pick_int[["export_sha256"]][[
                                                    1L
                                                ]]
                                            )
                                            exp_sz <- suppressWarnings(as.numeric(
                                                pick_int[["export_size"]][[1L]]
                                            ))
                                            if (
                                                is.na(exp_sha) ||
                                                    !nzchar(exp_sha)
                                            ) {
                                                exp_sha <- checksum_file(
                                                    abs_export
                                                )
                                            }
                                            if (
                                                is.na(exp_sz) ||
                                                    !is.finite(exp_sz)
                                            ) {
                                                exp_sz <- as.numeric(
                                                    file.info(
                                                        abs_export,
                                                        extra_cols = FALSE
                                                    )$size
                                                )
                                            }
                                            reused_row <- data.table::copy(
                                                pick_int
                                            )
                                            reused_id <- morpher__epw_output_id(
                                                morph_id,
                                                pick_int[["output_type"]][[
                                                    1L
                                                ]],
                                                result[["case_id"]][[1L]],
                                                result[["result_id"]][[1L]],
                                                abs_export
                                            )
                                            data.table::set(
                                                reused_row,
                                                j = "output_id",
                                                value = reused_id
                                            )
                                            data.table::set(
                                                reused_row,
                                                j = "artifact_id",
                                                value = NA_character_
                                            )
                                            data.table::set(
                                                reused_row,
                                                j = "path",
                                                value = NA_character_
                                            )
                                            data.table::set(
                                                reused_row,
                                                j = "storage_state",
                                                value = "external"
                                            )
                                            data.table::set(
                                                reused_row,
                                                j = "pruned_at",
                                                value = state__na_utc()
                                            )
                                            data.table::set(
                                                reused_row,
                                                j = "export_path",
                                                value = abs_export
                                            )
                                            data.table::set(
                                                reused_row,
                                                j = "export_sha256",
                                                value = exp_sha
                                            )
                                            data.table::set(
                                                reused_row,
                                                j = "export_size",
                                                value = exp_sz
                                            )
                                            data.table::set(
                                                reused_row,
                                                j = "created_at",
                                                value = state__now_utc()
                                            )
                                            reused_spec <- morpher__epw_artifact_spec(
                                                morph_id = morph_id,
                                                case_id = result[["case_id"]][[
                                                    1L
                                                ]],
                                                result_id = result[[
                                                    "result_id"
                                                ]][[1L]],
                                                qa_status = state__chr1(
                                                    reused_row[["qa_status"]][[
                                                        1L
                                                    ]]
                                                ),
                                                readback_verified = reused_row[[
                                                    "readback_verified"
                                                ]][[1L]],
                                                spec_path = abs_export,
                                                direct_external = TRUE,
                                                meta_fields = c(
                                                    morph_writer__sequence_meta(
                                                        pick_int
                                                    ),
                                                    skip_meta
                                                ),
                                                exp_sha = exp_sha,
                                                exp_size = exp_sz
                                            )
                                            if (isTRUE(reclaim_morph_parquet)) {
                                                reused_art_id <- store__register_artifacts(
                                                    private$store,
                                                    list(reused_spec)
                                                )[[1L]]
                                                data.table::set(
                                                    reused_row,
                                                    j = "artifact_id",
                                                    value = reused_art_id
                                                )
                                                morph_store__save_outputs(
                                                    private$store,
                                                    morph_id,
                                                    reused_row
                                                )
                                            } else {
                                                pending_count <- pending_count +
                                                    1L
                                                pending_idx[[
                                                    pending_count
                                                ]] <- i
                                                artifact_specs[[
                                                    pending_count
                                                ]] <- reused_spec
                                            }
                                        }
                                    }
                                }
                            } else {
                                skip_rel <- store_rel_path(
                                    skip_target$output_path,
                                    root = private$store$path
                                )
                                hit_idx <- collapse::whichv(
                                    candidate_outputs[["storage_state"]] ==
                                        "internal" &
                                        candidate_outputs[["path"]] == skip_rel,
                                    TRUE
                                )
                                existing_output <- collapse::ss(
                                    candidate_outputs,
                                    hit_idx,
                                    check = FALSE
                                )
                                if (
                                    nrow(existing_output) &&
                                        morph_store__epw_output_file_valid(
                                            existing_output[1L],
                                            private$store,
                                            verify_hash = TRUE,
                                            check_export = FALSE
                                        )
                                ) {
                                    reused_row <- existing_output[1L]
                                }
                            }
                            if (!is.null(reused_row)) {
                                morpher__report(
                                    reporter,
                                    "unit_started",
                                    skip_target$display_label,
                                    current = i,
                                    total = n_results,
                                    details = list(
                                        unit_type = "epw_case",
                                        scenario = skip_meta$experiment_id,
                                        period = skip_meta$period
                                    )
                                )
                                output_rows[[i]] <- reused_row
                                if (isTRUE(reclaim_morph_parquet)) {
                                    morph_store__reclaim_result_parquet(
                                        private$store,
                                        result,
                                        output_rows[[i]]
                                    )
                                }
                                morpher__report(
                                    reporter,
                                    "unit_skipped",
                                    sprintf("Reused EPW %s", skip_target$label),
                                    current = i,
                                    total = n_results
                                )
                                next
                            }
                        }
                        dt <- morph_store__parquet_read(
                            private$store,
                            result_path
                        )
                        meta <- morph_writer__case_metadata_from_result(dt)
                        target <- morph_writer__target(
                            meta,
                            sequence_meta,
                            epw_stem = epw_stem,
                            root = root,
                            separate = separate
                        )
                        output_path <- target$output_path
                        morpher__report(
                            reporter,
                            "unit_started",
                            target$display_label,
                            current = i,
                            total = n_results,
                            details = list(
                                unit_type = "epw_case",
                                scenario = meta$experiment_id,
                                period = meta$period
                            )
                        )
                        abs_out <- normalizePath(
                            output_path,
                            winslash = "/",
                            mustWork = FALSE
                        )
                        rel_out <- if (!direct_external) {
                            store_rel_path(
                                output_path,
                                root = private$store$path
                            )
                        } else {
                            NA_character_
                        }
                        manifest_owns_output_path <- (abs_out %in%
                            owned_norm) ||
                            (nrow(candidate_outputs) > 0L &&
                                (if (direct_external) {
                                    any(
                                        candidate_outputs[["storage_state"]] ==
                                            "external" &
                                            candidate_outputs[[
                                                "export_path"
                                            ]] ==
                                                abs_out
                                    ) ||
                                        any(
                                            candidate_outputs[[
                                                "storage_state"
                                            ]] ==
                                                "internal" &
                                                candidate_outputs[[
                                                    "export_path"
                                                ]] ==
                                                    abs_out
                                        )
                                } else {
                                    any(
                                        candidate_outputs[["storage_state"]] ==
                                            "internal" &
                                            candidate_outputs[["path"]] ==
                                                rel_out
                                    )
                                }))
                        if (dir.exists(output_path)) {
                            cli::cli_abort(
                                "Cannot write EPW output because target path is an existing directory: {.path {output_path}}."
                            )
                        }
                        if (
                            !isTRUE(overwrite) &&
                                isTRUE(repair_corrupted) &&
                                isTRUE(manifest_owns_output_path) &&
                                file.exists(output_path) &&
                                isTRUE(
                                    morph_store__path_owned_by_other_valid_output(
                                        private$store,
                                        abs_out,
                                        exclude_output_ids = c(
                                            state__chr_nonempty(
                                                candidate_outputs[["output_id"]]
                                            ),
                                            owned_ids
                                        ),
                                        exclude_morph_ids = morph_id,
                                        exclude_run_ids = excl_runs
                                    )
                                )
                        ) {
                            cli::cli_abort(
                                "Cannot automatically overwrite EPW output owned by another valid manifest row: {.path {output_path}}. Rerun with {.code overwrite = TRUE} to replace it."
                            )
                        }
                        allow_replace <- isTRUE(overwrite) ||
                            (isTRUE(repair_corrupted) &&
                                isTRUE(manifest_owns_output_path))
                        if (
                            file.exists(output_path) && !isTRUE(allow_replace)
                        ) {
                            cli::cli_abort(
                                "EPW output already exists without a complete manifest row: {.path {output_path}}."
                            )
                        }
                        if (is.null(template_spec)) {
                            template_spec <- morph_writer__template_spec(
                                private$epw
                            )
                        }
                        # `dt` is freshly allocated for this loop iteration;
                        # pass copy_data = FALSE so metadata columns are trimmed
                        # in place without duplicating the 8,760 x 35 table.
                        new_epw <- morph_writer__materialize_epw(
                            epw_template = private$epw,
                            hourly_dt = dt,
                            header_options = private$recipe$options,
                            case_label = target$case_label,
                            template_spec = template_spec,
                            sequence_id = result$sequence_id[[1L]],
                            weather_year = result$weather_year[[1L]],
                            copy_data = FALSE
                        )
                        saved <- morph_writer__save_epw(
                            new_epw,
                            output_path,
                            overwrite = allow_replace,
                            return_qa = TRUE
                        )
                        member_fields <- list(
                            output_type = result$output_type[[1L]],
                            sequence_id = result$sequence_id[[1L]],
                            weather_year = result$weather_year[[1L]],
                            calendar = result$calendar[[1L]],
                            stochastic_seed = result$stochastic_seed[[1L]],
                            member_count = result$member_count[[1L]],
                            provenance_json = result$provenance_json[[1L]]
                        )
                        if (direct_external) {
                            abs_export <- normalizePath(
                                output_path,
                                winslash = "/",
                                mustWork = TRUE
                            )
                            exp_sha <- checksum_file(abs_export)
                            exp_size <- as.numeric(
                                file.info(
                                    abs_export,
                                    extra_cols = FALSE
                                )$size
                            )
                            id_path <- abs_export
                            spec_path <- abs_export
                            output_rel <- NA_character_
                            row_state <- "external"
                            exp_path_val <- abs_export
                            exp_sha_val <- exp_sha
                            exp_size_val <- exp_size
                        } else {
                            id_path <- output_path
                            spec_path <- output_path
                            output_rel <- store_rel_path(
                                output_path,
                                root = private$store$path
                            )
                            row_state <- "internal"
                            exp_path_val <- NA_character_
                            exp_sha_val <- NA_character_
                            exp_size_val <- NA_real_
                        }
                        art_spec <- morpher__epw_artifact_spec(
                            morph_id = morph_id,
                            case_id = result$case_id[[1L]],
                            result_id = result$result_id[[1L]],
                            qa_status = saved$qa$qa_status,
                            readback_verified = saved$qa$readback_verified,
                            spec_path = spec_path,
                            direct_external = direct_external,
                            meta_fields = c(member_fields, meta),
                            exp_sha = exp_sha_val,
                            exp_size = exp_size_val
                        )
                        output_id <- morpher__epw_output_id(
                            morph_id,
                            member_fields$output_type,
                            result$case_id[[1L]],
                            result$result_id[[1L]],
                            id_path
                        )
                        output_rows[[i]] <- data.frame(
                            output_id = output_id,
                            morph_id = morph_id,
                            case_id = result$case_id[[1L]],
                            result_id = result$result_id[[1L]],
                            artifact_id = NA_character_,
                            path = output_rel,
                            source_id = state__chr1(meta$source_id),
                            experiment_id = state__chr1(meta$experiment_id),
                            variant_label = state__chr1(meta$variant_label),
                            period = state__chr1(meta$period),
                            member_fields,
                            qa_status = state__chr1(saved$qa$qa_status),
                            readback_verified = isTRUE(
                                saved$qa$readback_verified
                            ),
                            qa_json = state__chr1(saved$qa_json),
                            package_version = pkg_version,
                            storage_state = row_state,
                            pruned_at = state__na_utc(),
                            export_path = exp_path_val,
                            export_sha256 = exp_sha_val,
                            export_size = exp_size_val,
                            created_at = state__now_utc(),
                            stringsAsFactors = FALSE
                        )
                        # In end-to-end auto-reclaim mode, register and persist
                        # each verified EPW immediately so unlinking its source
                        # morph Parquet stays crash-safe across multi-case runs.
                        if (isTRUE(reclaim_morph_parquet)) {
                            output_rows[[i]]$artifact_id <-
                                store__register_artifacts(
                                    private$store,
                                    list(art_spec)
                                )[[1L]]
                            morph_store__save_outputs(
                                private$store,
                                morph_id,
                                data.table::as.data.table(output_rows[[i]])
                            )
                            morph_store__reclaim_result_parquet(
                                private$store,
                                result,
                                output_rows[[i]]
                            )
                        } else {
                            pending_count <- pending_count + 1L
                            pending_idx[[pending_count]] <- i
                            artifact_specs[[pending_count]] <- art_spec
                        }
                        morpher__report(
                            reporter,
                            "unit_completed",
                            sprintf("Wrote EPW %s", target$label),
                            current = i,
                            total = n_results,
                            outcome = "completed"
                        )
                    }
                    if (!isTRUE(reclaim_morph_parquet) && pending_count > 0L) {
                        artifact_ids <- store__register_artifacts(
                            private$store,
                            artifact_specs[seq_len(pending_count)]
                        )
                        for (k in seq_len(pending_count)) {
                            row_k <- output_rows[[pending_idx[[k]]]]
                            if (data.table::is.data.table(row_k)) {
                                data.table::set(
                                    row_k,
                                    j = "artifact_id",
                                    value = artifact_ids[[k]]
                                )
                            } else {
                                output_rows[[pending_idx[[k]]]]$artifact_id <-
                                    artifact_ids[[k]]
                            }
                        }
                    }
                    outputs <- data.table::rbindlist(
                        output_rows,
                        use.names = TRUE,
                        fill = TRUE
                    )
                    if (!isTRUE(reclaim_morph_parquet)) {
                        morph_store__save_outputs(
                            private$store,
                            morph_id,
                            outputs
                        )
                    }
                    morph_cases <- morph_store__read_morph_rows(
                        private$store,
                        "epw_morph_case",
                        morph_id
                    )
                    morph_store__set_plan_status(
                        private$store,
                        morph_id,
                        if (
                            nrow(morph_cases) &&
                                any(morph_cases$status == "failed")
                        ) {
                            "epw_partial"
                        } else {
                            "epw_written"
                        },
                        plan = plan
                    )
                    outputs[]
                },
                error = function(e) {
                    morph_store__set_plan_status(
                        private$store,
                        morph_id,
                        "failed",
                        conditionMessage(e),
                        plan = plan
                    )
                    stop(e)
                }
            )
        },
        # }}}

        #' @description
        #' Run the store-native EPW morphing workflow.
        #'
        #' @param plan_id Extraction plan IDs.
        #' @param periods Period table from `epw_morph_periods()`.
        #' @param reference_plan_id Optional reference extraction plan IDs for
        #'   change-factor backends.
        #' @param reference_periods Optional reference period table from
        #'   `epw_morph_periods()`.
        #' @param observed_plan_id Optional observed-weather extraction plan
        #'   IDs.
        #' @param observed_periods Optional observed-weather period table.
        #' @param by Climate grouping columns.
        #' @param strict Whether blocking diagnostics should abort the workflow.
        #' @param dir Output directory. Relative paths are resolved under the store root.
        #' @param separate Whether to create case subdirectories.
        #' @param overwrite Whether to overwrite existing plan, result, and EPW outputs.
        #' @param resume Whether to reuse complete existing result and EPW outputs.
        #' @param reporter Optional workflow reporter used by task-level runs.
        # workflow {{{
        workflow = function(
            plan_id,
            periods,
            reference_plan_id = NULL,
            reference_periods = NULL,
            observed_plan_id = NULL,
            observed_periods = NULL,
            by = c("source_id", "experiment_id", "variant_label", "period"),
            strict = TRUE,
            dir = "outputs/future-epw",
            separate = TRUE,
            overwrite = FALSE,
            resume = TRUE,
            reporter = NULL
        ) {
            morph_planner__assert_plan_args(
                plan_id = plan_id,
                periods = periods,
                reference_plan_id = reference_plan_id,
                reference_periods = reference_periods,
                observed_plan_id = observed_plan_id,
                observed_periods = observed_periods,
                by = by,
                strict = strict,
                require_plan = TRUE
            )
            checkmate::assert_string(dir, min.chars = 1L, null.ok = TRUE)
            checkmate::assert_flag(separate)
            checkmate::assert_flag(overwrite)
            checkmate::assert_flag(resume)

            # Stop before summaries or store writes when reference structure is
            # incompatible with the selected backend.
            morph_planner__check_reference_roles(
                private$recipe,
                !is.null(reference_plan_id),
                !is.null(observed_plan_id)
            )

            # Share ephemeral extraction and preflight results across stages of
            # this single workflow() invocation and always clear on exit.
            prev_cache <- private$workflow_cache
            private$workflow_cache <- new.env(parent = emptyenv())
            on.exit(
                {
                    private$workflow_cache <- prev_cache
                },
                add = TRUE
            )

            preflight <- self$preflight(
                plan_id = plan_id,
                periods = periods,
                reference_plan_id = reference_plan_id,
                reference_periods = reference_periods,
                observed_plan_id = observed_plan_id,
                observed_periods = observed_periods,
                by = by,
                strict = strict
            )
            if (isTRUE(strict)) {
                morpher__abort_diagnostics(preflight)
            }
            climate <- self$summarise_climate(
                plan_id = plan_id,
                periods = periods,
                strict = strict,
                overwrite = overwrite
            )
            reference_summary_id <- private$summarise_optional_role(
                reference_plan_id,
                reference_periods,
                strict,
                overwrite,
                "model_historical"
            )
            observed_summary_id <- private$summarise_optional_role(
                observed_plan_id,
                observed_periods,
                strict,
                overwrite,
                "observed_reference"
            )
            baseline <- self$summarise_baseline(overwrite = overwrite)
            summary_id <- unique(climate$summary_id)[[1L]]
            baseline_id <- unique(baseline$baseline_id)[[1L]]
            preview <- self$preview_plan(
                summary_id = summary_id,
                reference_summary_id = reference_summary_id,
                observed_summary_id = observed_summary_id,
                baseline_id = baseline_id,
                by = by,
                strict = strict
            )
            plan <- self$plan(
                summary_id = summary_id,
                reference_summary_id = reference_summary_id,
                observed_summary_id = observed_summary_id,
                baseline_id = baseline_id,
                by = by,
                strict = strict,
                overwrite = overwrite
            )
            morph_id <- plan$morph_id[[1L]]
            diagnostics <- morpher__bind_diagnostics(
                preflight,
                preview$diagnostics
            )
            if (isTRUE(strict)) {
                self$check(morph_id)
            }
            results <- self$run(
                morph_id,
                overwrite = overwrite,
                resume = resume,
                reporter = reporter
            )
            runtime_diagnostics <- morph_store__read_morph_rows(
                private$store,
                "epw_morph_diagnostic",
                morph_id
            )
            if ("diagnostic_id" %in% names(runtime_diagnostics)) {
                data.table::set(
                    runtime_diagnostics,
                    j = "diagnostic_id",
                    value = NULL
                )
            }
            diagnostics <- morpher__bind_diagnostics(
                diagnostics,
                runtime_diagnostics
            )
            case_status <- morph_store__read_morph_rows(
                private$store,
                "epw_morph_case",
                morph_id
            )
            outputs <- if (is.null(dir)) {
                NULL
            } else {
                self$write_epw(
                    morph_id,
                    dir = dir,
                    separate = separate,
                    overwrite = overwrite,
                    resume = resume,
                    reporter = reporter
                )
            }
            list(
                preflight = preflight,
                climate = climate,
                baseline = baseline,
                preview = preview,
                plan = plan,
                diagnostics = diagnostics,
                cases = case_status,
                results = results,
                outputs = outputs
            )
        },
        # }}}

        #' @description
        #' Return morphing plan status rows.
        #'
        #' @param morph_id Optional morphing plan IDs.
        # status {{{
        status = function(morph_id = NULL) {
            morph_planner__assert_id_vec(morph_id, null_ok = TRUE)
            morph_store__read_morph_rows(
                private$store,
                "epw_morph_plan",
                morph_id
            )
        },
        # }}}

        #' @description
        #' Read saved execution products for one morphing plan. The result is a
        #' list named by case ID. Each entry contains the saved plan and case,
        #' runtime options, backend `factors`, method-specific `parts`, runtime
        #' diagnostics and provenance, plus the associated result manifest rows
        #' in `results`. These are execution products, not preview factors.
        #'
        #' Factor tables may summarize hourly values. Use method-specific parts
        #' for hourly application parameters where supplied by the backend.
        #' Empty or NULL products mean that the backend did not supply them.
        #' This interface does not reconstruct unrecorded pipeline stages.
        #' Multi-year members share one case payload. Reading checks its SHA256.
        #' Older runs without saved process data require an explicit rerun with
        #' `overwrite = TRUE`. No climate data are fetched by this method.
        #'
        #' @param morph_id Morphing plan ID.
        #' @param case_id Optional case ID to read.
        # process_data {{{
        process_data = function(morph_id, case_id = NULL) {
            checkmate::assert_string(morph_id, min.chars = 1L)
            checkmate::assert_string(case_id, min.chars = 1L, null.ok = TRUE)
            private$get_plan(morph_id)
            rows <- morph_store__read_morph_rows(
                private$store,
                "epw_morph_result",
                morph_id,
                normalize = TRUE
            )
            if (!is.null(case_id)) {
                selected <- which(rows[["case_id"]] == case_id)
                rows <- rows[selected]
            }
            if (!nrow(rows)) {
                cli::cli_abort(
                    "No saved results match the requested morphing plan and case."
                )
            }
            cases <- unique(rows[["case_id"]])
            stats::setNames(
                lapply(cases, function(id) {
                    members <- rows[rows[["case_id"]] == id]
                    reference <- morph_store__process_reference(
                        members,
                        private$store$path,
                        store = private$store
                    )
                    value <- readRDS(store_abs_path(
                        reference$path,
                        private$store$path
                    ))
                    if (
                        !identical(value$schema_version, 1L) ||
                            !identical(value$morph_id, morph_id) ||
                            !identical(value$case_id, id)
                    ) {
                        cli::cli_abort(
                            "Saved process data have an unsupported schema or mismatched case identity."
                        )
                    }
                    value$results <- members
                    value
                }),
                cases
            )
        },
        # }}}

        #' @description
        #' Return future EPW output rows.
        #'
        #' @param morph_id Optional morphing plan IDs.
        # outputs {{{
        outputs = function(morph_id = NULL) {
            morph_planner__assert_id_vec(morph_id, null_ok = TRUE)
            morph_store__read_morph_rows(private$store, "epw_output", morph_id)
        },
        # }}}

        #' @description
        #' Print a concise summary of this morpher.
        #'
        #' @return The `EpwMorpher` object itself, invisibly.
        # print {{{
        print = function() {
            store_open <- !is.null(private$store) &&
                isTRUE(tryCatch(
                    private$store$is_open,
                    error = function(e) FALSE
                ))
            store_path <- tryCatch(
                if (is.null(private$store$path)) {
                    "<none>"
                } else {
                    private$store$path
                },
                error = function(e) "<none>"
            )
            epw_name <- tryCatch(
                basename(morph_store__epw_path(private$epw)),
                error = function(e) "<none>"
            )
            recipe_name <- if (
                !is.null(private$recipe) &&
                    !is.null(private$recipe$name) &&
                    nzchar(private$recipe$name)
            ) {
                private$recipe$name
            } else if (
                !is.null(private$recipe) &&
                    !is.null(private$recipe$backend) &&
                    nzchar(private$recipe$backend)
            ) {
                private$recipe$backend
            } else {
                NA_character_
            }
            backend <- if (
                !is.null(private$recipe) &&
                    !is.null(private$recipe$backend) &&
                    nzchar(private$recipe$backend)
            ) {
                private$recipe$backend
            } else {
                NA_character_
            }

            cli::cli_text("{.strong <EpwMorpher>}")
            items <- c(
                "*" = "Store: {.path {store_path}} ({if (store_open) 'open' else 'closed'})",
                "*" = "Baseline EPW: {.file {epw_name}}"
            )
            if (
                !is.null(private$site_id) &&
                    !is.na(private$site_id) &&
                    nzchar(private$site_id)
            ) {
                items <- c(items, "*" = "Site: {.val {private$site_id}}")
            }
            if (
                !is.null(private$label) &&
                    !is.na(private$label) &&
                    nzchar(private$label)
            ) {
                items <- c(items, "*" = "Label: {.val {private$label}}")
            }
            if (!is.na(recipe_name) && nzchar(recipe_name)) {
                transform_text <- if (
                    !is.na(backend) &&
                        nzchar(backend) &&
                        !identical(recipe_name, backend)
                ) {
                    sprintf("%s (%s)", recipe_name, backend)
                } else {
                    recipe_name
                }
                items <- c(items, "*" = "Transform: {transform_text}")
            }
            if (store_open) {
                counts <- tryCatch(
                    morph_store__print_counts(private$store, private$epw_id),
                    error = function(e) NULL
                )
                if (!is.null(counts)) {
                    status_summary <- if (nrow(counts$statuses)) {
                        paste(
                            sprintf(
                                "%s=%d",
                                counts$statuses$status,
                                as.integer(counts$statuses$n)
                            ),
                            collapse = ", "
                        )
                    } else {
                        "none"
                    }
                    items <- c(
                        items,
                        "*" = paste0(
                            "Plans: {counts$plans} ({status_summary}) | ",
                            "Results: {counts$results} | ",
                            "EPW outputs: {counts$outputs}"
                        )
                    )
                }
            }
            cli::cli_bullets(items)
            invisible(self)
        }
        # }}}
    ),

    private = list(
        store = NULL,
        epw = NULL,
        epw_id = NULL,
        site_id = NULL,
        label = NULL,
        transform = NULL,
        recipe = NULL,
        workflow_cache = NULL,

        # Build a canonical ephemeral workflow cache key from sorted plan IDs,
        # sorted year windows, and optional role/stage metadata.
        # workflow_cache_key {{{
        workflow_cache_key = function(
            prefix,
            plan_id,
            years = NULL,
            extra = NULL
        ) {
            pid_key <- paste(
                sort(collapse::funique(as.character(plan_id), sort = FALSE)),
                collapse = "\r"
            )
            yr_key <- if (is.null(years)) {
                "<all>"
            } else {
                yrs <- sort(collapse::funique(
                    collapse::na_rm(as.integer(years)),
                    sort = FALSE
                ))
                paste(yrs, collapse = ",")
            }
            if (is.null(extra)) {
                paste(prefix, pid_key, yr_key, sep = "\n")
            } else {
                paste(prefix, pid_key, yr_key, extra, sep = "\n")
            }
        },
        # }}}

        # Read extraction Parquet files once per (plan_ids, years) signature
        # while a workflow() ephemeral cache is active, returning an isolated
        # copy so callers never mutate cached tables across stages.
        # read_extraction_cached {{{
        read_extraction_cached = function(
            plan_id,
            empty_message,
            ensure_units = FALSE,
            years = NULL
        ) {
            cache <- private$workflow_cache
            if (is.null(cache)) {
                return(morph_store__read_extraction_parquet(
                    private$store,
                    plan_id,
                    empty_message = empty_message,
                    ensure_units = ensure_units,
                    years = years
                ))
            }
            key <- private$workflow_cache_key(
                "extract",
                plan_id,
                years = years
            )
            if (exists(key, envir = cache, inherits = FALSE)) {
                dt <- data.table::copy(get(
                    key,
                    envir = cache,
                    inherits = FALSE
                ))
                if (isTRUE(ensure_units) && !"units" %in% names(dt)) {
                    data.table::set(
                        dt,
                        j = "units",
                        value = rep.int(NA_character_, nrow(dt))
                    )
                }
                return(dt[])
            }
            dt <- morph_store__read_extraction_parquet(
                private$store,
                plan_id,
                empty_message = empty_message,
                ensure_units = TRUE,
                years = years
            )
            assign(key, data.table::copy(dt), envir = cache)
            dt[]
        },
        # }}}

        # Pre-index existing epw_output rows by result_id (with legacy case_id
        # fallback when result_id is NA) so write_epw() resolves candidates in O(1).
        # index_outputs {{{
        index_outputs = function(current_outputs, results) {
            n_cur <- nrow(current_outputs)
            if (!n_cur) {
                return(function(result) {
                    collapse::ss(current_outputs, integer(0L), check = FALSE)
                })
            }
            rid_col <- current_outputs[["result_id"]]
            na_rid <- collapse::whichNA(rid_col)
            non_na_rid <- collapse::whichNA(rid_col, invert = TRUE)

            rid_keys <- character()
            rid_groups <- list()
            if (length(non_na_rid)) {
                grp_rid <- collapse::GRP(
                    rid_col[non_na_rid],
                    sort = FALSE,
                    return.groups = TRUE,
                    return.order = FALSE
                )
                rid_keys <- as.character(grp_rid[["groups"]][[1L]])
                rid_groups <- collapse::gsplit(
                    non_na_rid,
                    g = grp_rid,
                    use.g.names = FALSE
                )
            }

            legacy_keys <- character()
            legacy_groups <- list()
            if (length(na_rid)) {
                grp_leg <- collapse::GRP(
                    current_outputs[["case_id"]][na_rid],
                    sort = FALSE,
                    return.groups = TRUE,
                    return.order = FALSE
                )
                legacy_keys <- as.character(grp_leg[["groups"]][[1L]])
                legacy_groups <- collapse::gsplit(
                    na_rid,
                    g = grp_leg,
                    use.g.names = FALSE
                )
            }

            all_case_keys <- character()
            all_case_groups <- list()
            if (anyNA(results[["result_id"]])) {
                grp_all <- collapse::GRP(
                    current_outputs[["case_id"]],
                    sort = FALSE,
                    return.groups = TRUE,
                    return.order = FALSE
                )
                all_case_keys <- as.character(grp_all[["groups"]][[1L]])
                all_case_groups <- collapse::gsplit(
                    seq_len(n_cur),
                    g = grp_all,
                    use.g.names = FALSE
                )
            }

            function(result) {
                rid <- result$result_id[[1L]]
                cid <- result$case_id[[1L]]
                if (is.na(rid)) {
                    if (is.na(cid)) {
                        return(collapse::ss(
                            current_outputs,
                            integer(0L),
                            check = FALSE
                        ))
                    }
                    pos <- collapse::fmatch(cid, all_case_keys)
                    idx <- if (is.na(pos)) {
                        integer(0L)
                    } else {
                        all_case_groups[[pos]]
                    }
                    return(collapse::ss(current_outputs, idx, check = FALSE))
                }
                pos_r <- collapse::fmatch(rid, rid_keys)
                idx_r <- if (is.na(pos_r)) {
                    integer(0L)
                } else {
                    rid_groups[[pos_r]]
                }
                if (!length(legacy_keys) || is.na(cid)) {
                    return(collapse::ss(current_outputs, idx_r, check = FALSE))
                }
                pos_l <- collapse::fmatch(cid, legacy_keys)
                idx_l <- if (is.na(pos_l)) {
                    integer(0L)
                } else {
                    legacy_groups[[pos_l]]
                }
                idx <- if (!length(idx_r)) {
                    idx_l
                } else if (!length(idx_l)) {
                    idx_r
                } else {
                    sort(c(idx_r, idx_l))
                }
                collapse::ss(current_outputs, idx, check = FALSE)
            }
        },
        # }}}

        # Build one stable user-facing label from the scientific case identity,
        # avoiding opaque internal case hashes in progress displays.
        # report_case_label {{{
        report_case_label = function(case) {
            fields <- intersect(
                c("experiment_id", "variant_label", "period"),
                names(case)
            )
            values <- unlist(case[, ..fields], use.names = FALSE)
            values <- values[!is.na(values) & nzchar(as.character(values))]
            paste(as.character(values), collapse = " | ")
        },
        # }}}

        # Preserve structured case identity alongside the concise label so CLI
        # watch can render progress without reparsing human-readable messages.
        # report_case_details {{{
        report_case_details = function(case, unit_type) {
            list(
                unit_type = unit_type,
                scenario = if ("experiment_id" %in% names(case)) {
                    case$experiment_id[[1L]]
                } else {
                    NULL
                },
                period = if ("period" %in% names(case)) {
                    case$period[[1L]]
                } else {
                    NULL
                }
            )
        },
        # }}}

        # register_epw {{{
        register_epw = function(epw) {
            registered <- morph_store__register_epw(
                private$store,
                epw,
                site_id = private$site_id,
                label = private$label
            )
            private$epw_id <- registered$epw_id
            private$epw <- registered$epw
            invisible(NULL)
        },
        # }}}

        # baseline_id {{{
        baseline_id = function() {
            state__hash(
                "baseline",
                private$epw_id,
                morpher__json(private$recipe)
            )
        },
        # }}}

        # Resolve the recipe's signal-level multi-year climate aggregation spec.
        # climate_aggregate {{{
        climate_aggregate = function() {
            climate_agg__normalize(private$recipe$options$climate_aggregate)
        },
        # }}}

        # summary_id {{{
        summary_id = function(plan_id, periods, input_role = "model_future") {
            agg <- climate_agg__for_role(
                private$climate_aggregate(),
                role = input_role,
                available_years = periods[["year"]]
            )
            if (climate_agg__is_default_mean(agg)) {
                return(state__hash(
                    "summary",
                    private$epw_id,
                    paste(sort(plan_id), collapse = "\r"),
                    morpher__json(periods)
                ))
            }
            state__hash(
                "summary",
                private$epw_id,
                paste(sort(plan_id), collapse = "\r"),
                morpher__json(periods),
                paste0("climate_aggregate=", agg@cache_key)
            )
        },
        # }}}

        # morph_id {{{
        morph_id = function(
            summary_id,
            reference_summary_id,
            observed_summary_id,
            baseline_id,
            by,
            strict
        ) {
            strict_token <- if (isTRUE(strict)) {
                "strict=true"
            } else {
                "strict=false"
            }
            pieces <- list(
                "morph",
                private$epw_id,
                summary_id,
                state__chr1(reference_summary_id),
                baseline_id,
                paste(by, collapse = "\r"),
                morpher__json(private$recipe),
                strict_token
            )
            # Preserve existing morph IDs for every recipe without observations;
            # append a tagged role only when the new fourth input is present.
            if (!is.null(observed_summary_id)) {
                pieces <- c(
                    pieces,
                    list(paste0(
                        "observed_reference=",
                        observed_summary_id
                    ))
                )
            }
            do.call(state__hash, pieces)
        },
        # }}}

        # get_plan {{{
        get_plan = function(morph_id) {
            morph_store__get_plan(private$store, morph_id)
        },
        # }}}

        # summary_rows {{{
        summary_rows = function(summary_id, stat = NULL) {
            morph_store__summary_rows(private$store, summary_id, stat = stat)
        },
        # }}}

        # case_rows {{{
        case_rows = function(plan) {
            climate <- morph_store__summary_rows(
                private$store,
                plan$summary_id[[1L]],
                stat = "mean"
            )
            morph_planner__case_rows(
                climate,
                by = morph_planner__plan_by(plan),
                morph_id = plan$morph_id[[1L]]
            )
        },
        # }}}

        # preflight_role_summaries {{{
        preflight_role_summaries = function(
            summary_id,
            reference_summary_id,
            observed_summary_id,
            by,
            strict = TRUE
        ) {
            roles <- list(
                list(summary_id, by, "model_future"),
                list(
                    reference_summary_id,
                    morpher__reference_case_by(by),
                    "model_historical"
                ),
                list(
                    observed_summary_id,
                    morpher__observed_case_by(by),
                    "observed_reference"
                )
            )
            morpher__bind_diagnostics(lapply(roles, function(role) {
                if (is.null(role[[1L]])) {
                    return(morpher__empty_diagnostics())
                }
                private$preflight_summary(
                    role[[1L]],
                    role[[2L]],
                    strict = strict,
                    input_role = role[[3L]]
                )
            }))
        },
        # }}}

        # summarise_optional_role {{{
        summarise_optional_role = function(
            plan_id,
            periods,
            strict,
            overwrite,
            input_role
        ) {
            if (is.null(plan_id)) {
                return(NULL)
            }
            summary <- self$summarise_climate(
                plan_id = plan_id,
                periods = periods,
                strict = strict,
                overwrite = overwrite,
                input_role = input_role
            )
            unique(summary$summary_id)[[1L]]
        },
        # }}}

        # load_role_climate {{{
        load_role_climate = function(summary_id, required, label) {
            if (
                is.null(summary_id) ||
                    is.na(summary_id) ||
                    !nzchar(summary_id)
            ) {
                if (isTRUE(required)) {
                    cli::cli_abort(
                        "Backend {.val {private$recipe$backend}} requires {label}."
                    )
                }
                return(NULL)
            }
            private$engine_climate_data(summary_id)
        },
        # }}}

        # engine_climate_data {{{
        engine_climate_data = function(summary_id) {
            climate_summary <- morph_store__summary_rows(
                private$store,
                summary_id
            )
            if (!nrow(climate_summary)) {
                cli::cli_abort(
                    "No climate summary rows were found for summary ID {.val {summary_id}}."
                )
            }
            plan_id <- morpher__summary_plan_ids(private$store, climate_summary)
            if (!length(plan_id)) {
                cli::cli_abort(
                    "Climate summary ID {.val {summary_id}} has no source extraction-plan lineage."
                )
            }
            period_years <- morph_planner__summary_period_years(
                climate_summary,
                summary_id
            )
            window <- morph_planner__target_years(period_years, private$recipe)
            climate <- private$read_extraction_cached(
                plan_id,
                empty_message = sprintf(
                    "No extraction result files were found for climate summary ID '%s'.",
                    summary_id
                ),
                ensure_units = FALSE,
                years = window$target_years
            )
            if (!nrow(climate)) {
                cli::cli_abort(
                    "No extracted climate rows matched the stored EPW morphing periods."
                )
            }
            climate <- morpher__resolve_calendar_columns(climate)
            climate <- morpher__period_climate(
                climate,
                period_years,
                retain_padding = window$retain_padding
            )
            if (!nrow(climate)) {
                cli::cli_abort(
                    "No extracted climate rows matched the stored EPW morphing periods."
                )
            }

            if ("file_key" %in% names(climate)) {
                catalog <- morph_store__file_catalog_metadata(
                    private$store,
                    climate[["file_key"]]
                )
                if (!is.null(catalog)) {
                    climate <- collapse::join(
                        climate,
                        catalog,
                        on = "file_key",
                        how = "left",
                        multiple = TRUE,
                        sort = FALSE,
                        overid = 2L,
                        verbose = 0L
                    )
                }
            }

            if (!"units" %in% names(climate)) {
                data.table::set(
                    climate,
                    j = "units",
                    value = rep.int(NA_character_, nrow(climate))
                )
            }
            climate[]
        },
        # }}}

        # preflight_extraction {{{
        preflight_extraction = function(
            plan_id,
            periods,
            strict = TRUE,
            input_role = "model_future"
        ) {
            cache <- private$workflow_cache
            cache_key <- NULL
            if (!is.null(cache)) {
                cache_key <- private$workflow_cache_key(
                    "preflight",
                    plan_id,
                    extra = paste(
                        input_role,
                        isTRUE(strict),
                        morpher__json(periods),
                        sep = "\r"
                    )
                )
                if (exists(cache_key, envir = cache, inherits = FALSE)) {
                    return(data.table::copy(get(
                        cache_key,
                        envir = cache,
                        inherits = FALSE
                    )))
                }
            }
            store_cache <- function(diags) {
                if (!is.null(cache_key)) {
                    assign(cache_key, data.table::copy(diags), envir = cache)
                }
                diags
            }
            coverage <- private$store$coverage(plan_id = plan_id)
            cov_check <- morph_planner__preflight_extraction_coverage(
                recipe = private$recipe,
                plan_id = plan_id,
                coverage = coverage,
                strict = strict,
                input_role = input_role
            )
            if (isTRUE(cov_check$stop)) {
                return(store_cache(cov_check$diagnostics))
            }
            diagnostics <- list(cov_check$diagnostics)

            result <- morph_store__extraction_rows(private$store, plan_id)
            if (!nrow(result)) {
                diagnostics[[length(diagnostics) + 1L]] <- morpher__diagnostic(
                    stage = "extraction",
                    severity = "error",
                    code = "no_extraction_result",
                    message = "No extraction result files were found for selected plan IDs.",
                    plan_id = paste(plan_id, collapse = ", "),
                    action = "Run EsgStore$extract() first."
                )
                return(store_cache(morpher__bind_diagnostics(diagnostics)))
            }

            periods <- data.table::as.data.table(data.table::copy(periods))
            data.table::set(
                periods,
                j = "year",
                value = as.integer(periods[["year"]])
            )
            target_years <- collapse::funique(
                collapse::na_rm(periods[["year"]]),
                sort = FALSE
            )
            inspected <- morph_store__inspect_extraction_parquet(
                private$store,
                result,
                target_years = target_years
            )
            diagnostics <- c(diagnostics, inspected$diagnostics)
            if (isTRUE(inspected$stop)) {
                return(store_cache(morpher__bind_diagnostics(diagnostics)))
            }
            store_cache(morpher__bind_diagnostics(
                diagnostics,
                morph_planner__preflight_extraction_calendar(
                    recipe = private$recipe,
                    climate = inspected$climate,
                    periods = periods,
                    strict = strict,
                    input_role = input_role
                )
            ))
        },
        # }}}

        # preflight_summary {{{
        preflight_summary = function(
            summary_id,
            by,
            strict = TRUE,
            input_role = "model_future"
        ) {
            climate <- morph_store__summary_rows(
                private$store,
                summary_id,
                stat = "mean"
            )
            morph_planner__preflight_summary(
                recipe = private$recipe,
                summary_id = summary_id,
                climate = climate,
                by = by,
                strict = strict,
                input_role = input_role
            )
        },
        # }}}

        # preflight_baseline {{{
        preflight_baseline = function(baseline_id = NULL, strict = TRUE) {
            epw <- private$epw$clone()
            raw_weather <- data.table::as.data.table(epw$data())
            baseline <- if (!is.null(baseline_id)) {
                morph_store__baseline_rows(
                    private$store,
                    baseline_id,
                    stat = "mean"
                )
            } else {
                NULL
            }
            morph_planner__preflight_baseline(
                recipe = private$recipe,
                raw_weather = raw_weather,
                baseline = baseline,
                baseline_id = baseline_id,
                strict = strict
            )
        },
        # }}}

        # factor_diagnostics {{{
        factor_diagnostics = function(
            factors,
            strict = TRUE,
            morph_id = NA_character_
        ) {
            morph_planner__factor_diagnostics(
                factors = factors,
                strict = strict,
                morph_id = morph_id
            )
        },
        # }}}

        # factor_rows {{{
        factor_rows = function(
            morph_id,
            climate,
            baseline,
            by,
            strict = TRUE,
            reference = NULL
        ) {
            morph_planner__factor_rows(
                recipe = private$recipe,
                morph_id = morph_id,
                climate = climate,
                baseline = baseline,
                by = by,
                strict = strict,
                reference = reference
            )
        },
        # }}}

        # Execute one scientific case and return its complete manifest rows.
        # Keeping this boundary inside the R6 engine gives run() a safe place to
        # catch one case failure without weakening validation inside backends.
        # execute_case {{{
        execute_case = function(
            morph_id,
            case,
            climate,
            reference_climate,
            observed_climate,
            by,
            reference_by,
            observed_by,
            existing,
            overwrite,
            resume,
            plan = NULL,
            climate_index = NULL,
            reference_index = NULL,
            observed_index = NULL,
            existing_index = NULL
        ) {
            case_id <- case$case_id[[1L]]
            existing_case <- if (!is.null(existing_index)) {
                morph_planner__lookup_case_climate(existing_index, case)
            } else {
                collapse::ss(
                    existing,
                    collapse::whichv(existing[["case_id"]], case_id),
                    check = FALSE
                )
            }
            if (
                !isTRUE(overwrite) &&
                    isTRUE(resume) &&
                    morph_store__result_case_complete(
                        existing_case,
                        store_root = private$store$path,
                        store = private$store
                    )
            ) {
                return(list(
                    rows = existing_case,
                    diagnostics = morpher__empty_diagnostics(),
                    reused = TRUE
                ))
            }

            if (is.null(plan)) {
                plan <- private$get_plan(morph_id)
            }

            filter_role <- function(role_index, role_data, role_by, label) {
                if (is.null(role_index) && is.null(role_data)) {
                    return(NULL)
                }
                filtered <- if (!is.null(role_index)) {
                    morph_planner__lookup_case_climate(role_index, case)
                } else {
                    morph_planner__filter_case_climate(
                        role_data,
                        case,
                        role_by
                    )
                }
                if (!nrow(filtered)) {
                    cli::cli_abort(
                        "No {label} rows matched morphing case {.val {case_id}}."
                    )
                }
                filtered
            }
            case_climate <- filter_role(
                climate_index,
                climate,
                by,
                "extracted climate"
            )
            reference_case_climate <- filter_role(
                reference_index,
                reference_climate,
                reference_by,
                "reference climate"
            )
            observed_case_climate <- filter_role(
                observed_index,
                observed_climate,
                observed_by,
                "observed climate"
            )
            context <- morpher__context(
                epw = private$epw,
                climate = case_climate,
                reference_climate = reference_case_climate,
                observed_reference = observed_case_climate,
                recipe = private$recipe,
                by = by,
                case = case,
                strict = isTRUE(plan$strict[[1L]]),
                warning = FALSE
            )
            case_result <- morpher__run_context(context)
            diagnostics <- morpher__decorate_case_diagnostics(
                morpher__result_diagnostics(case_result),
                morph_id,
                case_id,
                case
            )
            member_records <- sequence__records(case_result)
            member_count <- length(member_records)
            process_reference <- morph_store__process_write(
                private$store,
                case_result,
                plan,
                case,
                diagnostics
            )
            # Partial recovery may retain intact weather members only when
            # surviving member Parquets remain on disk and the rerun produced the
            # same scientific products and configuration.
            existing_paths <- if ("output_path" %in% names(existing_case)) {
                as.character(existing_case[["output_path"]])
            } else {
                character()
            }
            existing_paths <- existing_paths[
                !is.na(existing_paths) & nzchar(existing_paths)
            ]
            has_reusable_members <- length(existing_paths) > 0L &&
                any(file.exists(vapply(
                    existing_paths,
                    store_abs_path,
                    character(1L),
                    root = private$store$path,
                    USE.NAMES = FALSE
                )))
            if (!overwrite && resume && has_reusable_members) {
                previous_reference <- morph_store__process_reference(
                    existing_case,
                    private$store$path,
                    store = private$store,
                    allow_pruned = TRUE
                )
                if (
                    !identical(
                        previous_reference$sha256,
                        process_reference$sha256
                    )
                ) {
                    cli::cli_abort(
                        "Process data changed during partial recovery. Rerun with `overwrite = TRUE` to keep all members consistent."
                    )
                }
            }
            rows <- vector("list", member_count)
            artifact_specs <- vector("list", member_count)
            pending_idx <- integer(member_count)
            pending_count <- 0L
            for (m_idx in seq_len(member_count)) {
                member <- member_records[[m_idx]]
                case_data <- member$data
                if (!nrow(case_data)) {
                    cli::cli_abort(
                        "No morphed data were produced for morphing case {.val {case_id}}."
                    )
                }
                path <- morph_store__result_path(
                    private$store$path,
                    morph_id,
                    case_id,
                    output_type = member$output_type,
                    sequence_id = member$sequence_id,
                    weather_year = member$weather_year
                )
                path_rel <- store_rel_path(path, root = private$store$path)
                existing_member <- collapse::ss(
                    existing_case,
                    collapse::whichv(existing_case[["output_path"]], path_rel),
                    check = FALSE
                )
                if (
                    !isTRUE(overwrite) &&
                        isTRUE(resume) &&
                        nrow(existing_member) == 1L &&
                        file.exists(path)
                ) {
                    rows[[m_idx]] <- existing_member
                    next
                }
                if (file.exists(path) && !isTRUE(overwrite)) {
                    cli::cli_abort(
                        "Morph result already exists without a complete manifest row: {.path {path}}."
                    )
                }
                case_meta <- morph_writer__case_metadata_from_case(
                    case,
                    case_data
                )
                for (name in names(case_meta)) {
                    data.table::set(
                        case_data,
                        j = name,
                        value = case_meta[[name]]
                    )
                }
                morpher__parquet_write(private$store, case_data, path)
                # Standard field roles supplement method-owned provenance so
                # every output exposes the same comparison boundary.
                provenance <- utils::modifyList(
                    member$provenance,
                    list(
                        process_data = process_reference,
                        weather_field_roles = morpher__weather_field_roles(
                            private$recipe
                        )
                    )
                )
                provenance_json <- as.character(morpher__json(provenance))
                identity <- list(
                    output_type = member$output_type,
                    sequence_id = member$sequence_id,
                    weather_year = member$weather_year,
                    calendar = member$calendar,
                    stochastic_seed = member$stochastic_seed,
                    member_count = member_count,
                    provenance_json = provenance_json
                )
                pending_count <- pending_count + 1L
                pending_idx[[pending_count]] <- m_idx
                artifact_specs[[pending_count]] <- list(
                    kind = "output",
                    path = path,
                    role = "derived",
                    project = "CMIP6",
                    metadata = c(
                        list(morph_id = morph_id, case_id = case_id),
                        identity
                    )
                )
                result_id <- if (
                    identical(member$output_type, "representative_year")
                ) {
                    state__hash(morph_id, case_id, path)
                } else {
                    state__hash(
                        morph_id,
                        case_id,
                        member$output_type,
                        member$sequence_id,
                        member$weather_year,
                        path
                    )
                }
                rows[[m_idx]] <- data.frame(
                    result_id = result_id,
                    morph_id = morph_id,
                    case_id = case_id,
                    artifact_id = NA_character_,
                    output_path = path_rel,
                    row_count = nrow(case_data),
                    identity,
                    storage_state = "internal",
                    pruned_at = state__na_utc(),
                    created_at = state__now_utc(),
                    stringsAsFactors = FALSE
                )
            }
            if (pending_count > 0L) {
                artifact_ids <- store__register_artifacts(
                    private$store,
                    artifact_specs[seq_len(pending_count)]
                )
                for (k in seq_len(pending_count)) {
                    rows[[pending_idx[[k]]]]$artifact_id <- artifact_ids[[k]]
                }
            }
            list(
                rows = data.table::rbindlist(
                    rows,
                    use.names = TRUE,
                    fill = TRUE
                ),
                diagnostics = diagnostics,
                reused = FALSE
            )
        }
        # }}}
    )
)
# }}}

# vim: fdm=marker :
