# epwshiftr_cli_morph {{{
epwshiftr_cli_morph <- function(
    store,
    command,
    args,
    json = FALSE,
    jsonl = FALSE,
    quiet = FALSE
) {
    ui_cmds <- list(
        run = epwshiftr_cli_morph_run,
        epw = epwshiftr_cli_morph_epw,
        retry = epwshiftr_cli_morph_retry
    )
    if (command %in% names(ui_cmds)) {
        return(ui_cmds[[command]](
            store,
            args,
            json = json,
            jsonl = jsonl,
            quiet = quiet
        ))
    }
    switch(
        command,
        variables = epwshiftr_cli_morph_variables(args),
        transforms = cli_morph__transforms(args),
        describe = cli_morph__describe(args),
        status = epwshiftr_cli_morph_status(store, args),
        outputs = epwshiftr_cli_morph_outputs(store, args),
        epwshiftr_cli_usage_abort(sprintf("Unknown morph command: %s", command))
    )
}
# }}}

# cli_morph__attach_ids {{{
cli_morph__attach_ids <- function(x, stage) {
    result <- data.table::as.data.table(data.table::copy(x))
    ids <- shift_inspect__ids(stage)
    n <- nrow(result)
    for (col in c("run_id", "step_id")) {
        if (!is.null(ids[[col]])) {
            data.table::set(result, j = col, value = rep_len(ids[[col]], n))
        }
    }
    result[]
}
# }}}

# epwshiftr_cli_morph_variables {{{
epwshiftr_cli_morph_variables <- function(args) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        options = c("--scale", "--method", "--reconstruction"),
        multi_options = "--option",
        no_positionals = TRUE
    )
    transform <- cli_morph__transform(parsed)
    requirements <- morpher__variable_requirements(
        transform__recipe(transform)
    )
    # List the actual source variables participating in the required
    # alternatives, rather than canonical variables such as HURS when an
    # option selects the HUSS + TAS + PS derivation path.
    variables <- unique(unlist(
        requirements,
        recursive = TRUE,
        use.names = FALSE
    ))
    data.table::data.table(variable_id = variables)
}
# }}}

# Return the public transform catalog through the standalone morph command
# without exposing backend or internal recipe identifiers.
# cli_morph__transforms {{{
cli_morph__transforms <- function(args) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        options = c("--scale", "--method", "--status"),
        no_positionals = TRUE
    )
    catalog <- weather_transforms()
    for (field in c("scale", "method", "status")) {
        value <- parsed$options[[paste0("--", field)]]
        if (!is.null(value)) {
            catalog <- catalog[catalog[[field]] %in% epwshiftr_cli_csv(value)]
        }
    }
    # JSON consumers receive role contracts as plain data rather than S7
    # objects, retaining AND/OR variable alternatives and source frequencies.
    for (field in c("required_inputs", "optional_inputs")) {
        data.table::set(
            catalog,
            j = field,
            value = lapply(catalog[[field]], transform__input_contract_value)
        )
    }
    catalog
}
# }}}

# List effective public settings from the constructor's canonical defaults.
# Signal overrides use VARIABLE.SETTING keys accepted by --option; adapter
# controls keep their existing flat names. Constraints stay in the validator.
# cli_morph__option_rows {{{
cli_morph__option_rows <- function(transform) {
    options <- transform@options
    signal <- options$signal_overrides
    options$signal_overrides <- NULL
    for (variable in names(signal)) {
        for (setting in names(signal[[variable]])) {
            options[paste(variable, setting, sep = ".")] <-
                list(signal[[variable]][[setting]])
        }
    }
    data.table::data.table(
        option = names(options),
        type = vapply(options, typeof, character(1L)),
        value = vapply(
            options,
            function(value) {
                if (is.null(value)) {
                    "NULL"
                } else {
                    paste(
                        utils::capture.output(dput(value)),
                        collapse = " "
                    )
                }
            },
            character(1L)
        )
    )
}
# }}}

# Describe and locally validate one method configuration without opening a
# store or contacting a data provider. The selected options use the same
# constructor and validation path as actual morph execution.
# cli_morph__describe {{{
cli_morph__describe <- function(args) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        options = c("--scale", "--method", "--reconstruction"),
        multi_options = "--option",
        no_positionals = TRUE
    )
    transform <- cli_morph__transform(parsed)
    record <- transform__record(transform@scale, transform@method)
    defaults <- transform__new(
        transform@scale,
        transform@method,
        if (length(record$reconstructions) > 1L) {
            transform@reconstruction
        } else {
            NULL
        }
    )
    options <- cli_morph__option_rows(transform)
    default_options <- cli_morph__option_rows(defaults)
    data.table::set(
        options,
        j = "default",
        value = default_options$value[match(
            options$option,
            default_options$option
        )]
    )
    list(
        method = transform@method,
        label = transform@label,
        scale = transform@scale,
        status = transform@status,
        evidence = transform@evidence,
        references = transform@references,
        reconstruction = transform@reconstruction_label,
        reconstruction_choices = if (length(record$reconstructions) > 1L) {
            record$reconstructions
        } else {
            character()
        },
        required_inputs = transform__input_contract_value(
            transform@required_inputs
        ),
        optional_inputs = transform__input_contract_value(
            transform@optional_inputs
        ),
        source_frequencies = transform@source_frequencies,
        output_type = transform@output_type,
        stochastic_variables = transform@stochastic_variables,
        options = options,
        validation = "Options validated by the method constructor; use --option KEY=VALUE to check candidate settings.",
        field_roles = morpher__weather_field_roles(transform__recipe(transform))
    )
}
# }}}

# Coerce scalar CLI option values before the public constructor validates the
# selected scientific method's option schema.
# cli_morph__option_value {{{
cli_morph__option_value <- function(value) {
    if (length(value) != 1L) {
        return(value)
    }
    if (grepl("^[[:space:]]*[\\[{]", value)) {
        parsed <- tryCatch(
            jsonlite::fromJSON(value, simplifyVector = TRUE),
            error = function(error) {
                epwshiftr_cli_usage_abort(sprintf(
                    "Invalid JSON transform option: %s",
                    conditionMessage(error)
                ))
            }
        )
        return(parsed)
    }
    lowered <- tolower(value)
    if (lowered %in% c("true", "false")) {
        return(identical(lowered, "true"))
    }
    numeric_value <- suppressWarnings(as.numeric(value))
    if (!is.na(numeric_value) && is.finite(numeric_value)) {
        if (grepl("^[+-]?[0-9]+$", value)) {
            return(as.integer(numeric_value))
        }
        return(numeric_value)
    }
    value
}
# }}}

# Preserve JSON arrays and objects until their typed parser runs. Generic ESGF
# filters use comma-separated values, but scientific options must retain JSON
# punctuation and reject duplicate keys instead of silently overwriting them.
# cli_morph__parse_options {{{
cli_morph__parse_options <- function(values) {
    out <- list()
    for (value in values) {
        if (!grepl("=", value, fixed = TRUE)) {
            epwshiftr_cli_usage_abort("--option expects KEY=VALUE.")
        }
        key <- trimws(sub("=.*$", "", value))
        if (!nzchar(key) || key %in% names(out)) {
            epwshiftr_cli_usage_abort(sprintf(
                "Empty or duplicate transform option: %s.",
                key
            ))
        }
        out[key] <- list(cli_morph__option_value(sub("^[^=]*=", "", value)))
    }
    cli_morph__transform_options(out)
}
# }}}

# Expand VARIABLE.SETTING CLI keys into the variable-specific lists accepted
# by multivariable transform constructors while retaining flat daily settings.
# cli_morph__transform_options {{{
cli_morph__transform_options <- function(options) {
    checkmate::assert_list(options, names = "unique")
    if (!length(options)) {
        return(options)
    }
    resolved <- list()
    for (key in names(options)) {
        pieces <- strsplit(key, ".", fixed = TRUE)[[1L]]
        if (length(pieces) == 1L) {
            if (key %in% names(resolved)) {
                epwshiftr_cli_usage_abort(sprintf(
                    "Duplicate transform option: %s.",
                    key
                ))
            }
            resolved[[key]] <- options[[key]]
            next
        }
        if (length(pieces) != 2L || any(!nzchar(pieces))) {
            epwshiftr_cli_usage_abort(sprintf(
                "Transform option keys may contain at most one variable separator: %s.",
                key
            ))
        }
        variable <- pieces[[1L]]
        setting <- pieces[[2L]]
        if (
            !is.null(resolved[[variable]]) &&
                !is.list(resolved[[variable]])
        ) {
            epwshiftr_cli_usage_abort(sprintf(
                "Transform option %s mixes scalar and variable-specific values.",
                variable
            ))
        }
        resolved[[variable]][[setting]] <- options[[key]]
    }
    resolved
}
# }}}

# Build a public transform from standalone morph command flags so CLI and R
# callers share the same registry, validation, and canonical defaults.
# cli_morph__transform {{{
cli_morph__transform <- function(parsed) {
    scale <- epwshiftr_cli_choice(
        parsed$options[["--scale"]],
        WEATHER_TRANSFORM_SCALES,
        "--scale",
        default = "monthly"
    )
    method <- epwshiftr_cli_config_string(
        parsed$options[["--method"]],
        default = "original_morphing"
    )
    reconstruction <- epwshiftr_cli_config_string(
        parsed$options[["--reconstruction"]],
        default = NULL
    )
    options <- cli_morph__parse_options(parsed$options[["--option"]])
    constructor <- get(
        paste0(scale, "_transform"),
        mode = "function",
        inherits = TRUE
    )
    do.call(
        constructor,
        c(list(method = method, reconstruction = reconstruction), options)
    )
}
# }}}

# cli_morph__parse_references {{{
cli_morph__parse_references <- function(parsed) {
    reference_mode <- epwshiftr_cli_choice(
        parsed$options[["--reference"]],
        c("historical", "plan"),
        "--reference",
        default = NULL
    )
    reference_plan_id <- epwshiftr_cli_ids(
        parsed$options[["--reference-plan"]],
        "--reference-plan",
        required = FALSE
    )
    if (is.null(reference_mode) && length(reference_plan_id)) {
        reference_mode <- "plan"
    }
    if (
        is.null(reference_mode) &&
            length(parsed$options[["--reference-period"]])
    ) {
        epwshiftr_cli_usage_abort(
            "--reference-period requires --reference or --reference-plan."
        )
    }
    if (
        !identical(reference_mode, "historical") &&
            (length(parsed$options[["--reference-filter"]]) ||
                length(parsed$options[["--reference-option"]]))
    ) {
        epwshiftr_cli_usage_abort(
            "--reference-filter and --reference-option require --reference historical."
        )
    }
    reference <- NULL
    if (!is.null(reference_mode)) {
        reference_periods <- epwshiftr_cli_periods_from_cli(
            parsed$options[["--reference-period"]]
        )
        if (identical(reference_mode, "historical")) {
            if (length(reference_plan_id)) {
                epwshiftr_cli_usage_abort(
                    "--reference-plan cannot be used with --reference historical."
                )
            }
            reference <- shift_reference__historical(
                reference_periods,
                filters = epwshiftr_cli_key_value_list(
                    parsed$options[["--reference-filter"]],
                    "--reference-filter"
                ),
                options = epwshiftr_cli_key_value_list(
                    parsed$options[["--reference-option"]],
                    "--reference-option"
                )
            )
        } else {
            if (!length(reference_plan_id)) {
                epwshiftr_cli_usage_abort(
                    "--reference-plan is required when --reference is plan."
                )
            }
            reference <- shift_reference(
                plan_id = reference_plan_id,
                periods = reference_periods
            )
        }
    }
    calibration <- NULL
    observed_plan_id <- epwshiftr_cli_ids(
        parsed$options[["--observed-plan"]],
        "--observed-plan",
        required = FALSE
    )
    if (length(observed_plan_id)) {
        calibration <- shift_reference(
            plan_id = observed_plan_id,
            periods = epwshiftr_cli_periods_from_cli(
                parsed$options[["--observed-period"]]
            ),
            role = "observed_reference"
        )
    } else if (length(parsed$options[["--observed-period"]])) {
        epwshiftr_cli_usage_abort(
            "--observed-period requires --observed-plan."
        )
    }
    list(reference = reference, calibration = calibration)
}
# }}}

# epwshiftr_cli_morph_run {{{
epwshiftr_cli_morph_run <- function(
    store,
    args,
    json = FALSE,
    jsonl = FALSE,
    quiet = FALSE
) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        flags = CLI_RUN_FLAGS,
        options = c(
            "--plan",
            "--reference",
            "--reference-plan",
            "--epw",
            "--scale",
            "--method",
            "--reconstruction",
            "--strict",
            "--by",
            "--observed-plan"
        ),
        multi_options = c(
            "--period",
            "--reference-period",
            "--reference-filter",
            "--reference-option",
            "--observed-period",
            "--option"
        ),
        no_positionals = TRUE
    )
    periods <- epwshiftr_cli_periods_from_cli(parsed$options[["--period"]])
    refs <- cli_morph__parse_references(parsed)
    strict <- epwshiftr_cli_bool(
        parsed$options[["--strict"]],
        "--strict",
        default = TRUE
    )
    plan_id <- epwshiftr_cli_required_ids(parsed, "--plan")
    epw <- epwshiftr_cli_required_option(parsed, "--epw")
    transform <- cli_morph__transform(parsed)
    by <- epwshiftr_cli_config_character(
        parsed$options[["--by"]],
        default = c("source_id", "experiment_id", "variant_label", "period")
    )
    climate <- epwshiftr_cli_climate_stage_from_plan(
        store,
        plan_id,
        periods,
        epw
    )
    morphed <- shift_morph(
        climate,
        baseline = epw,
        transform = transform,
        reference = refs$reference,
        calibration = refs$calibration,
        by = by,
        strict = strict,
        overwrite = isTRUE(parsed$flags[["--overwrite"]]),
        resume = !isTRUE(parsed$flags[["--no-resume"]]),
        ui = epwshiftr_cli_task_ui(
            parsed,
            json = json,
            jsonl = jsonl,
            quiet = quiet
        )
    )
    result <- epwshiftr_cli_morph_workflow_result(morphed@meta$workflow)
    ids <- shift_inspect__ids(morphed)
    result$run_id <- ids$run_id
    result$step_id <- ids$step_id
    result
}
# }}}

# epwshiftr_cli_morph_epw {{{
epwshiftr_cli_morph_epw <- function(
    store,
    args,
    json = FALSE,
    jsonl = FALSE,
    quiet = FALSE
) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        flags = CLI_RUN_FLAGS,
        options = c("--morph", "--dir", "--separate"),
        no_positionals = TRUE
    )
    morph_id <- epwshiftr_cli_required_ids(parsed, "--morph")
    morphed <- epwshiftr_cli_morphed_stage_from_morph_id(store, morph_id)
    outputs <- shift_write(
        morphed,
        dir = epwshiftr_cli_config_string(
            parsed$options[["--dir"]],
            default = "outputs/future-epw"
        ),
        separate = epwshiftr_cli_bool(
            parsed$options[["--separate"]],
            "--separate",
            default = TRUE
        ),
        overwrite = isTRUE(parsed$flags[["--overwrite"]]),
        resume = !isTRUE(parsed$flags[["--no-resume"]]),
        ui = epwshiftr_cli_task_ui(
            parsed,
            json = json,
            jsonl = jsonl,
            quiet = quiet
        )
    )
    cli_morph__attach_ids(shift_outputs(outputs), outputs)
}
# }}}

# epwshiftr_cli_morph_retry {{{
epwshiftr_cli_morph_retry <- function(
    store,
    args,
    json = FALSE,
    jsonl = FALSE,
    quiet = FALSE
) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        flags = c("--run", CLI_RUN_FLAGS),
        options = c("--morph", "--status"),
        no_positionals = TRUE
    )
    statuses <- cli_retry__resolve_statuses(
        parsed$options[["--status"]],
        c(
            "planned",
            "running",
            "blocked",
            "failed",
            "result_partial",
            "result_done",
            "epw_partial",
            "epw_written"
        )
    )
    candidates <- epwshiftr_cli_morph_status_rows(
        store,
        epwshiftr_cli_ids(
            parsed$options[["--morph"]],
            "--morph",
            required = FALSE
        )
    )
    retry <- cli_retry__prepare_candidates(
        candidates,
        statuses,
        parsed$flags[["--run"]]
    )
    if (!retry$execute) {
        return(retry$candidates)
    }
    candidates <- retry$candidates
    ui <- epwshiftr_cli_task_ui(
        parsed,
        json = json,
        jsonl = jsonl,
        quiet = quiet
    )
    results <- vector("list", nrow(candidates))
    for (i in seq_len(nrow(candidates))) {
        previous <- epwshiftr_cli_morphed_stage_from_morph_id(
            store,
            candidates$morph_id[[i]]
        )
        morphed <- shift_morph(
            previous@meta$climate,
            baseline = previous@meta$baseline,
            transform = previous@meta$transform,
            reference = previous@meta$reference,
            calibration = shift_stage__coalesce(
                previous@meta$calibration,
                previous@meta$observed_reference
            ),
            by = previous@meta$by,
            strict = previous@meta$strict,
            overwrite = isTRUE(parsed$flags[["--overwrite"]]),
            resume = !isTRUE(parsed$flags[["--no-resume"]]),
            ui = ui
        )
        results[[i]] <- cli_morph__attach_ids(morphed@meta$results, morphed)
    }
    data.table::rbindlist(results, use.names = TRUE, fill = TRUE)
}
# }}}

# epwshiftr_cli_morph_status {{{
epwshiftr_cli_morph_status <- function(store, args) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        options = "--morph",
        no_positionals = TRUE
    )
    epwshiftr_cli_morph_status_rows(
        store,
        epwshiftr_cli_ids(
            parsed$options[["--morph"]],
            "--morph",
            required = FALSE
        )
    )
}
# }}}

# epwshiftr_cli_morph_outputs {{{
epwshiftr_cli_morph_outputs <- function(store, args) {
    parsed <- epwshiftr_cli_parse_command(
        args,
        options = "--morph",
        no_positionals = TRUE
    )
    epwshiftr_cli_morph_output_rows(
        store,
        epwshiftr_cli_ids(
            parsed$options[["--morph"]],
            "--morph",
            required = FALSE
        )
    )
}
# }}}

# epwshiftr_cli_morph_output_rows {{{
epwshiftr_cli_morph_output_rows <- function(store, morph_id = NULL) {
    if (is.null(morph_id)) {
        return(store$query("SELECT * FROM epw_output"))
    }
    shift_inspect__epw_output_rows(store, morph_id)
}
# }}}

# epwshiftr_cli_morph_status_rows {{{
epwshiftr_cli_morph_status_rows <- function(store, morph_id = NULL) {
    if (is.null(morph_id)) {
        return(store$query("SELECT * FROM epw_morph_plan"))
    }
    shift_inspect__morph_plan(store, morph_id)
}
# }}}

# epwshiftr_cli_morph_workflow_result {{{
epwshiftr_cli_morph_workflow_result <- function(workflow) {
    list(
        status = if (nrow(workflow$plan)) {
            workflow$plan$status[[1L]]
        } else {
            NA_character_
        },
        plan_id = unique(workflow$climate$plan_id),
        morph_id = unique(workflow$plan$morph_id),
        diagnostic_count = nrow(workflow$diagnostics),
        plan = workflow$plan,
        results = workflow$results
    )
}
# }}}

# vim: fdm=marker :
