#' @include weather-transform.R
NULL

# Apply Dataset filter precedence shared by public and batch discovery.
# Request identity is supplied directly to shift_request() by each caller.
# availability__filters {{{
availability__filters <- function(filters, selections) {
    # Core selections have one owner in both discovery entry points.
    filters[c(
        "project",
        "source_id",
        "experiment_id",
        "variant_label",
        "member_id",
        "variable_id",
        "frequency",
        "type",
        "table_id"
    )] <- NULL
    utils::modifyList(
        filters,
        c(
            compact_list(selections),
            list(
                latest = TRUE,
                # Honor an explicit replica filter; keep primary-only discovery
                # as the default when the caller has not selected a policy.
                replica = if ("replica" %in% names(filters)) {
                    filters$replica
                } else {
                    FALSE
                },
                fields = AVAILABILITY__DATASET_FIELDS
            )
        )
    )
}
# }}}

# Dataset fields retained by the public CMIP6 availability query.
AVAILABILITY__DATASET_FIELDS <- c(
    "id",
    "source_id",
    "experiment_id",
    "variant_label",
    "member_id",
    "frequency",
    "table_id",
    "variable_id",
    "grid_label",
    "data_node",
    "index_node",
    "instance_id",
    "master_id",
    "version",
    "latest",
    "replica",
    "number_of_files",
    "size"
)

# Return a typed empty availability table with the public column contract.
# availability__empty {{{
availability__empty <- function() {
    data.table::data.table(
        source_id = character(),
        variant_label = character(),
        grid_label = character(),
        frequency = character(),
        frequency_spec = vector("list", 0L),
        table_id = character(),
        table = vector("list", 0L),
        complete = logical(),
        complete_experiments = integer(),
        required_experiments = integer(),
        available_pairs = integer(),
        required_pairs = integer(),
        missing = character(),
        index_node = character()
    )
}
# }}}

# Reduce variable-specific Dataset records to one row per stable CMIP6 identity.
# availability__summarize {{{
availability__summarize <- function(
    datasets,
    experiments,
    variables,
    frequency,
    table,
    index_node
) {
    frequencies <- shift_spec__cmip6_variable_frequencies(variables, frequency)
    table <- shift_spec__cmip6_table_spec(table)
    tables <- if (is.null(table)) {
        NULL
    } else {
        shift_spec__cmip6_variable_tables(variables, frequency, table)
    }
    # Share the narrow catalog with method discovery. Variable queries require
    # usable partitions; method queries retain them to explain rejections.
    catalog <- eligibility__catalog(datasets)
    keep_idx <- catalog[["experiment_id"]] %iin% experiments
    if (length(keep_idx)) {
        tbl_vals <- catalog[["table_id"]][keep_idx]
        keep_idx <- keep_idx[!is.na(tbl_vals) & nzchar(tbl_vals)]
    }
    catalog <- collapse::ss(catalog, keep_idx, check = FALSE)
    requested <- data.table::data.table(
        variable_id = variables,
        frequency = unname(frequencies)
    )
    match_fields <- c("variable_id", "frequency")
    if (!is.null(tables)) {
        data.table::set(requested, j = "table_id", value = unname(tables))
        match_fields <- c(match_fields, "table_id")
    }
    catalog <- collapse::join(
        catalog,
        requested,
        on = match_fields,
        how = "semi",
        verbose = 0L,
        overid = 2L
    )
    if (!nrow(catalog)) {
        return(availability__empty())
    }

    identity_fields <- c("source_id", "variant_label", "grid_label")
    if (is.null(tables)) {
        # Rank tables across all identities together: experiment coverage,
        # conventional frequency table, then lexical order. A variable must
        # keep the same table across experiments; never stitch tables together.
        score_cols <- c(identity_fields, "variable_id", "table_id", "frequency")
        score_grp <- collapse::GRP(catalog, score_cols, sort = FALSE)
        scores <- data.table::as.data.table(data.table::copy(
            score_grp[["groups"]]
        ))
        data.table::set(
            scores,
            j = "coverage",
            value = as.integer(collapse::fndistinct(
                catalog[["experiment_id"]],
                g = score_grp,
                use.g.names = FALSE
            ))
        )
        preferred <- eligibility__conventional_tables(scores[["frequency"]])
        data.table::set(
            scores,
            j = "preferred",
            value = as.integer(
                is.na(preferred) | scores[["table_id"]] != preferred
            )
        )
        selection_fields <- c(identity_fields, "variable_id", "table_id")
        selected <- eligibility__select_top_partition(
            scores,
            group_cols = c(identity_fields, "variable_id"),
            order_cols = c("coverage", "preferred", "table_id"),
            order_dirs = c(-1L, 1L, 1L),
            keep_cols = selection_fields
        )
        catalog <- collapse::join(
            catalog,
            selected,
            on = selection_fields,
            how = "semi",
            verbose = 0L,
            overid = 2L
        )
    }
    required <- data.table::CJ(
        experiment_id = as.character(experiments),
        variable_id = as.character(variables),
        unique = TRUE
    )
    frequency_label <- paste(
        collapse::funique(unname(frequencies)),
        collapse = "+"
    )
    required_experiments <- collapse::fnunique(required$experiment_id)
    n_req <- nrow(required)
    req_exp <- required[["experiment_id"]]
    req_labels <- sprintf(
        "%s:%s",
        required[["experiment_id"]],
        required[["variable_id"]]
    )

    # Pre-match catalog rows to the required (experiment, variable) grid and
    # group once by identity, avoiding per-identity data.table anti-joins.
    cat_req_id <- collapse::fmatch(
        list(catalog[["experiment_id"]], catalog[["variable_id"]]),
        list(required[["experiment_id"]], required[["variable_id"]]),
        nomatch = NA_integer_,
        overid = 2L
    )
    cat_var <- catalog[["variable_id"]]
    cat_tbl <- catalog[["table_id"]]
    id_grp <- collapse::GRP(catalog, identity_fields, sort = FALSE)
    id_rows <- collapse::gsplit(seq_len(nrow(catalog)), id_grp)
    n_ids <- id_grp[["N.groups"]]

    out_table_id <- character(n_ids)
    out_table <- vector("list", n_ids)
    out_complete <- logical(n_ids)
    out_complete_exp <- integer(n_ids)
    out_avail_pairs <- integer(n_ids)
    out_missing <- rep.int(NA_character_, n_ids)

    fixed_display_tables <- if (!is.null(tables)) {
        dtbl <- sort(collapse::funique(unname(tables)))
        paste(dtbl[!is.na(dtbl) & nzchar(dtbl)], collapse = "+")
    } else {
        NULL
    }

    for (g_i in seq_len(n_ids)) {
        idx <- id_rows[[g_i]]
        if (is.null(tables)) {
            t_pos <- collapse::fmatch(
                variables,
                cat_var[idx],
                nomatch = NA_integer_
            )
            sel_tbl <- stats::setNames(cat_tbl[idx][t_pos], variables)
            dtbl <- sort(collapse::na_rm(collapse::funique(unname(sel_tbl))))
            dtbl <- dtbl[nzchar(dtbl)]
            out_table_id[[g_i]] <- paste(dtbl, collapse = "+")
            out_table[[g_i]] <- sel_tbl
        } else {
            out_table_id[[g_i]] <- fixed_display_tables
            out_table[[g_i]] <- tables
        }

        obs_ids <- collapse::na_rm(collapse::funique(cat_req_id[idx]))
        n_obs <- length(obs_ids)
        out_avail_pairs[[g_i]] <- n_obs
        if (n_obs == n_req) {
            out_complete[[g_i]] <- TRUE
            out_complete_exp[[g_i]] <- required_experiments
        } else {
            present <- logical(n_req)
            present[obs_ids] <- TRUE
            miss_idx <- collapse::whichv(present, FALSE)
            out_complete[[g_i]] <- FALSE
            out_complete_exp[[g_i]] <- required_experiments -
                collapse::fnunique(req_exp[miss_idx])
            out_missing[[g_i]] <- paste(req_labels[miss_idx], collapse = "; ")
        }
    }

    summary <- data.table::as.data.table(data.table::copy(id_grp[["groups"]]))
    data.table::set(
        summary,
        j = "frequency",
        value = rep.int(frequency_label, n_ids)
    )
    data.table::set(
        summary,
        j = "frequency_spec",
        value = list(rep(list(frequencies), n_ids))
    )
    data.table::set(summary, j = "table_id", value = out_table_id)
    data.table::set(summary, j = "table", value = list(out_table))
    data.table::set(summary, j = "complete", value = out_complete)
    data.table::set(
        summary,
        j = "complete_experiments",
        value = out_complete_exp
    )
    data.table::set(
        summary,
        j = "required_experiments",
        value = rep.int(required_experiments, n_ids)
    )
    data.table::set(summary, j = "available_pairs", value = out_avail_pairs)
    data.table::set(
        summary,
        j = "required_pairs",
        value = rep.int(n_req, n_ids)
    )
    data.table::set(summary, j = "missing", value = out_missing)
    data.table::set(
        summary,
        j = "index_node",
        value = rep.int(index_node, n_ids)
    )
    data.table::setorderv(
        summary,
        c("complete", "source_id", "variant_label", "grid_label"),
        c(-1L, 1L, 1L, 1L),
        na.last = TRUE
    )
    summary
}
# }}}

# Collect Dataset records through the existing store-native query workflow.
# availability__collect {{{
availability__collect <- function(request, store, ui) {
    result <- shift_datasets(
        request,
        all = TRUE,
        limit = FALSE,
        store = store,
        ui = ui
    )
    data.table::as.data.table(result$to_data_table())
}
# }}}

# Resolve one or more public index-node names/URLs to unique normalized endpoints.
# availability__index_nodes {{{
availability__index_nodes <- function(index_nodes) {
    query__normalize_nodes(index_nodes, default = "DKRZ")
}
# }}}

# Attach the chosen future input specification to each public method row.
# Full requirement diagnostics remain internal; rejected rows retain missing reasons.
# availability__method_summary {{{
availability__method_summary <- function(evaluated, index_node) {
    identity <- c("source_id", "variant_label", "grid_label")
    req_tbl <- evaluated$requirements
    fut_idx <- collapse::whichv(req_tbl[["role"]], "model_future")
    details <- data.table::as.data.table(collapse::ss(
        req_tbl,
        fut_idx,
        c(
            identity,
            "transform_key",
            "path_id",
            "experiment_id",
            "variables",
            "frequency_spec",
            "table"
        ),
        check = FALSE
    ))
    data.table::setnames(details, "experiment_id", "scenario")
    result <- collapse::join(
        evaluated$matrix,
        details,
        on = c(identity, "transform_key", "path_id", "scenario"),
        how = "left",
        multiple = FALSE,
        sort = FALSE,
        verbose = 0L,
        overid = 2L
    )
    data.table::set(
        result,
        j = "index_node",
        value = rep(index_node, nrow(result))
    )
    data.table::setcolorder(
        result,
        c(
            names(evaluated$matrix),
            "variables",
            "frequency_spec",
            "table",
            "index_node"
        )
    )
    data.table::setorderv(result, c(identity, "transform_key", "scenario"))
    result
}
# }}}

#' Query CMIP6 availability by variables or weather methods
#'
#' Query shared CMIP6 Dataset metadata and identify model/member/grid identities
#' that satisfy requested variables or registered weather-method inputs.
#' ESGF treats multiple variables as OR alternatives; required AND combinations
#' are evaluated locally with `data.table`.
#'
#' @param variables CMIP6 variable IDs that must all be present. Supply either
#'   `variables` or `transform`, not both.
#' @param scenarios Future CMIP6 experiment IDs.
#' @param include_historical For variable queries, require the same variables
#'   for the `"historical"` experiment. For method queries, historical inputs
#'   come from the method contract; leave this argument unspecified.
#' @param model Optional CMIP6 source/model IDs. `NULL` discovers all models.
#' @param member Optional CMIP6 variant labels. `NULL` discovers all members.
#' @param grid Optional single CMIP6 grid label.
#' @param frequency For variable queries, a scalar frequency or named vector
#'   assigning a frequency to each variable. Method queries infer frequencies
#'   from their contracts; leave this argument unspecified.
#' @param table For variable queries, an optional scalar or named per-variable
#'   table selection. `NULL` discovers tables. Method queries discover tables
#'   at the frequencies declared by their contracts; leave this unspecified.
#' @param activity Future CMIP6 activity ID.
#' @param historical_activity Historical CMIP6 activity ID.
#' @param index_nodes One or more ESGF index-node names or URLs tried in order
#'   on failover. `NULL` uses DKRZ; `"ORNL"` and `"LLNL"` use the ORNL ESGF 1.5
#'   Bridge endpoint.
#' @param data_node Optional ESGF data-node filter.
#' @param filters Additional named ESGF filters. Core availability arguments
#'   take precedence when names overlap.
#' @param store Optional [esg_store()] or store path used for query caching.
#' @param ui Shift UI configuration from [shift_ui()].
#' @param transform One `WeatherTransformSpec`, a list of them (created by
#'   [monthly_transform()], [daily_transform()], or [hourly_transform()]), or a
#'   character vector of unambiguous method keys such as
#'   `c("qdm", "sobie_curry")`. Mutually exclusive with `variables`.
#' @param common For method queries, a logical flag. `TRUE` (default, matching
#'   [shift_cmip6()]) requires eligibility for every selected method; `FALSE`
#'   selects candidates separately for each method.
#' @param include_optional_historical For method queries, include historical
#'   model inputs that the method declares optional. Mandatory inputs are always
#'   required regardless of this flag.
#'
#' @return A `data.table`, including when there are no matching identities.
#'   Variable queries return one row per model/member/grid identity, retaining
#'   the existing `complete`, coverage counts, `missing`, `frequency_spec`, and
#'   `table` columns. Method queries return one row per identity/method/scenario:
#'   `catalog_eligible` describes that scenario including required history;
#'   `method_eligible` requires a single input path across all requested scenarios;
#'   `common_eligible` requires all methods; `selected` applies `common`.
#'   `missing` explains rejections. List columns `variables`, `frequency_spec`,
#'   and `table` describe the chosen future input path. `transform_key`
#'   distinguishes method configurations. `period_coverage`, `readability`,
#'   and `quality` remain `"not_checked"`.
#'
#' @details
#' All selected methods share one logical Dataset query for the union of their
#' required variables, frequencies, and experiments. The existing query layer
#' handles pagination and response caching; one logical query may require
#' multiple HTTP requests. No File catalog or NetCDF values are downloaded.
#' Dataset availability does not establish requested-year coverage or scientific
#' quality. Incomplete identities found in the shared catalog remain visible.
#' Entirely absent identities cannot be inferred from an empty catalog.
#' Future and historical model inputs must share a variable combination,
#' matching the requirements of the execution resolver.
#'
#' @examples
#' \dontrun{
#' models <- shift_cmip6_avail(
#'     transform = c("qdm", "sobie_curry"),
#'     scenarios = c("ssp245", "ssp585")
#' )
#' models[selected == TRUE]
#'
#' temperature <- shift_cmip6_avail(
#'     variables = "tas", scenarios = "ssp245", frequency = "day"
#' )
#' temperature[complete == TRUE]
#' }
#'
#' @export
# shift_cmip6_avail {{{
shift_cmip6_avail <- function(
    variables = NULL,
    scenarios = c("ssp245", "ssp585"),
    include_historical = TRUE,
    model = NULL,
    member = NULL,
    grid = NULL,
    frequency = "day",
    table = NULL,
    activity = "ScenarioMIP",
    historical_activity = "CMIP",
    index_nodes = NULL,
    data_node = NULL,
    filters = list(),
    store = NULL,
    ui = shift_ui(),
    transform = NULL,
    common = TRUE,
    include_optional_historical = FALSE
) {
    availability__run(
        variables = variables,
        scenarios = scenarios,
        include_historical = include_historical,
        model = model,
        member = member,
        grid = grid,
        frequency = frequency,
        table = table,
        activity = activity,
        historical_activity = historical_activity,
        index_nodes = index_nodes,
        data_node = data_node,
        filters = filters,
        store = store,
        ui = ui,
        transform = transform,
        common = common,
        include_optional_historical = include_optional_historical,
        frequency_supplied = !missing(frequency),
        table_supplied = !missing(table),
        include_historical_supplied = !missing(include_historical),
        common_supplied = !missing(common),
        include_optional_historical_supplied = !missing(
            include_optional_historical
        )
    )
}
# }}}

# Internal availability query engine accepting an explicit catalog_reader port
# so callers and tests can inject in-memory Dataset adapters without mocking.
# availability__run {{{
availability__run <- function(
    variables = NULL,
    scenarios = c("ssp245", "ssp585"),
    include_historical = TRUE,
    model = NULL,
    member = NULL,
    grid = NULL,
    frequency = "day",
    table = NULL,
    activity = "ScenarioMIP",
    historical_activity = "CMIP",
    index_nodes = NULL,
    data_node = NULL,
    filters = list(),
    store = NULL,
    ui = shift_ui(),
    transform = NULL,
    common = TRUE,
    include_optional_historical = FALSE,
    catalog_reader = NULL,
    frequency_supplied = FALSE,
    table_supplied = FALSE,
    include_historical_supplied = FALSE,
    common_supplied = FALSE,
    include_optional_historical_supplied = FALSE
) {
    checkmate::assert_character(
        scenarios,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE
    )
    checkmate::assert_character(
        model,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    checkmate::assert_character(
        member,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE,
        null.ok = TRUE
    )
    checkmate::assert_string(grid, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_string(activity, min.chars = 1L)
    checkmate::assert_string(historical_activity, min.chars = 1L)
    checkmate::assert_string(data_node, min.chars = 1L, null.ok = TRUE)
    checkmate::assert_list(filters, names = "unique")
    nodes <- availability__index_nodes(index_nodes)
    method_query <- !is.null(transform)
    if (method_query) {
        if (!is.null(variables)) {
            cli::cli_abort(
                "Supply either `variables` or `transform`, not both."
            )
        }
        if (
            frequency_supplied ||
                table_supplied ||
                include_historical_supplied
        ) {
            cli::cli_abort(paste(
                "Method queries derive `frequency`, `table`, and required history",
                "from the transform. Leave these arguments unspecified; use",
                "`include_optional_historical` to include optional history."
            ))
        }
        if (any(!nzchar(scenarios)) || "historical" %in% scenarios) {
            cli::cli_abort("Scenarios must be non-empty future experiment IDs.")
        }
        checkmate::assert_flag(common)
        checkmate::assert_flag(include_optional_historical)
        transforms <- shift_batch__transforms(transform = transform)
        historical <- vapply(
            transforms,
            function(value) {
                "model_historical" %in%
                    names(value@required_inputs) ||
                    (include_optional_historical &&
                        "model_historical" %in% names(value@optional_inputs))
            },
            logical(1L)
        )
        requirements <- eligibility__requirements(
            transforms,
            scenarios,
            historical
        )
        # Canonical union order shares cache keys even when methods are reordered.
        query_variables <- sort(unique(requirements$pairs$variable_id))
        query_frequencies <- sort(unique(unlist(
            requirements$pairs$allowed,
            use.names = FALSE
        )))
        experiments <- sort(unique(requirements$pairs$experiment_id))
        tables <- NULL
        model <- sort(model)
        member <- sort(member)
    } else {
        if (common_supplied || include_optional_historical_supplied) {
            cli::cli_abort(
                "`common` and `include_optional_historical` require `transform`."
            )
        }
        checkmate::assert_character(
            variables,
            any.missing = FALSE,
            min.len = 1L,
            unique = TRUE
        )
        checkmate::assert_flag(include_historical)
        frequencies <- shift_spec__cmip6_variable_frequencies(
            variables,
            frequency
        )
        table <- shift_spec__cmip6_table_spec(table)
        tables <- if (is.null(table)) {
            NULL
        } else {
            shift_spec__cmip6_variable_tables(variables, frequency, table)
        }
        query_variables <- variables
        query_frequencies <- unique(unname(frequencies))
        experiments <- unique(c(
            scenarios,
            if (include_historical) "historical"
        ))
    }
    query_filters <- availability__filters(
        filters,
        list(
            activity_id = unique(c(
                activity,
                if ("historical" %in% experiments) historical_activity
            )),
            table_id = if (is.null(tables)) NULL else unique(unname(tables)),
            grid_label = grid,
            data_node = data_node
        )
    )
    datasets <- NULL
    selected_node <- nodes[[1L]]
    if (length(nodes) == 1L) {
        request <- shift_request(
            provider = "esgf",
            project = "CMIP6",
            model = model,
            scenarios = experiments,
            member = member,
            variables = query_variables,
            frequency = query_frequencies,
            filters = query_filters,
            options = list(index_node = selected_node)
        )
        datasets <- eligibility__read_datasets(
            request,
            store = store,
            ui = ui,
            catalog_reader = catalog_reader
        )
    } else {
        node_errors <- character(length(nodes))
        n_errors <- 0L
        for (i in seq_along(nodes)) {
            node <- nodes[[i]]
            request <- shift_request(
                provider = "esgf",
                project = "CMIP6",
                model = model,
                scenarios = experiments,
                member = member,
                variables = query_variables,
                frequency = query_frequencies,
                filters = query_filters,
                options = list(index_node = node)
            )
            attempt <- tryCatch(
                eligibility__read_datasets(
                    request,
                    store = store,
                    ui = ui,
                    catalog_reader = catalog_reader
                ),
                error = identity
            )
            if (!inherits(attempt, "error")) {
                datasets <- attempt
                selected_node <- node
                break
            }
            n_errors <- n_errors + 1L
            node_errors[[n_errors]] <- sprintf(
                "%s: %s",
                node,
                conditionMessage(attempt)
            )
        }
        if (is.null(datasets)) {
            node_errors <- node_errors[seq_len(n_errors)]
            cli::cli_abort(c(
                "All ESGF index nodes failed while checking CMIP6 availability.",
                stats::setNames(node_errors, rep("x", length(node_errors)))
            ))
        }
    }
    if (method_query) {
        catalog <- eligibility__catalog(datasets)
        if (!is.null(model)) {
            catalog <- catalog[source_id %in% model]
        }
        if (!is.null(member)) {
            catalog <- catalog[variant_label %in% member]
        }
        if (!is.null(grid)) {
            catalog <- catalog[grid_label == grid]
        }
        evaluated <- eligibility__summarize(
            eligibility__match(catalog, requirements),
            scenarios,
            common
        )
        return(availability__method_summary(evaluated, selected_node))
    }
    availability__summarize(
        datasets,
        experiments = experiments,
        variables = variables,
        frequency = frequencies,
        table = table,
        index_node = selected_node
    )
}
# }}}

# Keep typed data.table schemas even when discovery returns no identities.
# eligibility__empty {{{
eligibility__empty <- function() {
    list(
        matrix = data.table::data.table(
            source_id = character(),
            variant_label = character(),
            grid_label = character(),
            transform_key = character(),
            method = character(),
            scenario = character(),
            path_id = integer(),
            catalog_eligible = logical(),
            method_eligible = logical(),
            common_eligible = logical(),
            selected = logical(),
            common = logical(),
            missing = character(),
            period_coverage = character(),
            readability = character(),
            quality = character()
        ),
        requirements = data.table::data.table(
            source_id = character(),
            variant_label = character(),
            grid_label = character(),
            transform_key = character(),
            method = character(),
            path_id = integer(),
            role = character(),
            alternative = integer(),
            experiment_id = character(),
            variables = vector("list", 0L),
            allowed_frequencies = vector("list", 0L),
            frequency_spec = vector("list", 0L),
            table = vector("list", 0L),
            calendars = vector("list", 0L),
            complete = logical(),
            missing = character()
        )
    )
}
# }}}

# Normalize one provider catalog without copying unrelated Dataset columns.
# Keep incomplete partitions as rejections, but discard unusable identities.
# eligibility__catalog {{{
eligibility__catalog <- function(datasets) {
    checkmate::assert_data_frame(datasets)
    fields <- c(
        "source_id",
        "experiment_id",
        "grid_label",
        "variable_id",
        "frequency",
        "table_id",
        "variant_label",
        "member_id"
    )
    # Build only these eight columns, with consistent types, then discard the
    # member alias. The input and its unrelated metadata remain untouched.
    catalog <- data.table::as.data.table(stats::setNames(
        lapply(fields, function(field) {
            value <- datasets[[field]]
            if (is.null(value)) {
                rep(NA_character_, nrow(datasets))
            } else {
                as.character(value)
            }
        }),
        fields
    ))
    fallback <- which(
        (is.na(catalog$variant_label) | !nzchar(catalog$variant_label)) &
            !is.na(catalog$member_id) &
            nzchar(catalog$member_id)
    )
    data.table::set(
        catalog,
        i = fallback,
        j = "variant_label",
        value = catalog$member_id[fallback]
    )
    data.table::set(catalog, j = "member_id", value = NULL)
    unique(catalog[
        !is.na(source_id) &
            nzchar(source_id) &
            !is.na(variant_label) &
            nzchar(variant_label) &
            !is.na(grid_label) &
            nzchar(grid_label)
    ])
}
# }}}

# Stage 2: flatten method contracts once, then expand alternatives and scenarios
# with table joins. Only the small method and role lists need explicit loops.
# eligibility__requirements {{{
eligibility__requirements <- function(
    transforms,
    scenarios,
    historical
) {
    checkmate::assert_character(
        scenarios,
        any.missing = FALSE,
        min.len = 1L,
        unique = TRUE
    )
    if (any(!nzchar(scenarios)) || "historical" %in% scenarios) {
        cli::cli_abort("Scenarios must be non-empty future experiment IDs.")
    }
    checkmate::assert_logical(
        historical,
        any.missing = FALSE,
        len = length(transforms)
    )
    checkmate::assert_names(names(historical), identical.to = names(transforms))
    compiled <- vector("list", length(transforms))
    for (key in names(transforms)) {
        transform <- transforms[[key]]
        # Select actual catalog roles before intersecting variable alternatives
        # and frequencies; unused local/optional history must not constrain them.
        roles <- if (historical[[key]]) {
            c("model_future", "model_historical")
        } else {
            "model_future"
        }
        requirements <- transform@required_inputs[
            intersect(roles, names(transform@required_inputs))
        ]
        if (
            historical[[key]] &&
                "model_historical" %in% names(transform@optional_inputs)
        ) {
            requirements$model_historical <- transform@optional_inputs$model_historical
        }
        if (!"model_future" %in% names(requirements)) {
            cli::cli_abort(
                "The transform must declare a required model_future input."
            )
        }
        role_rows <- list()
        # The execution resolver pins one variable combination across model
        # periods. Match alternatives by variables, not their declaration order.
        alternatives <- lapply(requirements, function(requirement) {
            vapply(
                requirement@variable_sets,
                function(variables) {
                    paste(sort(as.character(variables)), collapse = "\r")
                },
                character(1L)
            )
        })
        for (role in names(requirements)) {
            requirement <- requirements[[role]]
            if (!length(requirement@variable_sets)) {
                cli::cli_abort(
                    "Input role {.val {role}} has no variable alternatives."
                )
            }
            variables <- unlist(requirement@variable_sets, use.names = FALSE)
            unique_variables <- unique(variables)
            frequencies <- stats::setNames(
                lapply(unique_variables, function(variable) {
                    allowed <- requirement@variable_frequencies[[variable]]
                    if (is.null(allowed)) {
                        allowed <- requirement@frequencies
                    }
                    if (!length(allowed)) {
                        cli::cli_abort(
                            "No source frequency is declared for {.val {variable}}."
                        )
                    }
                    as.character(allowed)
                }),
                unique_variables
            )
            counts <- lengths(requirement@variable_sets)
            role_rows[[role]] <- data.table::data.table(
                role = role,
                role_order = match(role, names(requirements)),
                alternative = rep(seq_along(counts), counts),
                variable_order = sequence(counts),
                variable_id = variables,
                allowed = unname(frequencies[variables]),
                calendars = rep(list(requirement@calendars), length(variables))
            )
        }
        paths <- data.table::data.table(
            model_future = seq_along(alternatives$model_future)
        )
        for (role in setdiff(names(alternatives), "model_future")) {
            data.table::set(
                paths,
                j = role,
                value = match(
                    alternatives$model_future,
                    alternatives[[role]]
                )
            )
        }
        paths <- paths[stats::complete.cases(paths)]
        if (!nrow(paths)) {
            cli::cli_abort(paste(
                "Future and historical inputs must share",
                "a variable combination supported by the execution resolver."
            ))
        }
        data.table::set(paths, j = "path_id", value = seq_len(nrow(paths)))
        path_roles <- data.table::as.data.table(collapse::pivot(
            paths,
            ids = "path_id",
            values = names(requirements),
            names = list(variable = "role", value = "alternative"),
            how = "longer",
            factor = FALSE
        ))
        rows <- data.table::rbindlist(role_rows)[
            path_roles,
            on = c("role", "alternative"),
            allow.cartesian = TRUE
        ]
        data.table::setorderv(
            rows,
            c("path_id", "role_order", "variable_order")
        )

        # Repeat future rows for the requested scenarios in one indexed expansion.
        # Sorting restores role/scenario/variable priority without per-scenario tables.
        future <- rows$role == "model_future"
        counts <- data.table::fifelse(future, length(scenarios), 1L)
        pairs <- rows[rep(seq_len(nrow(rows)), counts)]
        experiment_order <- sequence(counts)
        data.table::set(pairs, j = "experiment_order", value = experiment_order)
        data.table::set(
            pairs,
            j = "experiment_id",
            value = data.table::fifelse(
                pairs$role == "model_future",
                scenarios[experiment_order],
                "historical"
            )
        )
        data.table::setorderv(
            pairs,
            c("path_id", "role_order", "experiment_order", "variable_order")
        )

        # Intersect shared-role frequencies once per path/variable, attach them
        # to the requested experiments, then unnest the frequency lists once.
        allowed <- NULL
        shared <- rows[,
            list(allowed = list(Reduce(intersect, allowed))),
            by = c("path_id", "variable_id")
        ]
        lookup <- shared[
            unique(pairs[,
                c("path_id", "variable_id", "experiment_id"),
                with = FALSE
            ]),
            on = c("path_id", "variable_id"),
            allow.cartesian = TRUE
        ]
        counts <- lengths(lookup$allowed)
        choices <- lookup$allowed
        lookup <- lookup[
            rep(seq_len(nrow(lookup)), counts),
            c("path_id", "variable_id", "experiment_id"),
            with = FALSE
        ]
        data.table::set(
            lookup,
            j = "frequency",
            value = as.character(unlist(choices, use.names = FALSE))
        )
        data.table::set(lookup, j = "frequency_rank", value = sequence(counts))
        data.table::set(pairs, j = "transform_key", value = key)
        data.table::set(pairs, j = "method", value = transform@method)
        data.table::set(lookup, j = "transform_key", value = key)
        compiled[[match(key, names(transforms))]] <- list(
            pairs = pairs[,
                c(
                    "transform_key",
                    "method",
                    "path_id",
                    "role",
                    "alternative",
                    "experiment_id",
                    "variable_id",
                    "allowed",
                    "calendars"
                ),
                with = FALSE
            ],
            lookup = lookup[,
                c(
                    "transform_key",
                    "path_id",
                    "variable_id",
                    "experiment_id",
                    "frequency",
                    "frequency_rank"
                ),
                with = FALSE
            ]
        )
    }
    list(
        pairs = data.table::rbindlist(lapply(compiled, `[[`, "pairs")),
        lookup = data.table::rbindlist(lapply(compiled, `[[`, "lookup"))
    )
}
# }}}

# Stage 3: match all candidates in bulk, choosing one frequency/table per
# variable across experiments, then record completeness and missing pairs.
# eligibility__match {{{
eligibility__match <- function(catalog, requirements) {
    pairs <- requirements$pairs
    keep_idx <- intersect(
        catalog[["experiment_id"]] %iin% pairs[["experiment_id"]],
        catalog[["variable_id"]] %iin% pairs[["variable_id"]]
    )
    catalog <- data.table::as.data.table(collapse::ss(
        catalog,
        keep_idx,
        check = FALSE
    ))
    fields <- c("source_id", "variant_label", "grid_label")
    candidates <- data.table::as.data.table(data.table::copy(collapse::funique(
        collapse::ss(catalog, j = fields, check = FALSE)
    )))
    if (!nrow(candidates)) {
        return(eligibility__empty()$requirements)
    }
    data.table::setorderv(candidates, fields)
    data.table::set(
        candidates,
        j = "identity_id",
        value = seq_len(nrow(candidates))
    )
    data.table::set(
        catalog,
        j = "identity_id",
        value = collapse::fmatch(
            unname(as.list(collapse::ss(catalog, j = fields, check = FALSE))),
            unname(as.list(collapse::ss(
                candidates,
                j = fields,
                check = FALSE
            ))),
            nomatch = NA_integer_,
            overid = 2L
        )
    )

    lookup <- requirements$lookup
    matches <- collapse::join(
        lookup,
        catalog,
        on = c("variable_id", "experiment_id", "frequency"),
        how = "inner",
        multiple = TRUE,
        sort = FALSE,
        verbose = 0L,
        overid = 2L
    )
    tbl_m <- matches[["table_id"]]
    matches <- collapse::ss(
        matches,
        which(!is.na(tbl_m) & nzchar(tbl_m)),
        check = FALSE
    )
    group <- c("identity_id", "transform_key", "path_id", "variable_id")
    # Catalog rows are unique by identity/variable/experiment/partition, and
    # compiled lookups are unique by path/variable/experiment/frequency. Their
    # join therefore has exactly one row per experiment in each score group.
    scores <- data.table::as.data.table(collapse::fcountv(
        collapse::ss(
            matches,
            j = c(group, "frequency", "frequency_rank", "table_id"),
            check = FALSE
        ),
        name = "coverage",
        sort = FALSE
    ))
    conventional <- eligibility__conventional_tables(scores[["frequency"]])
    data.table::set(
        scores,
        j = "preferred",
        value = as.integer(
            is.na(conventional) | scores[["table_id"]] != conventional
        )
    )
    partitions <- eligibility__select_top_partition(
        scores,
        group_cols = group,
        order_cols = c(
            group,
            "coverage",
            "preferred",
            "frequency_rank",
            "table_id"
        ),
        order_dirs = c(rep(1L, length(group)), -1L, 1L, 1L, 1L),
        keep_cols = c(group, "frequency", "table_id")
    )

    # Expand only the small requirements table, never the full provider catalog.
    identity_id <- variable_id <- allowed <- calendars <- frequency <-
        table_id <- present <- NULL
    axes <- data.table::CJ(
        identity_id = candidates$identity_id,
        pair_id = seq_len(nrow(pairs)),
        sorted = FALSE
    )
    expected <- cbind(
        collapse::ss(axes, j = "identity_id", check = FALSE),
        collapse::ss(pairs, axes$pair_id, check = FALSE)
    )
    p_pos <- collapse::fmatch(
        unname(as.list(collapse::ss(expected, j = group, check = FALSE))),
        unname(as.list(collapse::ss(partitions, j = group, check = FALSE))),
        nomatch = NA_integer_,
        overid = 2L
    )
    data.table::set(
        expected,
        j = "frequency",
        value = partitions[["frequency"]][p_pos]
    )
    data.table::set(
        expected,
        j = "table_id",
        value = partitions[["table_id"]][p_pos]
    )
    # NA partitions always remain missing, even when a provider has NA fields.
    avail_idx <- which(
        !is.na(catalog[["frequency"]]) & !is.na(catalog[["table_id"]])
    )
    avail_cols <- c(
        "identity_id",
        "variable_id",
        "experiment_id",
        "frequency",
        "table_id"
    )
    exp_present <- logical(nrow(expected))
    if (length(avail_idx)) {
        non_na_exp <- which(
            !is.na(expected[["frequency"]]) & !is.na(expected[["table_id"]])
        )
        if (length(non_na_exp)) {
            hit <- collapse::fmatch(
                unname(as.list(collapse::ss(
                    expected,
                    non_na_exp,
                    avail_cols,
                    check = FALSE
                ))),
                unname(as.list(collapse::ss(
                    catalog,
                    avail_idx,
                    avail_cols,
                    check = FALSE
                ))),
                nomatch = 0L,
                overid = 2L
            )
            exp_present[non_na_exp] <- hit > 0L
        }
    }
    data.table::set(expected, j = "present", value = exp_present)
    details <- expected[,
        list(
            variables = list(variable_id),
            allowed_frequencies = list(stats::setNames(allowed, variable_id)),
            frequency_spec = list(stats::setNames(frequency, variable_id)),
            table = list(stats::setNames(table_id, variable_id)),
            calendars = list(calendars[[1L]]),
            complete = all(present),
            missing = if (all(present)) {
                NA_character_
            } else {
                paste(
                    paste(.BY$experiment_id, variable_id[!present], sep = ":"),
                    collapse = "; "
                )
            }
        ),
        by = c(
            "identity_id",
            "transform_key",
            "method",
            "path_id",
            "role",
            "alternative",
            "experiment_id"
        )
    ]
    details <- collapse::join(
        details,
        candidates,
        on = "identity_id",
        how = "left",
        multiple = FALSE,
        sort = FALSE,
        verbose = 0L
    )
    data.table::set(details, j = "identity_id", value = NULL)
    data.table::setcolorder(details, names(eligibility__empty()$requirements))
    data.table::setorderv(
        details,
        c(fields, "transform_key", "path_id", "role", "experiment_id")
    )
    details
}
# }}}

# Stage 4: summarize future and historical evidence, apply selection policies,
# and return ordered eligibility and requirement data.tables with fixed schemas.
# eligibility__summarize {{{
eligibility__summarize <- function(details, scenarios, common) {
    checkmate::assert_flag(common)
    if (!nrow(details)) {
        return(eligibility__empty())
    }
    complete <- missing <- catalog_eligible <- historical_complete <-
        historical_missing <- NULL
    group <- c(
        "source_id",
        "variant_label",
        "grid_label",
        "transform_key",
        "method",
        "path_id"
    )
    # Explicit row positions avoid adding automatic indexes to caller-owned evidence.
    future <- data.table::as.data.table(collapse::ss(
        details,
        collapse::whichv(details[["role"]], "model_future"),
        c(group, "experiment_id", "complete", "missing"),
        check = FALSE
    ))
    data.table::setnames(
        future,
        c("experiment_id", "complete"),
        c("scenario", "catalog_eligible")
    )
    hist_rows <- collapse::ss(
        details,
        collapse::whichv(details[["role"]], "model_historical"),
        c(group, "complete", "missing"),
        check = FALSE
    )
    historical <- hist_rows[,
        list(
            historical_complete = all(complete),
            historical_missing = if (all(complete)) {
                NA_character_
            } else {
                paste(
                    collapse::na_rm(missing),
                    collapse = "; "
                )
            }
        ),
        by = group
    ]
    future <- collapse::join(
        future,
        historical,
        on = group,
        how = "left",
        multiple = FALSE,
        sort = FALSE,
        verbose = 0L,
        overid = 2L
    )
    future[,
        catalog_eligible := catalog_eligible &
            (is.na(historical_complete) | historical_complete)
    ]
    # Keep future and historical missing pairs in their original role order.
    future[,
        missing := data.table::fifelse(
            is.na(missing),
            historical_missing,
            data.table::fifelse(
                is.na(historical_missing),
                missing,
                paste(missing, historical_missing, sep = "; ")
            )
        )
    ]
    future[, c("historical_complete", "historical_missing") := NULL]
    matrix <- eligibility__select(future, scenarios, common)
    data.table::setcolorder(matrix, names(eligibility__empty()$matrix))
    data.table::setorderv(
        matrix,
        c(
            "source_id",
            "variant_label",
            "grid_label",
            "transform_key",
            "scenario"
        )
    )
    list(matrix = matrix, requirements = details)
}
# }}}

# Apply selection policies separately from metadata matching. Preserve one
# joint path across scenarios and optionally intersect the method-specific pools.
# eligibility__select {{{
eligibility__select <- function(future, scenarios, common) {
    catalog_eligible <- method_eligible <- common_eligible <- selected <- score <-
        path_id <- missing <- NULL
    group <- c(
        "source_id",
        "variant_label",
        "grid_label",
        "transform_key",
        "method",
        "path_id"
    )
    scores <- future[, list(score = sum(catalog_eligible)), by = group]
    data.table::setorderv(
        scores,
        c(
            "source_id",
            "variant_label",
            "grid_label",
            "transform_key",
            "score",
            "path_id"
        ),
        c(1L, 1L, 1L, 1L, -1L, 1L)
    )
    chosen <- unique(
        scores,
        by = c("source_id", "variant_label", "grid_label", "transform_key")
    )
    matrix <- future[chosen, on = group, nomatch = 0L]
    matrix[, method_eligible := score == length(scenarios)]
    matrix[
        is.na(missing) & !method_eligible,
        missing := "No single input path covers all requested scenarios."
    ]
    matrix[,
        common_eligible := all(method_eligible),
        by = c("source_id", "variant_label", "grid_label")
    ]
    matrix[,
        selected := if (common) common_eligible else method_eligible
    ]
    matrix[, `:=`(
        common = common,
        score = NULL,
        period_coverage = "not_checked",
        readability = "not_checked",
        quality = "not_checked"
    )]
    matrix
}
# }}}

# Shared CMIP6 partition-key, File-coverage, and paired-candidate matching {{{

# Match the same model, member, frequency, required partitions and variable
# route across future and historical roles. Display grid alone cannot identify
# mixed frequency/table partitions.
ELIGIBILITY_REQUIRED_PAIR_COLUMNS <- c(
    "source_id",
    "variant_label",
    "frequency",
    "required_partition_key",
    "requirement_key"
)

# Construct a neutral catalog-reader port carrying optional Dataset and File
# catalog adapter functions for dependency injection and testing.
# eligibility__catalog_reader {{{
eligibility__catalog_reader <- function(datasets = NULL, files = NULL) {
    checkmate::assert_function(datasets, null.ok = TRUE)
    checkmate::assert_function(files, null.ok = TRUE)
    list(datasets = datasets, files = files)
}
# }}}

# Read Dataset records through an injected catalog_reader port or the default
# store-backed ESGF collector.
# eligibility__read_datasets {{{
eligibility__read_datasets <- function(
    request,
    store,
    ui,
    catalog_reader = NULL
) {
    reader <- if (is.function(catalog_reader)) {
        catalog_reader
    } else if (
        is.list(catalog_reader) && is.function(catalog_reader$datasets)
    ) {
        catalog_reader$datasets
    } else {
        NULL
    }
    if (!is.null(reader)) {
        return(data.table::as.data.table(reader(
            request = request,
            store = store,
            ui = ui
        )))
    }
    availability__collect(request, store = store, ui = ui)
}
# }}}

# Read File catalog records through an injected catalog_reader port or the
# default coverage-catalog collector.
# eligibility__read_files {{{
eligibility__read_files <- function(
    request,
    store,
    ui,
    label,
    catalog_reader = NULL
) {
    reader <- if (is.function(catalog_reader)) {
        catalog_reader
    } else if (is.list(catalog_reader) && is.function(catalog_reader$files)) {
        catalog_reader$files
    } else {
        NULL
    }
    if (!is.null(reader)) {
        return(data.table::as.data.table(reader(
            request = request,
            store = store,
            ui = ui,
            label = label
        )))
    }
    shift_resolve__cmip6_coverage_catalog(request, store, ui, label)
}
# }}}

# Map a vector of CMIP6 frequencies to their conventional table IDs once per
# distinct frequency vocabulary element.
# eligibility__conventional_tables {{{
eligibility__conventional_tables <- function(frequencies) {
    if (!length(frequencies)) {
        return(character())
    }
    uniq_freq <- collapse::funique(as.character(frequencies))
    defaults <- vapply(
        uniq_freq,
        function(value) {
            table <- shift_spec__cmip6_table_id(value)
            if (is.null(table)) NA_character_ else table
        },
        character(1L)
    )
    defaults[collapse::fmatch(as.character(frequencies), uniq_freq)]
}
# }}}

# Rank scored partition rows and keep the top partition per group_cols using
# vectorized collapse deduplication.
# eligibility__select_top_partition {{{
eligibility__select_top_partition <- function(
    scores,
    group_cols,
    order_cols,
    order_dirs,
    keep_cols
) {
    ordered <- data.table::as.data.table(data.table::copy(scores))
    if (!nrow(ordered)) {
        return(collapse::ss(ordered, integer(), keep_cols, check = FALSE))
    }
    data.table::setorderv(ordered, order_cols, order_dirs)
    top_idx <- collapse::whichv(
        collapse::fduplicated(collapse::ss(
            ordered,
            j = group_cols,
            check = FALSE
        )),
        FALSE
    )
    collapse::ss(ordered, top_idx, keep_cols, check = FALSE)
}
# }}}

# Construct a stable key for one frequency/table partition. Frequency remains
# explicit because CMIP6 can store point states and interval means in one table.
# eligibility__partition_id {{{
eligibility__partition_id <- function(frequency, table) {
    paste(as.character(frequency), as.character(table), sep = "/")
}
# }}}

# Summarize unique sorted (frequency, table_id, grid_label) rows into a stable
# key and native-grid indicator shared across candidate creation and updates.
# eligibility__partition_key {{{
eligibility__partition_key <- function(partitions) {
    rows <- data.table::as.data.table(data.table::copy(collapse::funique(
        collapse::ss(
            partitions,
            j = c("frequency", "table_id", "grid_label"),
            check = FALSE
        )
    )))
    if (nrow(rows)) {
        data.table::setorderv(rows, c("frequency", "table_id", "grid_label"))
    }
    list(
        rows = rows,
        key = paste(
            paste(
                eligibility__partition_id(
                    rows[["frequency"]],
                    rows[["table_id"]]
                ),
                rows[["grid_label"]],
                sep = "="
            ),
            collapse = ";"
        ),
        native_grid = all(
            !is.na(rows[["grid_label"]]) & rows[["grid_label"]] == "gn"
        )
    )
}
# }}}

# Check whether every partition entry in a serialized partition key uses `gn`.
# eligibility__partition_key_is_native {{{
eligibility__partition_key_is_native <- function(value) {
    if (is.na(value) || !nzchar(value)) {
        return(FALSE)
    }
    all(grepl("=gn$", strsplit(value, ";", fixed = TRUE)[[1L]]))
}
# }}}

# Serialize selected table/grid/variable partitions as row-oriented JSON. The
# scalar representation is stable inside persisted run specs and avoids list
# columns whose one-row shape changes during jsonlite simplification.
# eligibility__partition_json {{{
eligibility__partition_json <- function(partitions) {
    partitions <- data.table::as.data.table(data.table::copy(partitions))
    columns <- c(
        "variable_id",
        "frequency",
        "table_id",
        "grid_label",
        "required"
    )
    for (name in setdiff(columns, names(partitions))) {
        data.table::set(
            partitions,
            j = name,
            value = if (identical(name, "required")) {
                logical(nrow(partitions))
            } else {
                character(nrow(partitions))
            }
        )
    }
    partitions <- data.table::as.data.table(data.table::copy(collapse::funique(
        collapse::ss(partitions, j = columns, check = FALSE)
    )))
    if (nrow(partitions)) {
        data.table::setorderv(
            partitions,
            c("frequency", "table_id", "grid_label", "variable_id")
        )
    }
    # jsonlite marks its scalar result with class `json`; stripping that class
    # keeps complete and empty candidate tables type-compatible in rbindlist().
    as.character(jsonlite::toJSON(
        as.data.frame(partitions),
        dataframe = "rows",
        auto_unbox = TRUE,
        null = "null",
        na = "null"
    ))
}
# }}}

# Restore a persisted partition map and normalize the zero/one-row cases to the
# same typed table used by fresh resolution.
# eligibility__partitions {{{
eligibility__partitions <- function(value) {
    value <- as.character(value)
    value <- value[!is.na(value) & nzchar(value)]
    if (!length(value)) {
        return(data.table::data.table(
            variable_id = character(),
            frequency = character(),
            table_id = character(),
            grid_label = character(),
            required = logical()
        ))
    }
    out <- data.table::as.data.table(jsonlite::fromJSON(
        value[[1L]],
        simplifyDataFrame = TRUE
    ))
    # Older persisted selections predate per-variable frequency partitions.
    # Their missing frequency is filled from the selection row at read time.
    if (!"frequency" %in% names(out)) {
        data.table::set(
            out,
            j = "frequency",
            value = rep(NA_character_, nrow(out))
        )
    }
    for (name in c("variable_id", "frequency", "table_id", "grid_label")) {
        data.table::set(out, j = name, value = as.character(out[[name]]))
    }
    data.table::set(out, j = "required", value = as.logical(out[["required"]]))
    out[]
}
# }}}

# Parse UTC timestamps while preserving ISO-8601 time-of-day suffixes such as
# `T23:59:59Z`. Bare `as.POSIXct()` tries `%Y-%m-%d` and silently drops clock
# times on `T...Z` strings, truncating Dec 31 daily endpoints to 00:00:00 UTC.
# eligibility__parse_utc {{{
eligibility__parse_utc <- function(x) {
    if (inherits(x, "POSIXt")) {
        return(as.POSIXct(x, tz = "UTC"))
    }
    x_chr <- as.character(x)
    out <- as.POSIXct(
        rep(NA_real_, length(x_chr)),
        origin = "1970-01-01",
        tz = "UTC"
    )
    ok <- !is.na(x_chr) & nzchar(trimws(x_chr))
    if (!any(ok)) {
        return(out)
    }
    vals <- trimws(x_chr[ok])
    parsed <- as.POSIXct(
        rep(NA_real_, length(vals)),
        origin = "1970-01-01",
        tz = "UTC"
    )
    has_offset <- grepl("[+-][0-9]{2}:?[0-9]{2}$", vals)
    if (any(has_offset)) {
        parsed[has_offset] <- suppressWarnings(
            solrdate__parse(vals[has_offset], tz = "UTC")
        )
    }
    formats <- c(
        "%Y-%m-%dT%H:%M:%OSZ",
        "%Y-%m-%d %H:%M:%OS",
        "%Y-%m-%dT%H:%M:%OS",
        "%Y-%m-%d"
    )
    for (fmt in formats) {
        missing <- is.na(parsed) & !has_offset
        if (!any(missing)) {
            break
        }
        parsed[missing] <- suppressWarnings(
            as.POSIXct(vals[missing], format = fmt, tz = "UTC")
        )
    }
    still_missing <- is.na(parsed)
    if (any(still_missing)) {
        parsed[still_missing] <- suppressWarnings(
            solrdate__parse(vals[still_missing], tz = "UTC")
        )
    }
    out[ok] <- parsed
    out
}
# }}}

# Fill absent ESGF File time fields from the CMIP/DRS filename carried in the
# catalog. This defensive layer also repairs cached records created before
# File-level time enrichment was applied during collection.
# eligibility__fill_time_ranges {{{
eligibility__fill_time_ranges <- function(catalog) {
    catalog <- data.table::as.data.table(data.table::copy(catalog))
    if (!nrow(catalog)) {
        return(catalog)
    }
    n <- nrow(catalog)
    ranges <- query_result__fill_time_ranges(catalog, function() {
        labels <- query_result__character_column(catalog, "title", n)
        fallback <- query_result__character_column(catalog, "filename", n)
        missing <- is.na(labels) | !nzchar(labels)
        labels[missing] <- fallback[missing]
        fallback <- query_result__character_column(catalog, "esgf_id", n)
        missing <- is.na(labels) | !nzchar(labels)
        labels[missing] <- fallback[missing]
        labels
    })
    data.table::set(
        catalog,
        j = "datetime_start",
        value = query_result__time_iso(ranges$datetime_start)
    )
    data.table::set(
        catalog,
        j = "datetime_end",
        value = query_result__time_iso(ranges$datetime_end)
    )
    catalog[]
}
# }}}

# Normalize File catalog identity and status fields before coverage matching.
# Superseded, retracted, and deprecated records never satisfy a workflow case.
# eligibility__file_catalog {{{
eligibility__file_catalog <- function(catalog) {
    catalog <- eligibility__fill_time_ranges(catalog)
    identity <- c(
        "source_id",
        "experiment_id",
        "variant_label",
        "grid_label",
        "frequency",
        "table_id",
        "variable_id",
        "datetime_start",
        "datetime_end"
    )
    for (name in setdiff(identity, names(catalog))) {
        data.table::set(
            catalog,
            j = name,
            value = rep(NA_character_, nrow(catalog))
        )
    }
    if ("member_id" %in% names(catalog) && nrow(catalog)) {
        vl <- as.character(catalog[["variant_label"]])
        mid <- as.character(catalog[["member_id"]])
        fallback <- which((is.na(vl) | !nzchar(vl)) & !is.na(mid) & nzchar(mid))
        if (length(fallback)) {
            vl[fallback] <- mid[fallback]
            data.table::set(catalog, j = "variant_label", value = vl)
        }
    }
    keep <- rep(TRUE, nrow(catalog))
    if ("latest" %in% names(catalog)) {
        val <- catalog[["latest"]]
        keep <- keep & (is.na(val) | as.logical(val))
    }
    if ("retracted" %in% names(catalog)) {
        val <- catalog[["retracted"]]
        keep <- keep & (is.na(val) | !as.logical(val))
    }
    if ("deprecated" %in% names(catalog)) {
        val <- catalog[["deprecated"]]
        keep <- keep & (is.na(val) | !as.logical(val))
    }
    if (!all(keep)) {
        catalog <- data.table::as.data.table(data.table::copy(collapse::ss(
            catalog,
            collapse::whichv(keep, TRUE),
            check = FALSE
        )))
    }
    catalog[]
}
# }}}

# Build a typed empty File-candidate table matching the resolver contract.
# eligibility__file_candidates_empty {{{
eligibility__file_candidates_empty <- function() {
    data.table::data.table(
        source_id = character(),
        variant_label = character(),
        grid_label = character(),
        frequency = character(),
        table_id = character(),
        required_partition_key = character(),
        requirement_key = character(),
        partition_key = character(),
        partitions_json = character(),
        required_native_grid = logical(),
        all_native_grid = logical(),
        complete = logical(),
        missing = character()
    )
}
# }}}

# Normalize a requirement mapping into canonical -> list(char_vec, ...) form.
# eligibility__normalize_requirements {{{
eligibility__normalize_requirements <- function(requirements, variables) {
    if (is.null(requirements)) {
        return(stats::setNames(
            lapply(variables, function(variable) list(variable)),
            variables
        ))
    }
    stats::setNames(
        lapply(requirements, function(alternatives) {
            if (is.list(alternatives)) {
                lapply(alternatives, as.character)
            } else {
                as.list(as.character(alternatives))
            }
        }),
        names(requirements)
    )
}
# }}}

# Index calendar-year coverage once per unique File partition using vectorized
# interval projection and collapse grouping, avoiding repeated catalog scans.
# eligibility__file_year_index {{{
eligibility__file_year_index <- function(catalog, years) {
    years <- sort(unique(as.integer(years)))
    key_cols <- c(
        "source_id",
        "variant_label",
        "experiment_id",
        "variable_id",
        "frequency",
        "table_id",
        "grid_label"
    )
    if (!nrow(catalog)) {
        return(data.table::data.table(
            source_id = character(),
            variant_label = character(),
            experiment_id = character(),
            variable_id = character(),
            frequency = character(),
            table_id = character(),
            grid_label = character(),
            complete = logical(),
            missing_years = vector("list", 0L)
        ))
    }
    keys_dt <- data.table::as.data.table(stats::setNames(
        lapply(key_cols, function(col) as.character(catalog[[col]])),
        key_cols
    ))
    grp <- collapse::GRP(keys_dt, key_cols, sort = FALSE)
    n_groups <- grp[["N.groups"]]
    n_years <- length(years)

    if (!n_years) {
        out <- data.table::as.data.table(data.table::copy(grp[["groups"]]))
        data.table::set(out, j = "complete", value = rep.int(TRUE, n_groups))
        data.table::set(
            out,
            j = "missing_years",
            value = list(rep(list(integer()), n_groups))
        )
        return(out)
    }

    n_rows <- nrow(catalog)
    starts <- eligibility__parse_utc(catalog[["datetime_start"]])
    stops <- eligibility__parse_utc(catalog[["datetime_end"]])
    valid_idx <- collapse::whichv(!is.na(starts) & !is.na(stops), TRUE)
    row_lo <- rep.int(NA_integer_, n_rows)
    row_hi <- rep.int(NA_integer_, n_rows)
    if (length(valid_idx)) {
        from <- as.integer(format(starts[valid_idx], "%Y", tz = "UTC"))
        to <- as.integer(format(stops[valid_idx], "%Y", tz = "UTC"))
        lo <- pmin(from, to)
        hi <- pmax(from, to)
        # Project each [lo, hi] file interval directly onto indices of sorted years.
        row_lo[valid_idx] <- findInterval(lo - 1L, years) + 1L
        row_hi[valid_idx] <- findInterval(hi, years)
    }

    # Fast path: single file covering the entire requested year vector.
    full_row <- as.integer(
        !is.na(row_lo) & row_lo == 1L & row_hi == n_years
    )
    complete <- collapse::fmax(full_row, g = grp, use.g.names = FALSE) == 1L
    missing_years <- vector("list", n_groups)
    done_idx <- collapse::whichv(complete, TRUE)
    if (length(done_idx)) {
        missing_years[done_idx] <- list(integer())
    }
    partial_idx <- collapse::whichv(complete, FALSE)
    if (length(partial_idx)) {
        grp_rows <- collapse::gsplit(seq_len(n_rows), grp)
        for (g_i in partial_idx) {
            r_idx <- grp_rows[[g_i]]
            lo_g <- row_lo[r_idx]
            hi_g <- row_hi[r_idx]
            ok <- which(!is.na(lo_g) & lo_g <= hi_g)
            if (!length(ok)) {
                missing_years[[g_i]] <- years
                next
            }
            covered <- logical(n_years)
            for (k in ok) {
                covered[lo_g[[k]]:hi_g[[k]]] <- TRUE
            }
            miss <- years[!covered]
            if (!length(miss)) {
                complete[[g_i]] <- TRUE
                missing_years[[g_i]] <- integer()
            } else {
                missing_years[[g_i]] <- miss
            }
        }
    }

    out <- data.table::as.data.table(data.table::copy(grp[["groups"]]))
    data.table::set(out, j = "complete", value = complete)
    data.table::set(out, j = "missing_years", value = list(missing_years))
    out
}
# }}}

# Expand per-identity grid combinations across required frequency/table
# partitions without rescanning raw catalog rows.
# eligibility__expand_grid_combinations {{{
eligibility__expand_grid_combinations <- function(
    coverage_index,
    identities,
    req_part_ids,
    grid = NULL
) {
    n_ids <- nrow(identities)
    n_parts <- length(req_part_ids)
    id_cols <- c("source_id", "variant_label")
    cov_id <- collapse::fmatch(
        unname(as.list(collapse::ss(
            coverage_index,
            j = id_cols,
            check = FALSE
        ))),
        unname(as.list(collapse::ss(identities, j = id_cols, check = FALSE))),
        nomatch = NA_integer_,
        overid = 2L
    )
    cov_part <- collapse::fmatch(
        coverage_index[["partition_id"]],
        req_part_ids,
        nomatch = NA_integer_
    )
    cov_grid <- coverage_index[["grid_label"]]
    valid_grid <- !is.na(cov_id) &
        !is.na(cov_part) &
        !is.na(cov_grid) &
        nzchar(cov_grid)
    if (!is.null(grid)) {
        valid_grid <- valid_grid & (cov_grid %in% as.character(grid))
    }
    valid_idx <- collapse::whichv(valid_grid, TRUE)
    # Map (identity_id, part_idx) -> sorted unique grids once.
    slot_grids <- vector("list", n_ids * n_parts)
    if (length(valid_idx)) {
        slot_id <- (cov_id[valid_idx] - 1L) * n_parts + cov_part[valid_idx]
        slot_grp <- collapse::GRP(slot_id, sort = FALSE)
        split_grids <- collapse::gsplit(cov_grid[valid_idx], slot_grp)
        slot_keys <- slot_grp[["groups"]][[1L]]
        for (k in seq_along(slot_keys)) {
            slot_grids[[slot_keys[[k]]]] <- sort(collapse::funique(
                split_grids[[k]]
            ))
        }
    }
    fallback <- if (!is.null(grid)) as.character(grid) else NA_character_

    # Fast path for single-partition requests (common monthly/daily methods).
    if (n_parts == 1L) {
        choices <- lapply(seq_len(n_ids), function(i) {
            vals <- slot_grids[[i]]
            if (length(vals)) vals else fallback
        })
        counts <- lengths(choices)
        rep_id <- rep.int(seq_len(n_ids), counts)
        out <- data.table::data.table(
            cand_id = seq_len(length(rep_id)),
            source_id = identities[["source_id"]][rep_id],
            variant_label = identities[["variant_label"]][rep_id]
        )
        data.table::set(
            out,
            j = req_part_ids[[1L]],
            value = unlist(choices, use.names = FALSE)
        )
        return(out)
    }

    blocks <- vector("list", n_ids)
    for (id_i in seq_len(n_ids)) {
        base_slot <- (id_i - 1L) * n_parts
        choices <- stats::setNames(vector("list", n_parts), req_part_ids)
        for (p_i in seq_len(n_parts)) {
            vals <- slot_grids[[base_slot + p_i]]
            choices[[p_i]] <- if (length(vals)) vals else fallback
        }
        grid_df <- do.call(
            expand.grid,
            c(
                choices,
                list(KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
            )
        )
        n_b <- nrow(grid_df)
        dt <- data.table::as.data.table(grid_df)
        data.table::set(
            dt,
            j = "source_id",
            value = rep.int(identities[["source_id"]][[id_i]], n_b)
        )
        data.table::set(
            dt,
            j = "variant_label",
            value = rep.int(identities[["variant_label"]][[id_i]], n_b)
        )
        blocks[[id_i]] <- dt
    }
    out <- data.table::rbindlist(blocks, use.names = TRUE)
    data.table::set(out, j = "cand_id", value = seq_len(nrow(out)))
    data.table::setcolorder(
        out,
        c("cand_id", "source_id", "variant_label", req_part_ids)
    )
    out
}
# }}}

# Format exact missing-year diagnostics only for incomplete candidate/canonical
# pairs while preserving the established scenario/variable/year message format.
# eligibility__format_file_missing {{{
eligibility__format_file_missing <- function(
    eval_dt,
    coverage_index,
    requirements,
    experiments,
    years,
    failed_cc,
    n_cands
) {
    out <- rep.int(NA_character_, n_cands)
    if (!length(failed_cc)) {
        return(out)
    }
    canonicals <- names(requirements)
    n_canon <- length(canonicals)
    req_labels <- vapply(
        requirements,
        function(alternatives) {
            paste(
                vapply(alternatives, paste, character(1L), collapse = "+"),
                collapse = " or "
            )
        },
        character(1L)
    )
    all_years_label <- if (length(years)) {
        shift_print__format_years(years)
    } else {
        NULL
    }
    fail_rows <- eval_dt[["cc_id"]] %iin% failed_cc
    sub <- collapse::ss(eval_dt, fail_rows, check = FALSE)
    not_ok <- collapse::whichv(sub[["atom_ok"]], FALSE)
    sub_bad <- collapse::ss(sub, not_ok, check = FALSE)

    # Precompute individual variable gap messages only for failing atoms.
    n_bad <- nrow(sub_bad)
    atom_msg <- character(n_bad)
    if (n_bad) {
        c_pos <- sub_bad[["cov_pos"]]
        v_id <- sub_bad[["variable_id"]]
        miss_list <- coverage_index[["missing_years"]]
        for (k in seq_len(n_bad)) {
            pos <- c_pos[[k]]
            if (is.na(pos)) {
                atom_msg[[k]] <- if (length(years)) {
                    paste(v_id[[k]], "missing years", all_years_label)
                } else {
                    paste(v_id[[k]], "has no files")
                }
            } else {
                miss <- miss_list[[pos]]
                atom_msg[[k]] <- if (length(miss)) {
                    paste(
                        v_id[[k]],
                        "missing years",
                        shift_print__format_years(miss)
                    )
                } else {
                    paste(v_id[[k]], "has no files")
                }
            }
        }
    }

    # Group failing atom messages by (cc_id, exp_idx) for O(1) lookup.
    n_exp <- length(experiments)
    bad_map <- list()
    if (n_bad) {
        cce_key <- (sub_bad[["cc_id"]] - 1L) * n_exp + sub_bad[["exp_idx"]]
        cce_grp <- collapse::GRP(cce_key, sort = FALSE)
        split_msgs <- collapse::gsplit(atom_msg, cce_grp)
        bad_keys <- as.character(cce_grp[["groups"]][[1L]])
        bad_map <- stats::setNames(
            lapply(split_msgs, collapse::funique),
            bad_keys
        )
    }

    # Assemble per-candidate messages in canonical -> experiment order.
    failed_sorted <- sort(failed_cc)
    cand_of_cc <- ((failed_sorted - 1L) %/% n_canon) + 1L
    canon_of_cc <- ((failed_sorted - 1L) %% n_canon) + 1L
    cand_grp <- collapse::GRP(cand_of_cc, sort = FALSE)
    cc_by_cand <- collapse::gsplit(seq_along(failed_sorted), cand_grp)
    cand_ids <- cand_grp[["groups"]][[1L]]
    for (g_i in seq_along(cand_ids)) {
        idx_vec <- cc_by_cand[[g_i]]
        msgs <- character(length(idx_vec) * n_exp)
        pos <- 0L
        for (idx in idx_vec) {
            cc_val <- failed_sorted[[idx]]
            c_idx <- canon_of_cc[[idx]]
            canon_name <- canonicals[[c_idx]]
            req_lbl <- req_labels[[c_idx]]
            for (e_idx in seq_len(n_exp)) {
                pos <- pos + 1L
                key <- as.character((cc_val - 1L) * n_exp + e_idx)
                details <- bad_map[[key]]
                msgs[[pos]] <- sprintf(
                    "%s/%s: requires %s%s",
                    experiments[[e_idx]],
                    canon_name,
                    req_lbl,
                    if (length(details)) {
                        paste0(" (", paste(details, collapse = ", "), ")")
                    } else {
                        ""
                    }
                )
            }
        }
        out[[cand_ids[[g_i]]]] <- paste(
            collapse::funique(msgs),
            collapse = "; "
        )
    }
    out
}
# }}}

# Select optional-variable partitions per candidate using pre-indexed coverage
# without affecting required-partition eligibility.
# eligibility__optional_partitions {{{
eligibility__optional_partitions <- function(
    coverage_index,
    cand_grids,
    primary_grids,
    experiments,
    variable_specs,
    optional_variables,
    req_part_ids,
    grid = NULL
) {
    n_cands <- nrow(cand_grids)
    out <- vector("list", n_cands)
    if (!length(optional_variables) || !n_cands) {
        return(out)
    }
    opt_specs <- data.table::as.data.table(data.table::copy(collapse::funique(
        collapse::ss(
            variable_specs,
            variable_specs[["variable_id"]] %iin% optional_variables,
            c("frequency", "table_id"),
            check = FALSE
        )
    )))
    if (!nrow(opt_specs)) {
        return(out)
    }

    # Find optional (identity, frequency, table_id, grid_label, variable_id)
    # tuples that are complete across every requested experiment.
    cov_opt_idx <- which(
        coverage_index[["complete"]] &
            (coverage_index[["variable_id"]] %in% optional_variables) &
            !is.na(coverage_index[["grid_label"]]) &
            nzchar(coverage_index[["grid_label"]])
    )
    if (!is.null(grid) && length(cov_opt_idx)) {
        cov_opt_idx <- cov_opt_idx[
            coverage_index[["grid_label"]][cov_opt_idx] %in% as.character(grid)
        ]
    }
    if (!length(cov_opt_idx)) {
        return(out)
    }
    opt_cov <- collapse::ss(
        coverage_index,
        cov_opt_idx,
        c(
            "source_id",
            "variant_label",
            "frequency",
            "table_id",
            "grid_label",
            "variable_id",
            "partition_id"
        ),
        check = FALSE
    )
    opt_counts <- data.table::as.data.table(collapse::fcountv(
        opt_cov,
        name = "n_exp",
        sort = FALSE
    ))
    full_opt <- collapse::ss(
        opt_counts,
        collapse::whichv(opt_counts[["n_exp"]], length(experiments)),
        c(
            "source_id",
            "variant_label",
            "frequency",
            "table_id",
            "grid_label",
            "variable_id",
            "partition_id"
        ),
        check = FALSE
    )
    if (!nrow(full_opt)) {
        return(out)
    }

    # Group complete optional variables by (source_id, variant_label, partition_id, grid_label).
    grid_grp <- collapse::GRP(
        full_opt,
        c("source_id", "variant_label", "partition_id", "grid_label"),
        sort = FALSE
    )
    grid_vars <- collapse::gsplit(full_opt[["variable_id"]], grid_grp)
    grid_summary <- data.table::as.data.table(data.table::copy(
        grid_grp[["groups"]]
    ))
    data.table::set(grid_summary, j = "score", value = lengths(grid_vars))
    data.table::set(grid_summary, j = "vars", value = list(grid_vars))

    opt_part_ids <- eligibility__partition_id(
        opt_specs[["frequency"]],
        opt_specs[["table_id"]]
    )
    n_opt_parts <- length(opt_part_ids)
    part_slots <- vector("list", n_opt_parts)
    for (p_i in seq_len(n_opt_parts)) {
        part_id <- opt_part_ids[[p_i]]
        wanted_freq <- opt_specs[["frequency"]][[p_i]]
        wanted_tbl <- opt_specs[["table_id"]][[p_i]]
        p_rows <- collapse::whichv(grid_summary[["partition_id"]], part_id)
        if (!length(p_rows)) {
            next
        }
        p_tbl <- collapse::ss(grid_summary, p_rows, check = FALSE)
        # Join candidates to available optional grids for this partition.
        cand_keys <- data.table::data.table(
            cand_id = cand_grids[["cand_id"]],
            source_id = cand_grids[["source_id"]],
            variant_label = cand_grids[["variant_label"]],
            primary_grid = primary_grids
        )
        if (part_id %in% req_part_ids) {
            data.table::set(
                cand_keys,
                j = "grid_label",
                value = cand_grids[[part_id]]
            )
            matched <- collapse::join(
                cand_keys,
                p_tbl,
                on = c("source_id", "variant_label", "grid_label"),
                how = "inner",
                multiple = FALSE,
                sort = FALSE,
                verbose = 0L,
                overid = 2L
            )
        } else {
            joined <- collapse::join(
                cand_keys,
                p_tbl,
                on = c("source_id", "variant_label"),
                how = "inner",
                multiple = TRUE,
                sort = FALSE,
                verbose = 0L,
                overid = 2L
            )
            if (!nrow(joined)) {
                next
            }
            pg <- joined[["primary_grid"]]
            gl <- joined[["grid_label"]]
            pref <- data.table::fcase(
                !is.na(pg) & gl == pg ,
                1L                    ,
                gl == "gn"            ,
                2L                    ,
                default = 3L
            )
            data.table::set(joined, j = "preferred", value = pref)
            matched <- eligibility__select_top_partition(
                joined,
                group_cols = "cand_id",
                order_cols = c("cand_id", "score", "preferred", "grid_label"),
                order_dirs = c(1L, -1L, 1L, 1L),
                keep_cols = c("cand_id", "grid_label", "vars")
            )
        }
        if (!nrow(matched)) {
            next
        }
        slot <- vector("list", n_cands)
        for (r_i in seq_len(nrow(matched))) {
            c_id <- matched[["cand_id"]][[r_i]]
            vars <- matched[["vars"]][[r_i]]
            slot[[c_id]] <- data.table::data.table(
                variable_id = vars,
                frequency = rep.int(wanted_freq, length(vars)),
                table_id = rep.int(wanted_tbl, length(vars)),
                grid_label = rep.int(
                    matched[["grid_label"]][[r_i]],
                    length(vars)
                ),
                required = rep.int(FALSE, length(vars))
            )
        }
        part_slots[[p_i]] <- slot
    }
    non_empty <- Filter(Negate(is.null), part_slots)
    if (length(non_empty)) {
        for (c_i in seq_len(n_cands)) {
            items <- Filter(Negate(is.null), lapply(non_empty, `[[`, c_i))
            if (length(items)) {
                out[[c_i]] <- items
            }
        }
    }
    out
}
# }}}

# Vectorized File-level CMIP6 candidate matcher built on collapse. Replaces the
# nested loop matcher while preserving exact period coverage, variable
# alternatives (e.g. hurs vs huss+tas+ps), partition keys, and diagnostics.
# eligibility__file_candidates {{{
eligibility__file_candidates <- function(
    catalog,
    models,
    experiments,
    variables,
    years,
    frequency,
    table = NULL,
    requirements = NULL,
    grid = NULL,
    coverage_index = NULL
) {
    models <- as.character(models)
    experiments <- as.character(experiments)
    variables <- unique(as.character(variables))
    years <- sort(unique(as.integer(years)))
    frequency_map <- shift_spec__cmip6_variable_frequencies(
        variables,
        frequency
    )
    requirements <- eligibility__normalize_requirements(requirements, variables)
    table_map <- shift_spec__cmip6_variable_tables(
        variables,
        frequency_map,
        table
    )
    required_inputs <- unique(unlist(
        requirements,
        recursive = TRUE,
        use.names = FALSE
    ))
    if (!all(required_inputs %in% names(table_map))) {
        cli::cli_abort(
            "CMIP6 table mapping is missing one or more required transform inputs."
        )
    }
    variable_specs <- data.table::data.table(
        variable_id = variables,
        frequency = unname(frequency_map[variables]),
        table_id = unname(table_map[variables])
    )
    required_specs <- data.table::as.data.table(data.table::copy(
        collapse::funique(collapse::ss(
            variable_specs,
            variable_specs[["variable_id"]] %iin% required_inputs,
            c("frequency", "table_id"),
            check = FALSE
        ))
    ))
    req_part_ids <- eligibility__partition_id(
        required_specs[["frequency"]],
        required_specs[["table_id"]]
    )

    if (is.null(coverage_index)) {
        catalog <- eligibility__file_catalog(catalog)
        keep_idx <- which(
            (as.character(catalog[["source_id"]]) %in% models) &
                (as.character(catalog[["experiment_id"]]) %in% experiments) &
                (as.character(catalog[["variable_id"]]) %in% variables)
        )
        catalog <- collapse::ss(catalog, keep_idx, check = FALSE)
        if (!nrow(catalog)) {
            return(eligibility__file_candidates_empty())
        }
        # Enforce the declared (variable_id, frequency, table_id) triple before
        # evaluating time coverage so broad queries cannot cross-match variables.
        for (col in c("variable_id", "frequency", "table_id")) {
            if (!is.character(catalog[[col]])) {
                catalog <- data.table::as.data.table(data.table::copy(catalog))
                data.table::set(
                    catalog,
                    j = col,
                    value = as.character(catalog[[col]])
                )
            }
        }
        catalog <- collapse::join(
            catalog,
            variable_specs,
            on = c("variable_id", "frequency", "table_id"),
            how = "semi",
            verbose = 0L,
            overid = 2L
        )
        if (!nrow(catalog)) {
            return(eligibility__file_candidates_empty())
        }
        coverage_index <- eligibility__file_year_index(catalog, years)
    } else {
        keep_idx <- which(
            (coverage_index[["source_id"]] %in% models) &
                (coverage_index[["experiment_id"]] %in% experiments) &
                (coverage_index[["variable_id"]] %in% variables)
        )
        coverage_index <- collapse::join(
            collapse::ss(coverage_index, keep_idx, check = FALSE),
            variable_specs,
            on = c("variable_id", "frequency", "table_id"),
            how = "semi",
            verbose = 0L,
            overid = 2L
        )
        coverage_index <- data.table::as.data.table(data.table::copy(
            coverage_index
        ))
    }

    if (!nrow(coverage_index)) {
        return(eligibility__file_candidates_empty())
    }
    data.table::set(
        coverage_index,
        j = "partition_id",
        value = eligibility__partition_id(
            coverage_index[["frequency"]],
            coverage_index[["table_id"]]
        )
    )
    identities <- data.table::as.data.table(data.table::copy(collapse::funique(
        collapse::ss(
            coverage_index,
            j = c("source_id", "variant_label"),
            check = FALSE
        )
    )))
    if (!nrow(identities)) {
        return(eligibility__file_candidates_empty())
    }

    cand_grids <- eligibility__expand_grid_combinations(
        coverage_index,
        identities,
        req_part_ids,
        grid = grid
    )
    n_cands <- nrow(cand_grids)
    if (!n_cands) {
        return(eligibility__file_candidates_empty())
    }

    # Flatten required canonicals and their ordered OR alternatives once.
    canonicals <- names(requirements)
    n_canon <- length(canonicals)
    atom_blocks <- vector("list", sum(lengths(requirements)))
    block_pos <- 0L
    for (c_idx in seq_len(n_canon)) {
        alts <- requirements[[c_idx]]
        for (a_idx in seq_along(alts)) {
            block_pos <- block_pos + 1L
            vars <- alts[[a_idx]]
            freqs <- unname(frequency_map[vars])
            tbls <- unname(table_map[vars])
            atom_blocks[[block_pos]] <- data.table::data.table(
                canonical_idx = rep.int(c_idx, length(vars)),
                alt_idx = rep.int(a_idx, length(vars)),
                variable_id = vars,
                frequency = freqs,
                table_id = tbls,
                partition_id = eligibility__partition_id(freqs, tbls)
            )
        }
    }
    req_atoms <- data.table::rbindlist(atom_blocks, use.names = TRUE)

    # Reshape candidate grid assignments to (cand_id, partition_id, grid_label)
    # and match every (candidate, canonical, alternative, experiment, variable)
    # atom against coverage_index in one vectorized collapse::fmatch call.
    n_parts <- length(req_part_ids)
    cand_grid_long <- data.table::data.table(
        cand_id = rep.int(cand_grids[["cand_id"]], n_parts),
        source_id = rep.int(cand_grids[["source_id"]], n_parts),
        variant_label = rep.int(cand_grids[["variant_label"]], n_parts),
        partition_id = rep(req_part_ids, each = n_cands),
        grid_label = unlist(
            lapply(req_part_ids, function(pid) cand_grids[[pid]]),
            use.names = FALSE
        )
    )
    eval_base <- collapse::join(
        cand_grid_long,
        req_atoms,
        on = "partition_id",
        how = "inner",
        multiple = TRUE,
        sort = FALSE,
        verbose = 0L,
        overid = 2L
    )
    n_exp <- length(experiments)
    n_base <- nrow(eval_base)
    eval_dt <- data.table::as.data.table(data.table::copy(collapse::ss(
        eval_base,
        rep(seq_len(n_base), each = n_exp),
        check = FALSE
    )))
    data.table::set(
        eval_dt,
        j = "exp_idx",
        value = rep.int(seq_len(n_exp), n_base)
    )
    data.table::set(
        eval_dt,
        j = "experiment_id",
        value = rep(experiments, times = n_base)
    )
    data.table::set(
        eval_dt,
        j = "cc_id",
        value = (eval_dt[["cand_id"]] - 1L) *
            n_canon +
            eval_dt[["canonical_idx"]]
    )

    match_cols <- c(
        "source_id",
        "variant_label",
        "experiment_id",
        "variable_id",
        "frequency",
        "table_id",
        "grid_label"
    )
    cov_pos <- collapse::fmatch(
        unname(as.list(collapse::ss(eval_dt, j = match_cols, check = FALSE))),
        unname(as.list(collapse::ss(
            coverage_index,
            j = match_cols,
            check = FALSE
        ))),
        nomatch = NA_integer_,
        overid = 2L
    )
    atom_ok <- !is.na(cov_pos) & coverage_index[["complete"]][cov_pos]
    data.table::set(eval_dt, j = "cov_pos", value = cov_pos)
    data.table::set(eval_dt, j = "atom_ok", value = atom_ok)

    alt_grp <- collapse::GRP(
        eval_dt,
        c("cc_id", "alt_idx"),
        sort = FALSE
    )
    alt_complete <- collapse::fmin(
        as.integer(atom_ok),
        g = alt_grp,
        use.g.names = FALSE
    ) ==
        1L
    alt_cc <- alt_grp[["groups"]][["cc_id"]]
    alt_num <- alt_grp[["groups"]][["alt_idx"]]

    n_cc <- n_cands * n_canon
    chosen_alt <- rep.int(1L, n_cc)
    cc_complete <- rep.int(FALSE, n_cc)
    ok_alt_rows <- collapse::whichv(alt_complete, TRUE)
    if (length(ok_alt_rows)) {
        ok_grp <- collapse::GRP(alt_cc[ok_alt_rows], sort = FALSE)
        first_alt <- collapse::fmin(
            alt_num[ok_alt_rows],
            g = ok_grp,
            use.g.names = FALSE
        )
        ok_cc <- ok_grp[["groups"]][[1L]]
        chosen_alt[ok_cc] <- first_alt
        cc_complete[ok_cc] <- TRUE
    }

    cand_complete <- collapse::fmin(
        as.integer(cc_complete),
        g = rep(seq_len(n_cands), each = n_canon),
        use.g.names = FALSE
    ) ==
        1L
    failed_cc <- collapse::whichv(cc_complete, FALSE)
    cand_missing <- eligibility__format_file_missing(
        eval_dt = eval_dt,
        coverage_index = coverage_index,
        requirements = requirements,
        experiments = experiments,
        years = years,
        failed_cc = failed_cc,
        n_cands = n_cands
    )

    # Compute primary grid per candidate from the first selected required input.
    primary_grids <- character(n_cands)
    selected_var_lists <- vector("list", n_cands)
    req_keys <- character(n_cands)
    for (c_i in seq_len(n_cands)) {
        offset <- (c_i - 1L) * n_canon
        parts_lbl <- character(n_canon)
        var_parts <- vector("list", n_canon)
        for (k in seq_len(n_canon)) {
            chosen_vars <- requirements[[k]][[chosen_alt[[offset + k]]]]
            parts_lbl[[k]] <- sprintf(
                "%s=%s",
                canonicals[[k]],
                paste(chosen_vars, collapse = "+")
            )
            var_parts[[k]] <- chosen_vars
        }
        req_vars <- collapse::funique(unlist(var_parts, use.names = FALSE))
        selected_var_lists[[c_i]] <- req_vars
        req_keys[[c_i]] <- paste(parts_lbl, collapse = ";")
        if (length(req_vars)) {
            first_var <- req_vars[[1L]]
            first_pid <- eligibility__partition_id(
                frequency_map[[first_var]],
                table_map[[first_var]]
            )
            primary_grids[[c_i]] <- cand_grids[[first_pid]][[c_i]]
        } else {
            primary_grids[[c_i]] <- NA_character_
        }
    }

    optional_variables <- setdiff(variables, required_inputs)
    opt_by_cand <- eligibility__optional_partitions(
        coverage_index = coverage_index,
        cand_grids = cand_grids,
        primary_grids = primary_grids,
        experiments = experiments,
        variable_specs = variable_specs,
        optional_variables = optional_variables,
        req_part_ids = req_part_ids,
        grid = grid
    )

    freq_label <- paste(unique(unname(frequency_map)), collapse = "+")
    out_table_id <- character(n_cands)
    out_req_pkey <- character(n_cands)
    out_pkey <- character(n_cands)
    out_pjson <- character(n_cands)
    out_req_native <- logical(n_cands)
    out_all_native <- logical(n_cands)

    for (c_i in seq_len(n_cands)) {
        req_vars <- selected_var_lists[[c_i]]
        req_freqs <- unname(frequency_map[req_vars])
        req_tbls <- unname(table_map[req_vars])
        req_pids <- eligibility__partition_id(req_freqs, req_tbls)
        req_grids <- vapply(
            req_pids,
            function(pid) cand_grids[[pid]][[c_i]],
            character(1L),
            USE.NAMES = FALSE
        )
        req_parts <- data.table::data.table(
            variable_id = req_vars,
            frequency = req_freqs,
            table_id = req_tbls,
            grid_label = req_grids,
            required = rep.int(TRUE, length(req_vars))
        )
        opt_parts <- opt_by_cand[[c_i]]
        if (length(opt_parts)) {
            parts <- data.table::rbindlist(
                c(list(req_parts), opt_parts),
                use.names = TRUE,
                fill = TRUE
            )
            parts <- collapse::ss(
                parts,
                collapse::whichv(
                    collapse::fduplicated(collapse::ss(
                        parts,
                        j = c(
                            "variable_id",
                            "frequency",
                            "table_id",
                            "grid_label"
                        ),
                        check = FALSE
                    )),
                    FALSE
                ),
                check = FALSE
            )
        } else {
            parts <- req_parts
        }
        req_info <- eligibility__partition_key(req_parts)
        all_info <- eligibility__partition_key(parts)
        out_table_id[[c_i]] <- paste(
            sort(collapse::funique(parts[["table_id"]])),
            collapse = "+"
        )
        out_req_pkey[[c_i]] <- req_info$key
        out_pkey[[c_i]] <- all_info$key
        out_pjson[[c_i]] <- eligibility__partition_json(parts)
        out_req_native[[c_i]] <- req_info$native_grid
        out_all_native[[c_i]] <- all_info$native_grid
    }

    data.table::data.table(
        source_id = cand_grids[["source_id"]],
        variant_label = cand_grids[["variant_label"]],
        grid_label = primary_grids,
        frequency = rep.int(freq_label, n_cands),
        table_id = out_table_id,
        required_partition_key = out_req_pkey,
        requirement_key = req_keys,
        partition_key = out_pkey,
        partitions_json = out_pjson,
        required_native_grid = out_req_native,
        all_native_grid = out_all_native,
        complete = cand_complete,
        missing = cand_missing
    )
}
# }}}

# Join complete future and historical File candidates on the shared required
# partition and variable-route contract.
# eligibility__complete_pairs {{{
eligibility__complete_pairs <- function(
    future,
    reference,
    reference_fields = character()
) {
    keys <- ELIGIBILITY_REQUIRED_PAIR_COLUMNS
    ref_idx <- collapse::whichv(reference[["complete"]], TRUE)
    historical <- data.table::as.data.table(data.table::copy(collapse::ss(
        reference,
        ref_idx,
        c(keys, unname(reference_fields)),
        check = FALSE
    )))
    if (length(reference_fields)) {
        data.table::setnames(
            historical,
            unname(reference_fields),
            names(reference_fields)
        )
    }
    fut_idx <- collapse::whichv(future[["complete"]], TRUE)
    collapse::join(
        collapse::ss(future, fut_idx, check = FALSE),
        historical,
        on = keys,
        how = "inner",
        multiple = TRUE,
        sort = FALSE,
        verbose = 0L,
        overid = 2L
    )
}
# }}}

# For partial-enabled runs, retain identities that cover at least one complete
# scenario and record how many requested scenarios each identity can fulfil.
# Reuses a pre-indexed File catalog when supplied.
# eligibility__partial_file_candidates {{{
eligibility__partial_file_candidates <- function(
    catalog,
    models,
    experiments,
    variables,
    years,
    frequency,
    table,
    requirements = NULL,
    grid = NULL,
    coverage_index = NULL
) {
    if (is.null(coverage_index)) {
        coverage_index <- eligibility__file_year_index(
            eligibility__file_catalog(catalog),
            years
        )
    }
    parts <- lapply(experiments, function(experiment) {
        rows <- eligibility__file_candidates(
            catalog = catalog,
            models = models,
            experiments = experiment,
            variables = variables,
            years = years,
            frequency = frequency,
            table = table,
            requirements = requirements,
            grid = grid,
            coverage_index = coverage_index
        )
        data.table::set(
            rows,
            j = "requested_experiment",
            value = rep(experiment, nrow(rows))
        )
        rows
    })
    rows <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
    if (!nrow(rows)) {
        if ("requested_experiment" %in% names(rows)) {
            data.table::set(rows, j = "requested_experiment", value = NULL)
        }
        if (!"case_count" %in% names(rows)) {
            data.table::set(rows, j = "case_count", value = integer())
        }
        return(rows)
    }
    rows[,
        .(
            complete = any(complete %in% TRUE),
            case_count = as.integer(sum(complete %in% TRUE)),
            missing = paste(stats::na.omit(missing), collapse = "; ")
        ),
        by = .(
            source_id,
            variant_label,
            grid_label,
            frequency,
            table_id,
            required_partition_key,
            requirement_key,
            partition_key,
            partitions_json,
            required_native_grid,
            all_native_grid
        )
    ]
}
# }}}

# Select one common, ordered source alternative for each complete native
# identity across future and historical roles, indexing each catalog once.
# eligibility__pair_candidates {{{
eligibility__pair_candidates <- function(
    future,
    reference,
    future_catalog,
    reference_catalog,
    models,
    scenarios,
    reference_experiment,
    future_years,
    reference_years,
    variables,
    frequency,
    table,
    requirements,
    grid,
    allow_partial = "case_count" %in% names(future)
) {
    original <- list(future = future, reference = reference)
    if (all(lengths(requirements) == 1L)) {
        return(original)
    }
    allow_partial <- isTRUE(allow_partial)

    # Enumerate AND-sets in the recipe's existing OR preference order. Each
    # forced set is applied to both roles, never stitched across identities.
    sets <- list(list())
    for (canonical in names(requirements)) {
        sets <- unlist(
            lapply(sets, function(current) {
                lapply(requirements[[canonical]], function(alternative) {
                    current[[canonical]] <- list(alternative)
                    current
                })
            }),
            recursive = FALSE
        )
    }

    # Index both File catalogs once across all ordered alternatives.
    future_index <- eligibility__file_year_index(
        eligibility__file_catalog(future_catalog),
        future_years
    )
    reference_index <- eligibility__file_year_index(
        eligibility__file_catalog(reference_catalog),
        reference_years
    )

    identity <- ELIGIBILITY_REQUIRED_PAIR_COLUMNS
    pairs <- vector("list", length(sets))
    candidates <- vector("list", length(sets))
    alternative_inputs <- unique(unlist(
        requirements,
        recursive = TRUE,
        use.names = FALSE
    ))
    for (i in seq_along(sets)) {
        selected_inputs <- unique(unlist(
            sets[[i]],
            recursive = TRUE,
            use.names = FALSE
        ))
        # Non-selected OR inputs are not optional weather fields. Keep the
        # original optional contract while forcing the same route in both roles.
        selected_variables <- setdiff(
            variables,
            setdiff(alternative_inputs, selected_inputs)
        )
        # Named table/frequency overrides belong to the selected raw variables;
        # an excluded OR input must not remain as an unknown request override.
        selected_frequency <- if (is.null(names(frequency))) {
            frequency
        } else {
            frequency[intersect(names(frequency), selected_variables)]
        }
        selected_table <- if (is.null(names(table))) {
            table
        } else {
            value <- table[intersect(names(table), selected_variables)]
            if (length(value)) value else NULL
        }
        selected_future <- if (allow_partial) {
            eligibility__partial_file_candidates(
                catalog = future_catalog,
                models = models,
                experiments = scenarios,
                variables = selected_variables,
                years = future_years,
                frequency = selected_frequency,
                table = selected_table,
                requirements = sets[[i]],
                grid = grid,
                coverage_index = future_index
            )
        } else {
            eligibility__file_candidates(
                catalog = future_catalog,
                models = models,
                experiments = scenarios,
                variables = selected_variables,
                years = future_years,
                frequency = selected_frequency,
                table = selected_table,
                requirements = sets[[i]],
                grid = grid,
                coverage_index = future_index
            )
        }
        selected_reference <- eligibility__file_candidates(
            catalog = reference_catalog,
            models = models,
            experiments = reference_experiment,
            variables = selected_variables,
            years = reference_years,
            frequency = selected_frequency,
            table = selected_table,
            requirements = sets[[i]],
            grid = grid,
            coverage_index = reference_index
        )
        pair_tbl <- eligibility__complete_pairs(
            selected_future,
            selected_reference
        )
        keep_cols <- if (allow_partial && "case_count" %in% names(pair_tbl)) {
            c(identity, "case_count")
        } else {
            identity
        }
        common <- data.table::as.data.table(data.table::copy(collapse::ss(
            pair_tbl,
            j = keep_cols,
            check = FALSE
        )))
        data.table::set(
            common,
            j = "alternative_rank",
            value = rep.int(i, nrow(common))
        )
        pairs[[i]] <- common
        candidates[[i]] <- list(
            future = selected_future,
            reference = selected_reference
        )
    }
    common <- data.table::rbindlist(pairs, use.names = TRUE, fill = TRUE)
    if (!nrow(common)) {
        # Keep the original failed candidates so diagnostics retain the actual
        # missing-role/variable evidence instead of turning failure into empty input.
        return(original)
    }
    if (allow_partial && "case_count" %in% names(common)) {
        data.table::setorderv(
            common,
            cols = c("case_count", "alternative_rank"),
            order = c(-1L, 1L),
            na.last = TRUE
        )
    } else {
        data.table::setorderv(common, "alternative_rank")
    }
    native_identity <- setdiff(identity, "requirement_key")
    common <- collapse::ss(
        common,
        collapse::whichv(
            collapse::fduplicated(collapse::ss(
                common,
                j = native_identity,
                check = FALSE
            )),
            FALSE
        ),
        check = FALSE
    )
    selected <- lapply(seq_along(sets), function(i) {
        key_idx <- collapse::whichv(common[["alternative_rank"]], i)
        if (!length(key_idx)) {
            return(NULL)
        }
        keys <- collapse::ss(common, key_idx, identity, check = FALSE)
        lapply(candidates[[i]], function(rows) {
            collapse::join(
                rows,
                keys,
                on = identity,
                how = "semi",
                verbose = 0L,
                overid = 2L
            )
        })
    })
    selected <- Filter(Negate(is.null), selected)
    paired_keys <- collapse::funique(collapse::ss(
        common,
        j = native_identity,
        check = FALSE
    ))
    result <- lapply(c("future", "reference"), function(role) {
        paired_rows <- data.table::rbindlist(
            lapply(selected, `[[`, role),
            use.names = TRUE,
            fill = TRUE
        )
        # Retain failed native identities in inspection records. Replace only
        # identities with a valid common alternative, not the diagnostic history.
        retained <- collapse::join(
            original[[role]],
            paired_keys,
            on = native_identity,
            how = "anti",
            verbose = 0L,
            overid = 2L
        )
        data.table::rbindlist(
            list(paired_rows, retained),
            use.names = TRUE,
            fill = TRUE
        )
    })
    names(result) <- c("future", "reference")
    result
}
# }}}

# }}}

# vim: fdm=marker :
