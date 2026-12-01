#' @include calendar.R method-temporal-interpolation.R method-solar-radiation-interpolation.R
NULL

# Model variables accepted by the composite hourly weather preprocessing
# component. Daily temperature extrema are consumed only as interpolation anchors.
HOURLY_WEATHER_TARGET_VARIABLES <- c(
    TEMPORAL_LINEAR_VARIABLES,
    SOLAR_RADIATION_VARIABLES,
    "rlds"
)

HOURLY_WEATHER_EXTREMA_VARIABLES <- c(
    "tasmin",
    "tasmax"
)

HOURLY_WEATHER_REFERENCES <- c(
    "https://doi.org/10.1038/s41467-023-41458-5"
)

# Copy a variable family into a new WeatherInput while retaining only metadata
# grouping fields that still exist in the materialized subset.
# weather_interp__subset_input {{{
weather_interp__subset_input <- function(input, role, variables) {
    source_df <- input@source
    # Match target variables before copying so unselected variable families are
    # never duplicated in memory.
    idx <- as.character(source_df[["variable_id"]]) %iin% variables
    if (!length(idx)) {
        return(NULL)
    }
    data <- data.table::as.data.table(collapse::ss(
        source_df,
        idx,
        check = FALSE
    ))
    metadata <- input@metadata
    if (!is.null(metadata$group_columns)) {
        metadata$group_columns <- intersect(
            metadata$group_columns,
            names(data)
        )
    }
    weather__new_input(
        role,
        as.data.frame(data, stringsAsFactors = FALSE),
        representation = "series",
        variables = collapse::funique(as.character(data[["variable_id"]])),
        frequencies = collapse::funique(as.character(data[["frequency"]])),
        calendars = collapse::funique(as.character(data[["cf_calendar"]])),
        provenance = input@provenance,
        metadata = metadata
    )
}
# }}}

# Validate one model role before its point-state, radiation, and daily-extrema
# rows are dispatched to algorithms with different temporal semantics.
# weather_interp__model_source {{{
weather_interp__model_source <- function(input, role) {
    if (
        !S7::S7_inherits(input, WeatherInput) ||
            !identical(input@representation, "series") ||
            !is.data.frame(input@source)
    ) {
        cli::cli_abort(
            "Role {.val {role}} must contain a materialized series WeatherInput."
        )
    }
    data <- data.table::as.data.table(data.table::copy(input@source))
    required <- c(BIAS_ADJUSTED_SERIES_COLUMNS, "time")
    missing <- setdiff(required, names(data))
    if (length(missing)) {
        cli::cli_abort(
            "Role {.val {role}} is missing hourly-weather column(s): {.val {missing}}."
        )
    }
    if (!nrow(data)) {
        cli::cli_abort("Role {.val {role}} must contain model samples.")
    }
    variables <- collapse::funique(as.character(data[["variable_id"]]))
    unsupported <- setdiff(
        variables,
        c(HOURLY_WEATHER_TARGET_VARIABLES, HOURLY_WEATHER_EXTREMA_VARIABLES)
    )
    if (length(unsupported)) {
        cli::cli_abort(
            "Role {.val {role}} contains unsupported hourly-weather variable(s): {.val {unsupported}}."
        )
    }
    targets <- intersect(variables, HOURLY_WEATHER_TARGET_VARIABLES)
    if (!length(targets)) {
        cli::cli_abort(
            "Role {.val {role}} must contain at least one supported hourly target variable."
        )
    }

    extrema <- intersect(variables, HOURLY_WEATHER_EXTREMA_VARIABLES)
    if (length(extrema) == 1L) {
        cli::cli_abort(
            "Role {.val {role}} must provide `tasmin` and `tasmax` together."
        )
    }
    if (length(extrema) && !"tas" %in% targets) {
        cli::cli_abort(
            "Role {.val {role}} cannot use daily extrema without three-hourly `tas`."
        )
    }

    var_grp <- collapse::GRP(
        as.character(data[["variable_id"]]),
        sort = FALSE
    )
    frequency_by_variable <- stats::setNames(
        lapply(
            collapse::gsplit(as.character(data[["frequency"]]), var_grp),
            collapse::funique
        ),
        var_grp[["groups"]][[1L]]
    )
    for (variable in intersect(targets, TEMPORAL_LINEAR_VARIABLES)) {
        allowed <- names(TEMPORAL_SOURCE_STEPS)
        if (!all(frequency_by_variable[[variable]] %in% allowed)) {
            cli::cli_abort(
                "Role {.val {role}} variable {.val {variable}} must use frequency {.val {allowed}}."
            )
        }
    }
    for (variable in intersect(targets, c(SOLAR_RADIATION_VARIABLES, "rlds"))) {
        allowed <- names(TEMPORAL_SOURCE_STEPS)
        if (!all(frequency_by_variable[[variable]] %in% allowed)) {
            cli::cli_abort(
                "Role {.val {role}} variable {.val {variable}} must use frequency {.val {allowed}}."
            )
        }
    }
    for (variable in extrema) {
        if (!identical(frequency_by_variable[[variable]], "day")) {
            cli::cli_abort(
                "Role {.val {role}} variable {.val {variable}} must use daily frequency."
            )
        }
    }
    if (
        length(extrema) &&
            !all(frequency_by_variable[["tas"]] %in% c("3hr", "3hrPt"))
    ) {
        cli::cli_abort(
            "Role {.val {role}} requires three-hourly `tas` when daily extrema anchors are supplied."
        )
    }

    data.table::set(
        data,
        j = ".weather_source_row",
        value = seq_len(nrow(data))
    )
    list(
        data = data,
        targets = sort(targets),
        has_extrema = length(extrema) == 2L
    )
}
# }}}

# Return the most frequent observed extreme hour with an earliest-hour tie
# break so the result is stable across platforms and input row order.
# weather_interp__mode_second {{{
weather_interp__mode_second <- function(seconds) {
    # fcountv(..., sort = TRUE) sorts unique hours ascending so which.max()
    # deterministically breaks frequency ties by earliest hour.
    counts <- collapse::fcountv(as.numeric(seconds), sort = TRUE)
    counts[["x"]][[which.max(counts[["N"]])]]
}
# }}}

# Learn site- and month-specific modal maximum/minimum hours from the hourly
# observed-reference temperature without pairing its dates to model calendars.
# weather_interp__observed_modes {{{
weather_interp__observed_modes <- function(input) {
    if (
        !S7::S7_inherits(input, WeatherInput) ||
            !identical(input@representation, "series") ||
            !is.data.frame(input@source)
    ) {
        cli::cli_abort(
            "Role `observed_reference` must contain a materialized hourly series WeatherInput."
        )
    }
    data <- data.table::as.data.table(data.table::copy(input@source))
    required <- BIAS_ADJUSTED_SERIES_COLUMNS
    missing <- setdiff(required, names(data))
    if (length(missing)) {
        cli::cli_abort(
            "Role `observed_reference` is missing hourly-weather column(s): {.val {missing}}."
        )
    }
    if (!collapse::allv(as.character(data[["frequency"]]), "hour")) {
        cli::cli_abort(
            "Role `observed_reference` must contain only hourly target variables."
        )
    }
    data.table::set(
        data,
        j = "cf_second_of_day",
        value = temporal__second_of_day(data, "observed_reference")
    )
    data.table::set(
        data,
        j = ".weather_site_id",
        value = if ("site_id" %in% names(data)) {
            as.character(data[["site_id"]])
        } else {
            rep.int("<implicit>", nrow(data))
        }
    )

    tas_idx <- collapse::whichv(data[["variable_id"]], "tas")
    if (!length(tas_idx)) {
        return(data.table::data.table(
            site_id = character(),
            cf_month = integer(),
            extreme = character(),
            cf_second_of_day = numeric()
        ))
    }
    tas <- collapse::ss(data, tas_idx, check = FALSE)
    sites <- split(tas, by = ".weather_site_id", keep.by = TRUE)
    daily <- lapply(sites, function(site) {
        canonical <- data.table::as.data.table(bias__subdaily_table(
            as.data.frame(site, stringsAsFactors = FALSE),
            frequency = "hour",
            time_step_seconds = 3600,
            name = "observed_reference tas"
        ))
        by <- c(
            ".weather_site_id",
            "cf_calendar",
            "cf_year",
            "cf_month",
            "cf_day"
        )
        maximum <- canonical[
            order(get("cf_second_of_day")),
            .SD[which.max(get("value"))],
            by = by
        ]
        minimum <- canonical[
            order(get("cf_second_of_day")),
            .SD[which.min(get("value"))],
            by = by
        ]
        data.table::set(
            maximum,
            j = "extreme",
            value = rep.int("tasmax", nrow(maximum))
        )
        data.table::set(
            minimum,
            j = "extreme",
            value = rep.int("tasmin", nrow(minimum))
        )
        data.table::rbindlist(list(maximum, minimum), use.names = TRUE)
    })
    daily <- data.table::rbindlist(daily, use.names = TRUE, fill = TRUE)
    modes <- daily[,
        .(
            cf_second_of_day = weather_interp__mode_second(
                get("cf_second_of_day")
            )
        ),
        by = c(".weather_site_id", "cf_month", "extreme")
    ]
    data.table::setnames(modes, ".weather_site_id", "site_id")
    modes[]
}
# }}}

# Match daily extrema to one independently interpolated model-temperature
# group without treating table or variable identifiers as shared identity.
# weather_interp__matching_extrema {{{
weather_interp__matching_extrema <- function(extrema, group, role) {
    identity_columns <- intersect(
        setdiff(
            TEMPORAL_ID_COLUMNS,
            c("variable_id", "units", "frequency", "table_id")
        ),
        intersect(names(extrema), names(group))
    )
    matched <- data.table::copy(extrema)
    for (column in identity_columns) {
        values <- unique(group[[column]])
        if (length(values) != 1L) {
            cli::cli_abort(
                "Temperature group in role {.val {role}} has non-scalar identity field {.field {column}}."
            )
        }
        if (is.na(values[[1L]])) {
            matched <- matched[is.na(get(column))]
        } else {
            matched <- matched[get(column) == values[[1L]]]
        }
    }
    if (!nrow(matched)) {
        cli::cli_abort(
            "Role {.val {role}} has no daily extrema matching one three-hourly `tas` group."
        )
    }
    data.table::as.data.table(bias__daily_table(
        as.data.frame(matched, stringsAsFactors = FALSE)
    ))
}
# }}}

# Build daily minimum and maximum support points for one regular three-hourly
# `tas` group, preserving the exact source row and selection policy.
# weather_interp__anchors {{{
weather_interp__anchors <- function(
    group,
    extrema,
    modes,
    role
) {
    source_frequency <- collapse::funique(as.character(group[["frequency"]]))
    if (
        length(source_frequency) != 1L ||
            !source_frequency %in% c("3hr", "3hrPt") ||
            !identical(
                collapse::funique(as.character(group[["variable_id"]])),
                "tas"
            )
    ) {
        return(NULL)
    }
    matched <- weather_interp__matching_extrema(extrema, group, role)
    units <- collapse::funique(c(
        as.character(group[["units"]]),
        as.character(matched[["units"]])
    ))
    if (length(units) != 1L) {
        cli::cli_abort(
            "Role {.val {role}} requires matching units for `tas`, `tasmin`, and `tasmax`."
        )
    }
    site_id <- if ("site_id" %in% names(group)) {
        as.character(group[["site_id"]][[1L]])
    } else {
        "<implicit>"
    }
    day_columns <- c(
        "cf_calendar",
        "cf_year",
        "cf_month",
        "cf_day"
    )
    # Partition three-hourly rows by native calendar day once and hash-match
    # daily extrema and observed modal hours in O(N) rather than scanning
    # `matched` and `modes` on every day.
    day_grp <- collapse::GRP(group, day_columns, sort = FALSE)
    day_indices <- collapse::gsplit(seq_len(nrow(group)), day_grp)
    # A single padding sample may bracket a requested period boundary but
    # cannot define a within-day extreme insertion interval.
    valid_days <- which(lengths(day_indices) >= 2L)
    if (!length(valid_days)) {
        return(NULL)
    }

    day_keys <- collapse::ss(day_grp[["groups"]], valid_days, check = FALSE)
    day_key_list <- unname(as.list(day_keys))
    matched_var <- as.character(matched[["variable_id"]])
    min_rows <- collapse::whichv(matched_var, "tasmin")
    max_rows <- collapse::whichv(matched_var, "tasmax")
    other_rows <- which(matched_var != "tasmin" & matched_var != "tasmax")

    matched_keys <- collapse::ss(matched, j = day_columns, check = FALSE)
    min_keys <- unname(as.list(collapse::ss(
        matched_keys,
        min_rows,
        check = FALSE
    )))
    max_keys <- unname(as.list(collapse::ss(
        matched_keys,
        max_rows,
        check = FALSE
    )))
    min_pos <- collapse::fmatch(
        day_key_list,
        min_keys,
        nomatch = NA_integer_,
        overid = 2L
    )
    max_pos <- collapse::fmatch(
        day_key_list,
        max_keys,
        nomatch = NA_integer_,
        overid = 2L
    )

    min_dup <- length(min_rows) > 0L && collapse::any_duplicated(min_keys)
    max_dup <- length(max_rows) > 0L && collapse::any_duplicated(max_keys)
    bad_extrema <- anyNA(min_pos) || anyNA(max_pos)
    if (!bad_extrema && min_dup) {
        dup_min_keys <- unname(as.list(collapse::ss(
            matched_keys,
            min_rows[collapse::fduplicated(min_keys)],
            check = FALSE
        )))
        bad_extrema <- any(
            !is.na(collapse::fmatch(
                day_key_list,
                dup_min_keys,
                nomatch = NA_integer_,
                overid = 2L
            ))
        )
    }
    if (!bad_extrema && max_dup) {
        dup_max_keys <- unname(as.list(collapse::ss(
            matched_keys,
            max_rows[collapse::fduplicated(max_keys)],
            check = FALSE
        )))
        bad_extrema <- any(
            !is.na(collapse::fmatch(
                day_key_list,
                dup_max_keys,
                nomatch = NA_integer_,
                overid = 2L
            ))
        )
    }
    if (!bad_extrema && length(other_rows)) {
        other_keys <- unname(as.list(collapse::ss(
            matched_keys,
            other_rows,
            check = FALSE
        )))
        bad_extrema <- any(
            !is.na(collapse::fmatch(
                day_key_list,
                other_keys,
                nomatch = NA_integer_,
                overid = 2L
            ))
        )
    }
    if (bad_extrema) {
        cli::cli_abort(
            "Role {.val {role}} requires one matching `tasmin` and `tasmax` value for every anchored `tas` day."
        )
    }

    matched_min_idx <- min_rows[min_pos]
    matched_max_idx <- max_rows[max_pos]
    matched_val <- as.numeric(matched[["value"]])
    matched_src_row <- as.integer(matched[[".weather_source_row"]])
    min_vals <- matched_val[matched_min_idx]
    max_vals <- matched_val[matched_max_idx]
    if (any(min_vals > max_vals)) {
        cli::cli_abort(
            "Role {.val {role}} contains daily `tasmin` above `tasmax`."
        )
    }

    # Pre-index observed monthly modal extreme hours for this site (months 1..12).
    mode_min_sec <- rep.int(NA_real_, 12L)
    mode_max_sec <- rep.int(NA_real_, 12L)
    if (nrow(modes)) {
        site_mode_idx <- collapse::whichv(
            as.character(modes[["site_id"]]),
            site_id
        )
        if (length(site_mode_idx)) {
            m_month <- as.integer(modes[["cf_month"]][site_mode_idx])
            m_ext <- as.character(modes[["extreme"]][site_mode_idx])
            m_sec <- as.numeric(modes[["cf_second_of_day"]][site_mode_idx])
            pos_min <- collapse::fmatch(
                list(seq_len(12L), rep.int("tasmin", 12L)),
                list(m_month, m_ext),
                nomatch = NA_integer_,
                overid = 2L
            )
            pos_max <- collapse::fmatch(
                list(seq_len(12L), rep.int("tasmax", 12L)),
                list(m_month, m_ext),
                nomatch = NA_integer_,
                overid = 2L
            )
            hit_min <- collapse::whichNA(pos_min, invert = TRUE)
            if (length(hit_min)) {
                mode_min_sec[hit_min] <- m_sec[pos_min[hit_min]]
            }
            hit_max <- collapse::whichNA(pos_max, invert = TRUE)
            if (length(hit_max)) {
                mode_max_sec[hit_max] <- m_sec[pos_max[hit_max]]
            }
        }
    }

    g_sec <- as.numeric(group[["cf_second_of_day"]])
    g_val <- as.numeric(group[["value"]])
    day_months <- as.integer(day_keys[["cf_month"]])

    n_days <- length(valid_days)
    n_out <- 2L * n_days
    out_matched_row <- integer(n_out)
    out_second <- numeric(n_out)
    out_value <- numeric(n_out)
    out_source_row <- integer(n_out)
    out_source_kind <- character(n_out)
    out_extreme <- character(n_out)
    out_hour_policy <- character(n_out)
    out_pair_policy <- character(n_out)

    for (d_i in seq_len(n_days)) {
        idx <- day_indices[[valid_days[[d_i]]]]
        secs <- g_sec[idx]
        vals <- g_val[idx]
        if (is.unsorted(secs)) {
            ord <- order(secs)
            secs <- secs[ord]
            vals <- vals[ord]
        }
        n_s <- length(vals)
        left <- seq_len(n_s - 1L)
        right <- left + 1L
        scores <- (vals[left] + vals[right]) / 2
        val_ord_asc <- order(vals, decreasing = FALSE)
        val_ord_desc <- order(vals, decreasing = TRUE)
        month_i <- day_months[[d_i]]

        day_secs <- numeric(2L)
        for (e_i in seq_len(2L)) {
            extreme <- HOURLY_WEATHER_EXTREMA_VARIABLES[[e_i]]
            is_max <- identical(extreme, "tasmax")
            selected_pair <- if (is_max) {
                which.max(scores)
            } else {
                which.min(scores)
            }
            l_idx <- left[[selected_pair]]
            r_idx <- right[[selected_pair]]
            v_ord <- if (is_max) val_ord_desc else val_ord_asc
            top2 <- v_ord[seq_len(2L)]
            published_pair <- (top2[[1L]] == l_idx && top2[[2L]] == r_idx) ||
                (top2[[1L]] == r_idx && top2[[2L]] == l_idx)

            m_row <- if (is_max) {
                matched_max_idx[[d_i]]
            } else {
                matched_min_idx[[d_i]]
            }
            anchor_value <- if (is_max) {
                max_vals[[d_i]]
            } else {
                min_vals[[d_i]]
            }
            v_l <- vals[[l_idx]]
            v_r <- vals[[r_idx]]
            consistent <- if (is_max) {
                anchor_value >= max(v_l, v_r)
            } else {
                anchor_value <= min(v_l, v_r)
            }
            if (!consistent) {
                cli::cli_abort(
                    "Role {.val {role}} daily {.val {extreme}} is inconsistent with its selected three-hourly `tas` bracket."
                )
            }

            candidates <- seq.int(
                secs[[l_idx]] + 3600,
                secs[[r_idx]] - 3600,
                by = 3600
            )
            obs_mode <- if (is_max) {
                mode_max_sec[[month_i]]
            } else {
                mode_min_sec[[month_i]]
            }
            if (!is.na(obs_mode)) {
                sel_sec <- candidates[[which.min(abs(candidates - obs_mode))]]
                h_policy <- "observed_monthly_mode"
            } else {
                sel_sec <- candidates[[1L]]
                h_policy <- "earliest_interior_hour"
            }
            day_secs[[e_i]] <- sel_sec

            out_i <- 2L * (d_i - 1L) + e_i
            out_matched_row[[out_i]] <- m_row
            out_second[[out_i]] <- sel_sec
            out_value[[out_i]] <- anchor_value
            out_source_row[[out_i]] <- matched_src_row[[m_row]]
            out_source_kind[[out_i]] <- paste0("model_daily_", extreme)
            out_extreme[[out_i]] <- extreme
            out_hour_policy[[out_i]] <- h_policy
            out_pair_policy[[out_i]] <- if (published_pair) {
                "two_extreme_samples"
            } else {
                "best_adjacent_pair"
            }
        }
        if (day_secs[[1L]] == day_secs[[2L]]) {
            cli::cli_abort(
                "Role {.val {role}} selected the same hourly position for daily minimum and maximum anchors."
            )
        }
    }

    coord_df <- as.data.frame(
        collapse::ss(matched, out_matched_row, check = FALSE),
        stringsAsFactors = FALSE
    )
    coord_df[["cf_second_of_day"]] <- out_second
    coord_cals <- as.character(coord_df[["cf_calendar"]])
    unique_cals <- collapse::funique(coord_cals)
    if (length(unique_cals) == 1L) {
        native_seconds <- temporal__native_seconds(coord_df, unique_cals[[1L]])
    } else {
        native_seconds <- numeric(n_out)
        for (cal in unique_cals) {
            cal_idx <- collapse::whichv(coord_cals, cal)
            native_seconds[cal_idx] <- temporal__native_seconds(
                collapse::ss(coord_df, cal_idx, check = FALSE),
                cal
            )
        }
    }
    source_time <- paste0(temporal__cf_time_label(coord_df), "/", out_extreme)

    data.table::data.table(
        native_second = native_seconds,
        value = out_value,
        source_time = source_time,
        source_row = out_source_row,
        source_kind = out_source_kind,
        extreme = out_extreme,
        hour_policy = out_hour_policy,
        pair_policy = out_pair_policy
    )
}
# }}}

# Interpolate one point-state family and optionally inject paired daily
# temperature extrema into each matching three-hourly `tas` group.
# weather_interp__state_role {{{
weather_interp__state_role <- function(
    input,
    source,
    role,
    context,
    modes
) {
    variables <- intersect(source$targets, TEMPORAL_LINEAR_VARIABLES)
    state_input <- weather_interp__subset_input(input, role, variables)
    if (is.null(state_input)) {
        return(NULL)
    }
    extrema <- if (source$has_extrema) {
        source$data[
            get("variable_id") %in% HOURLY_WEATHER_EXTREMA_VARIABLES
        ]
    } else {
        NULL
    }
    anchor_factory <- if (is.null(extrema)) {
        NULL
    } else {
        function(group, group_columns) {
            weather_interp__anchors(group, extrema, modes, role)
        }
    }
    temporal__linear_role(
        state_input,
        role,
        context,
        anchor_factory = anchor_factory
    )
}
# }}}

# Identify the complete native-calendar years shared by every reconstructed
# variable group, treating partial edge years only as interpolation support.
# weather_interp__complete_years {{{
weather_interp__complete_years <- function(data, group_columns, role) {
    # Group indices once via GRP() + gsplit() to avoid allocating full
    # data.table copies per variable group and scanning every year repeatedly.
    grp <- collapse::GRP(data, group_columns, sort = FALSE)
    group_indices <- collapse::gsplit(seq_len(nrow(data)), grp)
    cf_year_all <- as.integer(data[["cf_year"]])
    cf_year_days_all <- as.integer(data[["cf_year_days"]])
    cf_doy_all <- as.integer(data[["cf_day_of_year"]])
    cf_sec_all <- as.numeric(data[["cf_second_of_day"]])
    var_all <- as.character(data[["variable_id"]])
    cal_all <- as.character(data[["cf_calendar"]])

    diagnostics <- vector("list", length(group_indices))
    complete_sets <- vector("list", length(group_indices))
    for (g_i in seq_along(group_indices)) {
        idx <- group_indices[[g_i]]
        first_row <- idx[[1L]]
        label <- temporal__group_label(
            collapse::ss(data, first_row, group_columns, check = FALSE),
            group_columns
        )
        yr_grp <- collapse::GRP(cf_year_all[idx], sort = TRUE)
        years <- as.integer(yr_grp[["groups"]][[1L]])
        yr_indices <- collapse::gsplit(idx, yr_grp)
        complete <- logical(length(years))
        for (y_i in seq_along(years)) {
            r_idx <- yr_indices[[y_i]]
            yd <- cf_year_days_all[r_idx]
            if (collapse::fnunique(yd) != 1L) {
                next
            }
            year_days <- yd[[1L]]
            if (length(r_idx) != year_days * 24L) {
                next
            }
            doy <- cf_doy_all[r_idx]
            if (
                anyNA(doy) ||
                    min(doy) < 1L ||
                    max(doy) > year_days ||
                    !collapse::allv(tabulate(doy, nbins = year_days), 24L)
            ) {
                next
            }
            lattice <- temporal__daily_lattice(cf_sec_all[r_idx])
            complete[[y_i]] <- isTRUE(lattice$regular)
        }
        diagnostics[[g_i]] <- data.table::data.table(
            role = role,
            group = label,
            variable_id = var_all[[first_row]],
            cf_calendar = cal_all[[first_row]],
            cf_year = years,
            complete = complete
        )
        complete_sets[[g_i]] <- years[complete]
    }
    retained <- sort(Reduce(intersect, complete_sets))
    diagnostics <- data.table::rbindlist(
        diagnostics,
        use.names = TRUE,
        fill = TRUE
    )
    data.table::set(
        diagnostics,
        j = "retained",
        value = diagnostics[["complete"]] &
            diagnostics[["cf_year"]] %in% retained
    )
    list(
        data = if (length(retained)) {
            collapse::ss(
                data,
                cf_year_all %iin% retained,
                check = FALSE
            )
        } else {
            data
        },
        years = as.integer(retained),
        diagnostics = diagnostics
    )
}
# }}}

# Merge hourly variable families back into one role descriptor without
# discarding their family-specific row provenance or interval columns.
# weather_interp__combine_role {{{
weather_interp__combine_role <- function(input, role, pieces) {
    pieces <- pieces[lengths(pieces) > 0L]
    data <- data.table::rbindlist(
        lapply(pieces, function(piece) piece$input@source),
        use.names = TRUE,
        fill = TRUE
    )
    order_columns <- c(
        intersect(TEMPORAL_ID_COLUMNS, names(data)),
        "cf_calendar",
        "cf_year",
        "cf_day_of_year",
        "cf_second_of_day"
    )
    data.table::setorderv(data, unique(order_columns))
    group_columns <- lapply(pieces, function(piece) {
        piece$input@metadata$group_columns
    })
    group_columns <- group_columns[lengths(group_columns) > 0L]
    common_groups <- if (length(group_columns)) {
        Reduce(intersect, group_columns)
    } else {
        character()
    }
    completeness <- weather_interp__complete_years(
        data,
        unique(c(common_groups, "variable_id", "units", "cf_calendar")),
        role
    )
    data <- completeness$data
    weather__new_input(
        role,
        as.data.frame(data, stringsAsFactors = FALSE),
        representation = "series",
        variables = unique(as.character(data[["variable_id"]])),
        frequencies = "hour",
        calendars = unique(as.character(data[["cf_calendar"]])),
        provenance = utils::modifyList(
            input@provenance,
            list(
                hourly_weather_interpolation = lapply(
                    pieces,
                    function(piece) piece$provenance
                ),
                hourly_weather_years = list(
                    policy = "shared_complete_native_years",
                    retained = completeness$years
                )
            )
        ),
        metadata = utils::modifyList(
            input@metadata,
            list(
                group_columns = common_groups,
                time_step_seconds = 3600,
                variable_specific_temporal_semantics = TRUE,
                hourly_weather_years = completeness$diagnostics
            )
        )
    )
}
# }}}

# Validate every merged variable/model/site series against the same native-
# calendar hourly contract while retaining its point or interval sampling phase.
# weather_interp__hourly_coordinates {{{
weather_interp__hourly_coordinates <- function(input, role) {
    data <- data.table::as.data.table(data.table::copy(input@source))
    if (!collapse::allv(as.character(data[["frequency"]]), "hour")) {
        cli::cli_abort(
            "Merged role {.val {role}} must contain only hourly variables."
        )
    }
    data.table::set(
        data,
        j = "cf_second_of_day",
        value = temporal__second_of_day(data, role)
    )
    group_columns <- collapse::funique(c(
        intersect(TEMPORAL_ID_COLUMNS, names(data)),
        "variable_id",
        "units",
        "cf_calendar"
    ))
    grp <- collapse::GRP(data, group_columns, sort = FALSE)
    group_indices <- collapse::gsplit(seq_len(nrow(data)), grp)
    diagnostics <- lapply(group_indices, function(idx) {
        group <- collapse::ss(data, idx, check = FALSE)
        label <- temporal__group_label(group, group_columns)
        canonical <- bias__subdaily_table(
            as.data.frame(group, stringsAsFactors = FALSE),
            frequency = "hour",
            time_step_seconds = 3600,
            name = paste(role, label, sep = "/")
        )
        native_seconds <- temporal__native_seconds(
            canonical,
            canonical[["cf_calendar"]][[1L]]
        )
        native_seconds <- sort(native_seconds)
        if (
            length(native_seconds) > 1L &&
                any(abs(diff(native_seconds) - 3600) > 1e-6)
        ) {
            cli::cli_abort(
                "Merged hourly series {.val {paste(role, label, sep = '/')}} contains a native-calendar gap or overlap."
            )
        }
        phases <- collapse::funique(as.numeric(
            canonical[["cf_second_of_day"]] %% 3600
        ))
        if (length(phases) != 1L) {
            cli::cli_abort(
                "Merged hourly series {.val {paste(role, label, sep = '/')}} changes sampling phase within the series."
            )
        }
        data.table::data.table(
            role = role,
            group = label,
            variable_id = canonical[["variable_id"]][[1L]],
            units = canonical[["units"]][[1L]],
            cf_calendar = canonical[["cf_calendar"]][[1L]],
            hour_phase_seconds = phases[[1L]],
            samples = nrow(canonical),
            first_native_second = native_seconds[[1L]],
            last_native_second = native_seconds[[length(native_seconds)]]
        )
    })
    data.table::rbindlist(diagnostics, use.names = TRUE, fill = TRUE)
}
# }}}

# Apply the shared variable-specific interpolation and optionally transform
# reconstructed model roles before observed-variable compatibility is checked.
# weather_interp__apply_core {{{
weather_interp__apply_core <- function(
    inputs,
    context,
    options,
    model_transform = NULL,
    observed_transform = NULL,
    component_name = "hourly_weather_interpolation",
    method = "hourly_weather_interpolation",
    extra_provenance = list(),
    extra_metadata = list()
) {
    if (!S7::S7_inherits(inputs, WeatherInputs)) {
        cli::cli_abort("{.arg inputs} must be a WeatherInputs object.")
    }
    checkmate::assert_list(options, names = "unique")
    allowed <- "model_utc_offset_hours"
    if (length(setdiff(names(options), allowed))) {
        cli::cli_abort(
            "Component {.val {component_name}} does not accept component options."
        )
    }
    if (!is.null(options$model_utc_offset_hours)) {
        checkmate::assert_number(
            options$model_utc_offset_hours,
            lower = -12,
            upper = 14,
            finite = TRUE
        )
    }
    checkmate::assert_function(model_transform, null.ok = TRUE)
    checkmate::assert_function(observed_transform, null.ok = TRUE)
    checkmate::assert_string(component_name, min.chars = 1L)
    checkmate::assert_string(method, min.chars = 1L)
    checkmate::assert_list(extra_provenance, names = "unique")
    checkmate::assert_list(extra_metadata, names = "unique")
    observed <- weather__get_input(inputs, "observed_reference")
    transformations <- list()
    if (!is.null(observed_transform)) {
        transformed <- observed_transform(observed, "observed_reference")
        if (
            !is.list(transformed) ||
                !S7::S7_inherits(transformed$input, WeatherInput)
        ) {
            cli::cli_abort(
                "Observed transformation must return a WeatherInput in `input`."
            )
        }
        observed <- transformed$input
        transformations$observed_reference <- transformed
    }
    modes <- weather_interp__observed_modes(observed)
    roles <- c("model_historical", "model_future")
    sources <- lapply(roles, function(role) {
        weather_interp__model_source(
            weather__get_input(inputs, role),
            role
        )
    })
    names(sources) <- roles
    if (
        !identical(
            sources$model_historical$targets,
            sources$model_future$targets
        )
    ) {
        cli::cli_abort(
            "Historical and future model roles must contain identical hourly target variable sets."
        )
    }
    if (
        !identical(
            sources$model_historical$has_extrema,
            sources$model_future$has_extrema
        )
    ) {
        cli::cli_abort(
            "Historical and future model roles must provide daily extrema anchors consistently."
        )
    }
    results <- lapply(roles, function(role) {
        input <- weather__get_input(inputs, role)
        source <- sources[[role]]
        state <- weather_interp__state_role(
            input,
            source,
            role,
            context,
            modes
        )
        radiation_input <- weather_interp__subset_input(
            input,
            role,
            intersect(source$targets, SOLAR_RADIATION_VARIABLES)
        )
        radiation <- if (is.null(radiation_input)) {
            NULL
        } else {
            solar__role(radiation_input, role, context)
        }
        # Downwelling longwave is an interval mean without solar weighting.
        longwave_input <- weather_interp__subset_input(input, role, "rlds")
        longwave <- if (is.null(longwave_input)) {
            NULL
        } else {
            solar__role(longwave_input, role, context, longwave = TRUE)
        }
        pieces <- Filter(
            Negate(is.null),
            list(
                point_state = state,
                solar_radiation = radiation,
                longwave_radiation = longwave
            )
        )
        # Solar allocation is performed in UTC before moving the reconstructed
        # series to the EPW site's standard clock and trimming complete years.
        offset <- if (is.null(options$model_utc_offset_hours)) {
            0
        } else {
            options$model_utc_offset_hours
        }
        if (offset != 0) {
            pieces <- lapply(
                pieces,
                weather_interp__local_piece,
                offset = offset
            )
        }
        list(
            input = weather_interp__combine_role(input, role, pieces),
            pieces = pieces
        )
    })
    names(results) <- roles

    if (!is.null(model_transform)) {
        for (role in roles) {
            transformed <- model_transform(results[[role]]$input, role)
            if (
                !is.list(transformed) ||
                    !S7::S7_inherits(transformed$input, WeatherInput)
            ) {
                cli::cli_abort(
                    "Model transformation for role {.val {role}} must return a WeatherInput in `input`."
                )
            }
            results[[role]]$input <- transformed$input
            transformations[[role]] <- transformed
        }
    }
    target_sets <- lapply(results, function(result) {
        sort(unique(as.character(result$input@source[["variable_id"]])))
    })
    if (!identical(target_sets$model_historical, target_sets$model_future)) {
        cli::cli_abort(
            "Historical and future model transformations must produce identical hourly target variable sets."
        )
    }
    target_variables <- target_sets$model_future
    observed_variables <- unique(as.character(
        observed@source[["variable_id"]]
    ))
    missing_observed <- setdiff(target_variables, observed_variables)
    if (length(missing_observed)) {
        cli::cli_abort(
            "Role `observed_reference` is missing hourly target variable(s): {.val {missing_observed}}."
        )
    }
    observed_output <- weather_interp__subset_input(
        observed,
        "observed_reference",
        target_variables
    )

    diagnostics <- list()
    for (role in roles) {
        for (family in names(results[[role]]$pieces)) {
            table <- data.table::copy(
                results[[role]]$pieces[[family]]$diagnostics
            )
            data.table::set(table, j = "family", value = family)
            diagnostics[[length(diagnostics) + 1L]] <- table
        }
    }
    diagnostic_table <- data.table::rbindlist(
        diagnostics,
        use.names = TRUE,
        fill = TRUE
    )
    transformation_diagnostics <- lapply(
        transformations,
        function(result) result$diagnostics
    )
    transformation_diagnostics <- transformation_diagnostics[
        lengths(transformation_diagnostics) > 0L
    ]
    output <- weather__new_inputs(
        weather_template = weather__get_input(inputs, "weather_template"),
        observed_reference = observed_output,
        model_historical = results$model_historical$input,
        model_future = results$model_future$input
    )
    coordinate_diagnostics <- data.table::rbindlist(
        lapply(
            c("observed_reference", roles),
            function(role) {
                weather_interp__hourly_coordinates(
                    weather__get_input(output, role),
                    role
                )
            }
        ),
        use.names = TRUE,
        fill = TRUE
    )
    year_diagnostics <- data.table::rbindlist(
        lapply(roles, function(role) {
            weather__get_input(output, role)@metadata$hourly_weather_years
        }),
        use.names = TRUE,
        fill = TRUE
    )
    stage_diagnostics <- list(
        hourly_weather_interpolation = diagnostic_table,
        hourly_weather_coordinates = coordinate_diagnostics,
        hourly_weather_years = year_diagnostics
    )
    if (length(transformation_diagnostics)) {
        stage_diagnostics$model_transformation <- data.table::rbindlist(
            transformation_diagnostics,
            use.names = TRUE,
            fill = TRUE
        )
    }
    WeatherStageResult(
        stage = "preprocess",
        component = component_name,
        kind = "hourly_role_inputs",
        value = output,
        diagnostics = stage_diagnostics,
        provenance = c(
            list(
                method = method,
                references = HOURLY_WEATHER_REFERENCES,
                roles = roles,
                variables = target_variables,
                source_variables = sources$model_future$targets,
                point_state_method = "linear_temporal_interpolation",
                radiation_method = "solar_radiation_interpolation",
                daily_extrema_anchors = sources$model_future$has_extrema,
                observed_extreme_hour_policy = "site_month_mode",
                coordinate_policy = "regular_hourly_native_calendar_per_series",
                cross_variable_phase_policy = "retain_temporal_semantics",
                complete_year_policy = "shared_complete_native_years",
                target_frequency = "hour"
            ),
            extra_provenance
        ),
        metadata = c(
            list(
                variable_dispatch = TRUE,
                daily_extrema_are_auxiliary = TRUE
            ),
            extra_metadata
        )
    )
}
# }}}

# Apply the reusable interpolation component without a method-specific model
# transformation, preserving its established public component contract.
# weather_interp__apply {{{
weather_interp__apply <- function(inputs, context, options) {
    weather_interp__apply_core(inputs, context, options)
}
# }}}

# Describe the composite hourly-weather preprocessing boundary used when one
# climate source contains variables with point and interval-mean semantics.
# weather_interp__component {{{
weather_interp__component <- function() {
    target_sets <- lapply(HOURLY_WEATHER_TARGET_VARIABLES, identity)
    model_requirement <- function(role) {
        component__input_requirement(
            role,
            representations = "series",
            frequencies = c(names(TEMPORAL_SOURCE_STEPS), "day"),
            calendars = CF_TIME_CALENDARS,
            variable_sets = target_sets
        )
    }
    component__spec(
        name = "hourly_weather_interpolation",
        stage = "preprocess",
        label = "Hourly weather interpolation",
        required_inputs = list(
            observed_reference = component__input_requirement(
                "observed_reference",
                representations = "series",
                frequencies = "hour",
                calendars = CF_TIME_CALENDARS,
                variable_sets = target_sets
            ),
            model_historical = model_requirement("model_historical"),
            model_future = model_requirement("model_future")
        ),
        input_kinds = "role_inputs",
        output_kinds = "hourly_role_inputs",
        scopes = "multivariate",
        stochastic = FALSE,
        operations = list(apply = weather_interp__apply),
        metadata = list(
            algorithm = "variable_specific_hourly_interpolation",
            references = HOURLY_WEATHER_REFERENCES,
            target_frequency = "hour",
            supported_variables = HOURLY_WEATHER_TARGET_VARIABLES,
            auxiliary_variables = HOURLY_WEATHER_EXTREMA_VARIABLES,
            point_state_method = "piecewise_linear_interpolation",
            radiation_method = "solar_projection_interval_allocation",
            daily_extrema_policy = "hourly_anchor",
            observed_extreme_hour_policy = "site_month_mode",
            coordinate_policy = "regular_hourly_native_calendar_per_series",
            cross_variable_phase_policy = "retain_temporal_semantics",
            complete_year_policy = "shared_complete_native_years"
        )
    )
}
# }}}

# Register the composite preprocessing implementation once for complete
# recipes that require state, radiation, and optional extrema inputs together.
# weather_interp__register_component {{{
weather_interp__register_component <- function() {
    component__register_builtin(weather_interp__component())
    invisible(NULL)
}

# }}}

# Shift a reconstructed family and its bounds on the native CF calendar. Edge
# padding is retained until combine_role() selects complete local years.
# weather_interp__local_piece {{{
weather_interp__local_piece <- function(piece, offset) {
    data <- data.table::as.data.table(data.table::copy(piece$input@source))
    calendars <- as.character(data[["cf_calendar"]])
    for (calendar in collapse::funique(calendars)) {
        index <- collapse::whichv(calendars, calendar)
        native <- temporal__native_seconds(
            collapse::ss(data, index, check = FALSE),
            calendar
        ) +
            offset * 3600
        target <- temporal__target_coordinates(native, calendar)
        for (column in names(target$coordinates)) {
            data.table::set(
                data,
                i = index,
                j = column,
                value = target$coordinates[[column]]
            )
        }
        for (column in intersect(names(target$fields), names(data))) {
            data.table::set(
                data,
                i = index,
                j = column,
                value = target$fields[[column]]
            )
        }
    }
    for (column in intersect(
        c("time", "datetime", "time_bound_start", "time_bound_end"),
        names(data)
    )) {
        data.table::set(
            data,
            j = column,
            value = data[[column]] + offset * 3600
        )
    }
    data.table::set(data, j = "time_basis", value = "epw_local_standard")
    data.table::set(data, j = "utc_offset_hours", value = offset)
    piece$input@source <- as.data.frame(data)
    piece$provenance$model_utc_offset_hours <- offset
    piece
}
# }}}

# vim: fdm=marker :
