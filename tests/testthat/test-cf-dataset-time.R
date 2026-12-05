# Pure in-process unit tests for R/cf-dataset-time.R (zero NetCDF handles).

# Build an in-memory CF time reader backed by plain R lists and arrays,
# recording var_get calls so chunking and cache-bypass behavior are observable.
cf_time_test__make_reader <- function(
    dims = list(),
    vars = list(),
    atts = list(),
    att_errors = list(),
    max_values = DATASET_REQUEST_MAX_VALUES,
    var_dim_meta = NULL
) {
    calls <- new.env(parent = emptyenv())
    calls$var_get <- list()
    calls$var_inq <- character()

    dim_names <- names(dims)
    dim_inq <- function(dim) {
        if (is.numeric(dim)) {
            idx <- as.integer(dim) + 1L
            if (idx < 1L || idx > length(dims)) {
                stop(sprintf("Unknown dimension id %d.", dim), call. = FALSE)
            }
            return(list(
                id = as.integer(dim),
                name = dim_names[[idx]],
                length = as.integer(dims[[idx]])
            ))
        }
        if (!dim %in% dim_names) {
            stop(sprintf("Unknown dimension '%s'.", dim), call. = FALSE)
        }
        list(
            id = match(dim, dim_names) - 1L,
            name = dim,
            length = as.integer(dims[[dim]])
        )
    }

    var_inq <- function(variable) {
        calls$var_inq <- c(calls$var_inq, variable)
        if (!variable %in% names(vars)) {
            stop(sprintf("Variable '%s' not found.", variable), call. = FALSE)
        }
        spec <- vars[[variable]]
        dimids <- match(spec$dims, dim_names) - 1L
        var_atts <- atts[[variable]]
        list(
            name = variable,
            dimids = as.integer(dimids),
            natts = length(var_atts)
        )
    }

    att_names <- function(variable) {
        var_inq(variable)
        var_atts <- atts[[variable]]
        if (is.null(var_atts)) character() else names(var_atts)
    }

    att_get <- function(variable, attribute) {
        key <- paste0(variable, ":", attribute)
        if (key %in% names(att_errors)) {
            stop(att_errors[[key]], call. = FALSE)
        }
        var_atts <- atts[[variable]]
        if (is.null(var_atts) || !attribute %in% names(var_atts)) {
            stop(
                sprintf(
                    "NetCDF: Attribute not found (%s:%s)",
                    variable,
                    attribute
                ),
                call. = FALSE
            )
        }
        var_atts[[attribute]]
    }

    var_get <- function(
        variable,
        start = NULL,
        count = NULL,
        collapse = FALSE
    ) {
        calls$var_get[[length(calls$var_get) + 1L]] <- list(
            variable = variable,
            start = start,
            count = count,
            collapse = collapse
        )
        spec <- vars[[variable]]
        if (is.null(spec)) {
            stop(sprintf("Variable '%s' not found.", variable), call. = FALSE)
        }
        if (is.function(spec$data)) {
            return(spec$data(start = start, count = count, collapse = collapse))
        }
        arr <- spec$data
        if (is.null(start) && is.null(count)) {
            return(arr)
        }
        if (is.null(dim(arr))) {
            idx <- seq.int(start[[1L]], length.out = count[[1L]])
            return(arr[idx])
        }
        slices <- lapply(seq_along(start), function(i) {
            seq.int(start[[i]], length.out = count[[i]])
        })
        do.call(`[`, c(list(arr), slices, list(drop = isTRUE(collapse))))
    }

    reader <- cf_dataset_time__reader(
        att_get = att_get,
        att_names = att_names,
        var_inq = var_inq,
        dim_inq = dim_inq,
        var_get = var_get,
        var_dim_meta = var_dim_meta,
        max_values = max_values
    )
    list(reader = reader, calls = calls)
}

# cf_dataset_time__reader() and optional_attribute() {{{
test_that("cf_dataset_time__reader() derives var_dim_meta and validates callbacks", {
    fixture <- cf_time_test__make_reader(
        dims = list(time = 3L, bnds = 2L),
        vars = list(
            time_bnds = list(
                dims = c("bnds", "time"),
                data = matrix(1:6, nrow = 2L, ncol = 3L)
            )
        )
    )
    meta <- fixture$reader$var_dim_meta("time_bnds")
    expect_identical(meta$names, c("bnds", "time"))
    expect_identical(meta$lengths, c(2L, 3L))
    expect_identical(meta$ids, c(1L, 0L))

    expect_error(
        cf_dataset_time__reader(
            att_get = identity,
            att_names = identity,
            var_inq = identity,
            dim_inq = identity,
            var_get = identity,
            max_values = 1L
        )
    )
})

test_that("cf_dataset_time__optional_attribute() distinguishes absent from declared failures", {
    fixture <- cf_time_test__make_reader(
        dims = list(time = 2L),
        vars = list(time = list(dims = "time", data = c(0, 1))),
        atts = list(
            time = list(
                units = "days since 2050-01-01",
                empty_attr = NULL,
                broken_attr = "ignored"
            )
        ),
        att_errors = list("time:broken_attr" = "simulated attribute I/O error")
    )

    expect_identical(
        cf_dataset_time__optional_attribute(fixture$reader, "time", "units"),
        "days since 2050-01-01"
    )
    expect_null(
        cf_dataset_time__optional_attribute(fixture$reader, "time", "calendar")
    )
    expect_error(
        cf_dataset_time__optional_attribute(
            fixture$reader,
            "time",
            "empty_attr"
        ),
        "Declared CF attribute 'time:empty_attr' has no value"
    )
    expect_error(
        cf_dataset_time__optional_attribute(
            fixture$reader,
            "time",
            "broken_attr"
        ),
        "simulated attribute I/O error"
    )
})
# }}}

# cf_dataset_time__time_kind() and cf_dataset_time__require_ordinary() {{{
test_that("cf_dataset_time__time_kind() classifies ordinary and climatology axes strictly", {
    ordinary_none <- cf_time_test__make_reader(
        dims = list(time = 2L),
        vars = list(time = list(dims = "time", data = c(0, 1))),
        atts = list(time = list(units = "days since 2050-01-01"))
    )
    expect_identical(
        cf_dataset_time__time_kind(ordinary_none$reader),
        "ordinary"
    )

    ordinary_bnds <- cf_time_test__make_reader(
        dims = list(time = 2L),
        vars = list(time = list(dims = "time", data = c(0, 1))),
        atts = list(time = list(bounds = "time_bnds"))
    )
    expect_identical(
        cf_dataset_time__time_kind(ordinary_bnds$reader),
        "ordinary"
    )

    clim <- cf_time_test__make_reader(
        dims = list(time = 2L),
        vars = list(time = list(dims = "time", data = c(0, 1))),
        atts = list(time = list(climatology = "clim_bnds"))
    )
    expect_identical(cf_dataset_time__time_kind(clim$reader), "climatology")

    both <- cf_time_test__make_reader(
        dims = list(time = 2L),
        vars = list(time = list(dims = "time", data = c(0, 1))),
        atts = list(
            time = list(bounds = "time_bnds", climatology = "clim_bnds")
        )
    )
    expect_error(
        cf_dataset_time__time_kind(both$reader),
        "cannot declare both bounds and climatology"
    )

    blank <- cf_time_test__make_reader(
        dims = list(time = 2L),
        vars = list(time = list(dims = "time", data = c(0, 1))),
        atts = list(time = list(bounds = "   "))
    )
    expect_error(
        cf_dataset_time__time_kind(blank$reader),
        "must name one non-empty boundary variable"
    )

    expect_null(cf_dataset_time__require_ordinary(list(kind = "ordinary")))
    expect_error(
        cf_dataset_time__require_ordinary(list(kind = "climatology")),
        "CF climatology is not an ordinary weather time series"
    )
})
# }}}

# cf_dataset_time__method_clauses() and cf_dataset_time__parse_statistics() {{{
test_that("cf_dataset_time__method_clauses() handles grouping, comments, case, and invalid syntax", {
    expect_identical(cf_dataset_time__method_clauses(NULL), character())
    expect_identical(cf_dataset_time__method_clauses("   "), character())
    expect_identical(
        cf_dataset_time__method_clauses(
            "area: mean time: lat: POINT (interval: 1 hour) lon: mean"
        ),
        "POINT"
    )
    expect_identical(
        cf_dataset_time__method_clauses("TIME: point"),
        character()
    )
    expect_identical(
        cf_dataset_time__method_clauses("lon: mean not-time: point"),
        character()
    )
    expect_error(
        cf_dataset_time__method_clauses("time: mean (unclosed"),
        "Invalid parentheses"
    )
    expect_error(
        cf_dataset_time__method_clauses("garbage time: mean"),
        "Invalid leading tokens"
    )
})

test_that("cf_dataset_time__parse_statistics() enforces CF climatology and compound ordinary rules", {
    expect_null(cf_dataset_time__parse_statistics(NULL, kind = "ordinary"))
    expect_null(cf_dataset_time__parse_statistics(
        "area: mean time: mean",
        kind = "ordinary"
    ))
    expect_error(
        cf_dataset_time__parse_statistics(NULL, kind = "climatology"),
        "explicit time cell_methods"
    )

    clim2 <- cf_dataset_time__parse_statistics(
        "area: mean time: MINIMUM Within Years time: MEAN Over Years",
        kind = "climatology"
    )
    expect_identical(
        clim2$raw,
        "area: mean time: MINIMUM Within Years time: MEAN Over Years"
    )
    expect_identical(clim2$operations$method, c("minimum", "mean"))
    expect_identical(clim2$operations$scope, c("within years", "over years"))

    clim3 <- cf_dataset_time__parse_statistics(
        "time: minimum within days time: mean over days time: mean over years",
        kind = "climatology"
    )
    expect_identical(
        clim3$operations$scope,
        c("within days", "over days", "over years")
    )

    amon <- cf_dataset_time__parse_statistics(
        "area: mean time: maximum within days time: mean over days",
        kind = "ordinary",
        has_bounds = TRUE
    )
    expect_identical(amon$operations$method, c("maximum", "mean"))
    expect_identical(amon$operations$scope, c("within days", "over days"))

    expect_error(
        cf_dataset_time__parse_statistics(
            "time: maximum within days time: mean over days",
            kind = "ordinary",
            has_bounds = FALSE
        ),
        "explicit time bounds"
    )
    expect_error(
        cf_dataset_time__parse_statistics(
            "time: mean within years time: mean over years",
            kind = "ordinary",
            has_bounds = TRUE
        ),
        "time:climatology boundary declaration"
    )
    expect_error(
        cf_dataset_time__parse_statistics(
            "time: mean over years time: mean within years",
            kind = "climatology"
        ),
        "Unsupported or incorrectly ordered"
    )
    expect_error(
        cf_dataset_time__parse_statistics(
            "time: bogus within years time: mean over years",
            kind = "climatology"
        ),
        "Unsupported or incorrectly ordered"
    )
})

test_that("cf_dataset_time__statistics() verifies variable presence before parsing", {
    fixture <- cf_time_test__make_reader(
        dims = list(time = 2L),
        vars = list(
            time = list(dims = "time", data = c(0, 1)),
            tas = list(dims = "time", data = c(280, 281))
        ),
        atts = list(
            time = list(bounds = "time_bnds"),
            tas = list(
                cell_methods = "time: maximum within days time: mean over days"
            )
        )
    )
    stats <- cf_dataset_time__statistics(
        fixture$reader,
        "tas",
        kind = "ordinary"
    )
    expect_identical(stats$operations$method, c("maximum", "mean"))
    expect_error(
        cf_dataset_time__statistics(
            fixture$reader,
            "missing",
            kind = "ordinary"
        ),
        "not found"
    )
})
# }}}

# cf_dataset_time__climatology_interpretation() and climatology_clock() {{{
test_that("cf_dataset_time__climatology_interpretation() handles yearly, daily, and 3-stage wraps", {
    make_bounds <- function(start_dt, end_dt) {
        s <- parse_cf_time(
            start_dt,
            "hours since 2000-01-01 00:00:00",
            "standard"
        )
        e <- parse_cf_time(
            end_dt,
            "hours since 2000-01-01 00:00:00",
            "standard"
        )
        list(
            name = "clim_bnds",
            raw_values = cbind(start_dt, end_dt),
            start = s,
            end = e,
            start_coordinates = attr(s, "cf_coordinates", exact = TRUE),
            end_coordinates = attr(e, "cf_coordinates", exact = TRUE),
            time_dimension = 1L,
            dimensions = c("time", "nv")
        )
    }

    # Annual wrap (Dec 1 to Mar 1) vs non-wrap (Mar 1 to Jun 1)
    # 2000-12-01 = 335 days = 8040h; 2001-03-01 = 425 days = 10200h
    b_year <- make_bounds(c(8040, 1440), c(10200, 3648))
    st_year <- cf_dataset_time__parse_statistics(
        "time: mean within years time: mean over years",
        kind = "climatology"
    )
    interp_year <- cf_dataset_time__climatology_interpretation(b_year, st_year)
    expect_identical(interp_year$wraps_year, c(TRUE, FALSE))
    expect_true(all(is.na(interp_year$wraps_day)))
    expect_true(all(is.na(interp_year$full_day)))

    # Daily: full day (00:00 to 00:00), midnight wrap (22:00 to 06:00), daytime (06:00 to 18:00)
    b_day <- make_bounds(c(0, 22, 6), c(24, 30, 18))
    st_day <- cf_dataset_time__parse_statistics(
        "time: mean within days time: mean over days",
        kind = "climatology"
    )
    interp_day <- cf_dataset_time__climatology_interpretation(b_day, st_day)
    expect_true(all(is.na(interp_day$wraps_year)))
    expect_identical(interp_day$wraps_day, c(FALSE, TRUE, FALSE))
    expect_identical(interp_day$full_day, c(TRUE, FALSE, FALSE))

    # 3-stage: same month/day with wrapped clock does NOT trigger wraps_year
    b_three <- make_bounds(c(22), c(366 * 24 + 6))
    st_three <- cf_dataset_time__parse_statistics(
        "time: mean within days time: mean over days time: mean over years",
        kind = "climatology"
    )
    interp_three <- cf_dataset_time__climatology_interpretation(
        b_three,
        st_three
    )
    expect_identical(interp_three$wraps_year, FALSE)
    expect_identical(interp_three$wraps_day, TRUE)
    expect_identical(interp_three$full_day, FALSE)

    # Climatology clock decoration with reversed bounds layout
    b_rev <- b_year
    b_rev$raw_values <- t(b_year$raw_values)
    b_rev$time_dimension <- 2L
    b_rev$dimensions <- c("nv", "time")
    clock <- data.table::data.table(time_index = c(1L, 2L))
    decorated <- cf_dataset_time__climatology_clock(
        clock,
        st_year,
        b_rev,
        positions = c(1L, 2L),
        variable = "tas"
    )
    expect_identical(unique(decorated$time_kind), "climatology")
    expect_identical(unique(decorated$variable), "tas")
    expect_identical(unique(decorated$climatology_bounds_time_dimension), 2L)
    expect_identical(decorated$climatology_bound_start_value, c(8040, 1440))
    expect_identical(decorated$climatology_bound_end_value, c(10200, 3648))
    expect_identical(decorated$climatology_wraps_year, c(TRUE, FALSE))

    bad_bounds <- b_rev
    bad_bounds$time_dimension <- 1L
    expect_error(
        cf_dataset_time__climatology_clock(
            data.table::data.table(time_index = 1L),
            st_year,
            bad_bounds,
            1L
        ),
        "Invalid climatology boundary dimension provenance"
    )
})
# }}}

# cf_dataset_time__boundary_calendar(), bounds(), coordinate_values(), axis() {{{
test_that("cf_dataset_time__boundary_calendar() and validate_boundary_attrs() handle synonyms and conflicts", {
    expect_identical(
        cf_dataset_time__boundary_calendar("noleap"),
        cf_dataset_time__boundary_calendar("365_day")
    )
    expect_false(identical(
        cf_dataset_time__boundary_calendar("360_day"),
        cf_dataset_time__boundary_calendar("365_day")
    ))

    fixture <- cf_time_test__make_reader(
        dims = list(time = 2L, bnds = 2L),
        vars = list(
            time_bnds = list(
                dims = c("bnds", "time"),
                data = matrix(c(0, 1, 1, 2), nrow = 2L, ncol = 2L)
            )
        ),
        atts = list(
            time_bnds = list(
                units = "days since 2050-01-01",
                calendar = "noleap"
            )
        )
    )
    expect_null(cf_dataset_time__validate_boundary_attrs(
        fixture$reader,
        "time_bnds",
        units = "days since 2050-01-01",
        calendar = "365_day"
    ))
    expect_error(
        cf_dataset_time__validate_boundary_attrs(
            fixture$reader,
            "time_bnds",
            units = "hours since 2050-01-01",
            calendar = "365_day"
        ),
        "contradict the time coordinate"
    )
    expect_error(
        cf_dataset_time__validate_boundary_attrs(
            fixture$reader,
            "time_bnds",
            units = "days since 2050-01-01",
            calendar = "360_day",
            error_message = "Custom calendar mismatch"
        ),
        "Custom calendar mismatch"
    )
})

test_that("cf_dataset_time__coordinate_values() and cf_dataset_time__axis() read chunked 1D axes without NetCDF", {
    raw_time <- seq(0.5, 9.5, by = 1)
    fixture <- cf_time_test__make_reader(
        dims = list(time = length(raw_time), lat = 2L),
        vars = list(
            time = list(dims = "time", data = raw_time),
            bad_2d = list(dims = c("time", "lat"), data = matrix(0, 10L, 2L)),
            short_chunk = list(
                dims = "time",
                data = function(start, count, collapse) numeric(1L)
            )
        ),
        atts = list(
            time = list(units = "days since 2060-01-01", calendar = "360_day")
        ),
        max_values = 3L
    )

    axis <- cf_dataset_time__axis(fixture$reader)
    expect_identical(axis$kind, "ordinary")
    expect_identical(axis$calendar, "360_day")
    expect_identical(axis$raw_values, raw_time)
    expect_identical(axis$length, 10L)
    expect_length(fixture$calls$var_get, 4L)
    expect_identical(
        vapply(fixture$calls$var_get, `[[`, integer(1L), "count"),
        c(3L, 3L, 3L, 1L)
    )

    expect_error(
        cf_dataset_time__coordinate_values(fixture$reader, "bad_2d"),
        "exactly one dimension"
    )
    expect_error(
        cf_dataset_time__coordinate_values(fixture$reader, "short_chunk"),
        "incomplete chunk"
    )
})

test_that("cf_dataset_time__bounds() handles time-first, bounds-first, chunking, subsets, and validation", {
    # 6 time steps, bounds-first layout (2 x 6) with max_values = 4 -> max_time = 2 per run
    bnds_mat <- rbind(0:5, 1:6)
    fixture <- cf_time_test__make_reader(
        dims = list(bnds = 2L, time = 6L),
        vars = list(
            time = list(dims = "time", data = (0:5) + 0.5),
            time_bnds = list(dims = c("bnds", "time"), data = bnds_mat)
        ),
        atts = list(
            time = list(
                units = "days since 2060-01-01",
                calendar = "365_day",
                bounds = "time_bnds"
            )
        ),
        max_values = 4L
    )

    full <- cf_dataset_time__bounds(
        fixture$reader,
        units = "days since 2060-01-01",
        calendar = "365_day",
        time_length = 6L
    )
    expect_equal(full$raw_values, bnds_mat)
    expect_length(fixture$calls$var_get, 3L)
    expect_equal(
        cf_dataset_time__orient_bounds(full$raw_values, c("bnds", "time")),
        t(bnds_mat)
    )

    # Non-contiguous subset
    fixture$calls$var_get <- list()
    sub <- cf_dataset_time__bounds(
        fixture$reader,
        units = "days since 2060-01-01",
        calendar = "365_day",
        time_length = 6L,
        indices = c(1L, 2L, 6L)
    )
    expect_length(fixture$calls$var_get, 2L)
    expect_equal(sub$start[seq_len(3L)], full$start[c(1L, 2L, 6L)])
    expect_equal(sub$end[seq_len(3L)], full$end[c(1L, 2L, 6L)])
    expect_equal(
        data.table::as.data.table(sub$start_coordinates),
        data.table::as.data.table(full$start_coordinates[c(1L, 2L, 6L), ])
    )

    # Empty indices for ordinary returns NULL
    expect_null(cf_dataset_time__bounds(
        fixture$reader,
        units = "days since 2060-01-01",
        calendar = "365_day",
        time_length = 6L,
        indices = integer()
    ))

    # Decreasing interval rejected
    bad_fixture <- cf_time_test__make_reader(
        dims = list(time = 2L, bnds = 2L),
        vars = list(
            time = list(dims = "time", data = c(0.5, 1.5)),
            time_bnds = list(
                dims = c("time", "bnds"),
                data = cbind(c(0, 2), c(1, 1))
            )
        ),
        atts = list(
            time = list(
                units = "days since 2060-01-01",
                bounds = "time_bnds"
            )
        )
    )
    expect_error(
        cf_dataset_time__bounds(
            bad_fixture$reader,
            units = "days since 2060-01-01",
            calendar = "standard",
            time_length = 2L
        ),
        "non-decreasing finite intervals"
    )
})
# }}}

# cf_dataset_time__validate_intervals() and selected_bounds() {{{
test_that("cf_dataset_time__validate_intervals() and selected_bounds() enforce point rules and cache reuse", {
    zero_bnds <- cbind(c(0, 1, 2), c(0, 1, 2))
    fixture <- cf_time_test__make_reader(
        dims = list(time = 3L, bnds = 2L),
        vars = list(
            time = list(dims = "time", data = c(0, 1, 2)),
            time_bnds = list(dims = c("time", "bnds"), data = zero_bnds),
            tas_point = list(dims = "time", data = c(280, 281, 282)),
            tas_mean = list(dims = "time", data = c(280, 281, 282)),
            tas_shifted = list(dims = "time", data = c(280, 281, 282))
        ),
        atts = list(
            time = list(
                units = "days since 2060-01-01",
                calendar = "standard",
                bounds = "time_bnds"
            ),
            tas_point = list(cell_methods = "lat: time: POINT"),
            tas_mean = list(cell_methods = "time: mean"),
            tas_shifted = list(cell_methods = "time: point")
        )
    )

    axis <- cf_dataset_time__axis(fixture$reader)
    fixture$calls$var_get <- list()

    cache_box <- NULL
    first <- cf_dataset_time__selected_bounds(
        fixture$reader,
        axis = axis,
        indices = c(1L, 3L),
        variable = "tas_point",
        cached = cache_box,
        on_cache = function(entry) cache_box <<- entry
    )
    expect_length(first$start, 2L)
    expect_identical(first$start, first$end)
    expect_length(fixture$calls$var_get, 2L)
    expect_identical(cache_box$indices, c(1L, 3L))

    # Reusing cache_box for a subset performs zero var_get calls
    fixture$calls$var_get <- list()
    second <- cf_dataset_time__selected_bounds(
        fixture$reader,
        axis = axis,
        indices = 3L,
        variable = "tas_point",
        cached = cache_box,
        on_cache = function(entry) cache_box <<- entry
    )
    expect_length(fixture$calls$var_get, 0L)
    expect_identical(second$start, first$start[[2L]])

    # Non-point variable with zero-width bounds is rejected
    expect_error(
        cf_dataset_time__selected_bounds(
            fixture$reader,
            axis = axis,
            indices = c(1L, 3L),
            variable = "tas_mean",
            cached = cache_box
        ),
        "unless its time cell method is point"
    )

    # Point variable whose coordinate does not match zero-width bound is rejected
    expect_error(
        cf_dataset_time__validate_intervals(
            fixture$reader,
            variable = "tas_shifted",
            native = cbind(c(0, 1), c(0, 1)),
            name = "time_bnds",
            coordinate = c(0.5, 1)
        ),
        "Instantaneous CF bounds must equal their native time coordinate"
    )
})
# }}}

# vim: fdm=marker :
