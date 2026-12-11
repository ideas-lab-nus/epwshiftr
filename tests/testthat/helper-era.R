# Create a small ERA-style NetCDF file with explicit CF time, latitude, and
# longitude coordinates for adapter tests.
# write_test_era_netcdf {{{
write_test_era_netcdf <- function(
    path,
    variable = "t2m",
    values,
    time,
    latitude = 37.75,
    longitude = c(237.5, 237.75),
    units = "K"
) {
    handle <- RNetCDF::create.nc(path)
    on.exit(RNetCDF::close.nc(handle), add = TRUE)
    RNetCDF::dim.def.nc(handle, "longitude", length(longitude))
    RNetCDF::dim.def.nc(handle, "latitude", length(latitude))
    RNetCDF::dim.def.nc(handle, "time", length(time))
    RNetCDF::var.def.nc(handle, "longitude", "NC_DOUBLE", "longitude")
    RNetCDF::var.def.nc(handle, "latitude", "NC_DOUBLE", "latitude")
    RNetCDF::var.def.nc(handle, "time", "NC_DOUBLE", "time")
    RNetCDF::var.def.nc(
        handle,
        variable,
        "NC_DOUBLE",
        c("longitude", "latitude", "time")
    )
    RNetCDF::att.put.nc(
        handle,
        "time",
        "units",
        "NC_CHAR",
        "hours since 2000-01-01 00:00:00"
    )
    RNetCDF::att.put.nc(handle, "time", "calendar", "NC_CHAR", "standard")
    RNetCDF::att.put.nc(handle, variable, "units", "NC_CHAR", units)
    RNetCDF::var.put.nc(handle, "longitude", longitude)
    RNetCDF::var.put.nc(handle, "latitude", latitude)
    RNetCDF::var.put.nc(handle, "time", time)
    RNetCDF::var.put.nc(handle, variable, values)
    invisible(path)
}
# }}}

# Create an ERA5 ARCO point-timeseries NetCDF fixture with `valid_time` and
# scalar `latitude`/`longitude` coordinates for unified reanalysis store tests.
# write_test_era5_point_nc {{{
write_test_era5_point_nc <- function(
    path,
    variable_nc,
    units,
    utc_time,
    values,
    grid_lat,
    grid_lon
) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    nc <- RNetCDF::create.nc(path)
    on.exit(RNetCDF::close.nc(nc), add = TRUE)
    RNetCDF::dim.def.nc(nc, "valid_time", length(utc_time))
    RNetCDF::var.def.nc(nc, "valid_time", "NC_DOUBLE", "valid_time")
    RNetCDF::att.put.nc(
        nc,
        "valid_time",
        "units",
        "NC_CHAR",
        "seconds since 1970-01-01 00:00:00"
    )
    RNetCDF::att.put.nc(nc, "valid_time", "calendar", "NC_CHAR", "standard")
    RNetCDF::var.put.nc(nc, "valid_time", as.numeric(utc_time))

    RNetCDF::var.def.nc(nc, "latitude", "NC_DOUBLE", character())
    RNetCDF::att.put.nc(nc, "latitude", "units", "NC_CHAR", "degrees_north")
    RNetCDF::var.put.nc(nc, "latitude", grid_lat)

    RNetCDF::var.def.nc(nc, "longitude", "NC_DOUBLE", character())
    RNetCDF::att.put.nc(nc, "longitude", "units", "NC_CHAR", "degrees_east")
    RNetCDF::var.put.nc(nc, "longitude", grid_lon)

    RNetCDF::var.def.nc(nc, variable_nc, "NC_DOUBLE", "valid_time")
    RNetCDF::att.put.nc(nc, variable_nc, "units", "NC_CHAR", units)
    RNetCDF::var.put.nc(nc, variable_nc, values)
    invisible(path)
}
# }}}

# Create a gridded ERA5 NetCDF fixture with explicit `longitude`, `latitude`,
# and `valid_time` axes for spatial interpolation and split-CDS tests.
# write_test_era5_grid_nc {{{
write_test_era5_grid_nc <- function(
    path,
    variable_nc,
    units,
    utc_time,
    grid_lats,
    grid_lons,
    base_value
) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    nc <- RNetCDF::create.nc(path)
    on.exit(RNetCDF::close.nc(nc), add = TRUE)
    RNetCDF::dim.def.nc(nc, "longitude", length(grid_lons))
    RNetCDF::dim.def.nc(nc, "latitude", length(grid_lats))
    RNetCDF::dim.def.nc(nc, "valid_time", length(utc_time))
    RNetCDF::var.def.nc(nc, "longitude", "NC_DOUBLE", "longitude")
    RNetCDF::var.def.nc(nc, "latitude", "NC_DOUBLE", "latitude")
    RNetCDF::var.def.nc(nc, "valid_time", "NC_DOUBLE", "valid_time")
    RNetCDF::att.put.nc(nc, "longitude", "units", "NC_CHAR", "degrees_east")
    RNetCDF::att.put.nc(nc, "latitude", "units", "NC_CHAR", "degrees_north")
    RNetCDF::att.put.nc(
        nc,
        "valid_time",
        "units",
        "NC_CHAR",
        "seconds since 1970-01-01 00:00:00"
    )
    RNetCDF::att.put.nc(nc, "valid_time", "calendar", "NC_CHAR", "standard")
    RNetCDF::var.put.nc(nc, "longitude", grid_lons)
    RNetCDF::var.put.nc(nc, "latitude", grid_lats)
    RNetCDF::var.put.nc(nc, "valid_time", as.numeric(utc_time))
    RNetCDF::var.def.nc(
        nc,
        variable_nc,
        "NC_DOUBLE",
        c("longitude", "latitude", "valid_time")
    )
    RNetCDF::att.put.nc(nc, variable_nc, "units", "NC_CHAR", units)
    arr <- array(
        base_value,
        dim = c(length(grid_lons), length(grid_lats), length(utc_time))
    )
    RNetCDF::var.put.nc(nc, variable_nc, arr)
    invisible(path)
}
# }}}

# Return a public availability-shaped table for deterministic batch workflow
# tests without contacting an ESGF index node.
# test_cmip6_availability {{{
test_cmip6_availability <- function(
    variables,
    scenarios,
    member,
    frequency,
    index_node,
    source = NULL,
    grid = NULL,
    ...
) {
    models <- if (is.null(source)) {
        c("Model-A", "Model-B", "Model-C")
    } else {
        source
    }
    grid <- if (is.null(grid)) "gn" else grid
    tables <- stats::setNames(
        vapply(
            frequency,
            function(value) {
                shift_stage__coalesce(
                    shift_spec__cmip6_table_id(value),
                    "unknown"
                )
            },
            character(1L)
        ),
        names(frequency)
    )
    data.frame(
        source_id = models,
        variant_label = rep(member, length(models)),
        grid_label = rep(grid, length(models)),
        frequency = rep(
            paste(unique(frequency), collapse = "+"),
            length(models)
        ),
        frequency_spec = I(rep(list(frequency), length(models))),
        table_id = rep(paste(unique(tables), collapse = "+"), length(models)),
        table = I(rep(list(tables), length(models))),
        complete = TRUE,
        complete_experiments = length(scenarios) + 1L,
        required_experiments = length(scenarios) + 1L,
        available_pairs = length(variables) * (length(scenarios) + 1L),
        required_pairs = length(variables) * (length(scenarios) + 1L),
        missing = NA_character_,
        index_node = index_node,
        stringsAsFactors = FALSE
    )
}
# }}}

# Preserve Dataset candidates in tests that exercise batch construction rather
# than live ESGF File coverage. Focused tests override this helper to model
# period gaps explicitly.
# test_cmip6_period_coverage {{{
test_cmip6_period_coverage <- function(candidates, ...) {
    data.table::as.data.table(candidates)
}
# }}}

# vim: fdm=marker :
