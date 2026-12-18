# Provide an independently specified end-of-hour input covering an entire year.
# Zero shortwave avoids tying timing/thermodynamic tests to the solar fixture.
reference_test__bundle <- function(year = 2001L, timezone = 8) {
    begin <- as.POSIXct(sprintf("%d-01-01", year), tz = "UTC") - timezone * 3600
    end <- as.POSIXct(sprintf("%d-01-01", year + 1L), tz = "UTC") -
        timezone * 3600
    time <- seq(begin + 3600, end, by = 3600)
    list(
        data = data.table::data.table(
            utc_time = time,
            tas = 263.15,
            tdps = 258.15,
            ps = 101325,
            uas = 3,
            vas = 4,
            rsds = 0,
            fdir = 0,
            rlds = 1080000,
            clt = 0.51,
            pr = 0.001
        ),
        units = c(
            tas = "K",
            tdps = "K",
            ps = "Pa",
            uas = "m s-1",
            vas = "m s-1",
            rsds = "J m-2",
            fdir = "J m-2",
            rlds = "J m-2",
            clt = "1",
            pr = "m"
        ),
        grid = list(latitude = 23.25, longitude = 113.25),
        interval_seconds = 3600,
        provenance = list(source = "synthetic test")
    )
}

# Match the explicit metadata expected from a site with no baseline EPW.
reference_test__site <- function() {
    shift_site(
        "point",
        113.3,
        23.2,
        metadata = list(timezone = 8, elevation = 41, country = "China")
    )
}

reference_test__annual <- function(
    bundle = reference_test__bundle(),
    year = 2001,
    leap_day = "drop",
    precipitation = "missing",
    site = reference_test__site(),
    normalized = NULL
) {
    input <- if (is.null(normalized)) era_epw__normalize(bundle) else normalized
    era_epw__annual(input, era_epw__site(site), year, leap_day, precipitation)
}

reference_test__run <- function(
    dir,
    data = reference_test__bundle(),
    year = 2001,
    sites = reference_test__site(),
    ...
) {
    shift_epw_reanalysis(shift_era5(year), sites, dir, data = data, ...)
}

test_that("reference EPW maps interval end, units, wind and explicit missing fields", {
    input <- reference_test__bundle()
    original <- serialize(input, NULL)
    normalized <- era_epw__normalize(input)
    annual <- reference_test__annual(normalized = normalized)
    weather <- annual$weather
    expect_identical(serialize(input, NULL), original)
    expect_equal(nrow(weather), 8760)
    expect_equal(
        weather[1, .(month, day, hour, minute)],
        data.table::data.table(month = 1L, day = 1L, hour = 1L, minute = 60L)
    )
    expect_equal(
        weather[8760, .(month, day, hour)],
        data.table::data.table(month = 12L, day = 31L, hour = 24L)
    )
    expect_equal(
        annual$diagnostics$utc_time[[1]],
        as.POSIXct("2000-12-31 17:00:00", tz = "UTC")
    )
    expect_equal(weather$dry_bulb_temperature, rep(-10, 8760))
    expect_equal(weather$dew_point_temperature, rep(-15, 8760))
    expect_equal(
        weather$horizontal_infrared_radiation_intensity_from_sky,
        rep(300, 8760)
    )
    expect_equal(weather$wind_speed, rep(5, 8760))
    expect_equal(weather$wind_direction, rep(216.869897645844, 8760))
    expect_equal(weather$total_sky_cover, rep(5L, 8760))
    expect_equal(weather$opaque_sky_cover, rep(99, 8760))
    expect_equal(weather$liquid_precip_depth, rep(999, 8760))
    expect_equal(
        annual$diagnostics$source_precipitation_water_equivalent_mm,
        rep(1, 8760)
    )
    expect_true(all(
        annual$diagnostics$energyplus_humidity_ratio_kg_kg <
            annual$diagnostics$source_humidity_ratio_kg_kg
    ))
    # Direct value from the documented IFS equation, independent of the helper.
    expected_rh <- 100 *
        exp(
            17.502 *
                (258.15 - 273.16) /
                (258.15 - 32.19) -
                17.502 * (263.15 - 273.16) / (263.15 - 32.19)
        )
    expect_equal(weather$relative_humidity, rep(expected_rh, 8760))
    # IFS chapter 12 gas constants define the source mixing ratio. Verify
    # against q/(1-q) from equation 7.4, independently of the adapter's form.
    source_e <- 611.21 * exp(17.502 * (258.15 - 273.16) / (258.15 - 32.19))
    epsilon <- 287.0597 / 461.5250
    source_q <- epsilon * source_e / (101325 - (1 - epsilon) * source_e)
    expect_equal(
        annual$diagnostics$source_humidity_ratio_kg_kg,
        rep(source_q / (1 - source_q), 8760),
        tolerance = 1e-12
    )
    liquid <- reference_test__annual(
        normalized = normalized,
        precipitation = "total_water_equivalent"
    )
    expect_equal(liquid$weather$liquid_precip_depth, rep(1, 8760))
    expect_equal(liquid$weather$liquid_precip_rate, rep(1, 8760))
})

test_that("reference leap policy checks omitted hours and preserves them", {
    input <- era_epw__normalize(reference_test__bundle(2000))
    drop <- reference_test__annual(normalized = input, year = 2000)
    keep <- reference_test__annual(
        normalized = input,
        year = 2000,
        leap_day = "keep"
    )
    expect_equal(nrow(drop$weather), 8760)
    expect_equal(nrow(drop$omitted), 24)
    expect_equal(nrow(keep$weather), 8784)
    expect_equal(sum(keep$weather$month == 2 & keep$weather$day == 29), 24)
    input$data <- input$data[
        -which(format(input$data$utc_time, "%m-%d") == "02-29")[[1]]
    ]
    expect_error(
        reference_test__annual(normalized = input, year = 2000),
        "Missing 1 required UTC"
    )
    western <- era_epw__calendar(2001, -8, "keep")
    expect_equal(
        tail(western$utc_time, 1),
        as.POSIXct("2002-01-01 08:00:00", tz = "UTC")
    )
})

test_that("reference inputs reject implicit repairs and ambiguous units or times", {
    native <- reference_test__bundle()
    flux <- reference_test__bundle()
    flux$data$rlds <- flux$data$rlds / 3600
    flux$units[["rlds"]] <- "W/m2"
    expect_equal(era_epw__normalize(native)$data, era_epw__normalize(flux)$data)
    expect_false(identical(
        era_epw__normalize(native)$sha256,
        era_epw__normalize(flux)$sha256
    ))
    bundle <- reference_test__bundle()
    bundle$units[["pr"]] <- "kg m-2 s-1"
    expect_error(era_epw__normalize(bundle), "preceding-hour depth")
    bundle <- reference_test__bundle()
    bundle$data$utc_time[2] <- bundle$data$utc_time[1]
    expect_error(era_epw__normalize(bundle), "unique ordered")
    bundle <- reference_test__bundle()
    bundle$interval_seconds <- 10800
    expect_error(era_epw__normalize(bundle), "interval_seconds")
    for (field in c("tas", "rlds", "ps")) {
        input <- era_epw__normalize(reference_test__bundle())
        input$data[[field]][1] <- NA_real_
        expect_error(reference_test__annual(normalized = input), "non-finite")
    }
    for (field in c("rsds", "clt", "pr")) {
        input <- era_epw__normalize(reference_test__bundle())
        input$data[[field]][1] <- -0.05
        expect_error(
            reference_test__annual(normalized = input),
            "physical inconsistency"
        )
    }
    input <- era_epw__normalize(reference_test__bundle())
    input$data$tdps[1] <- input$data$tas[1] + 0.05
    expect_error(
        reference_test__annual(normalized = input),
        "physical inconsistency"
    )
})

test_that("reference shortwave conserves horizontal energy and rejects impossible beam", {
    bundle <- reference_test__bundle()
    calendar <- era_epw__calendar(2001, 8, "drop")
    geometry <- solar__epw_interval_geometry(calendar, 23.2, 113.3, 8)
    # Set a noon beam below the extraterrestrial limit. A shared geometry
    # fixture tests conservation; absolute solar accuracy is tested elsewhere.
    i <- which(calendar$month == 6 & calendar$day == 21 & calendar$hour == 13)
    bundle$data$rsds[i] <- 400 * 3600
    bundle$data$fdir[i] <- 250 * 3600
    annual <- reference_test__annual(bundle)
    expect_equal(annual$weather$diffuse_horizontal_radiation[i], 150)
    expect_equal(
        annual$weather$direct_normal_radiation[i] *
            geometry$effective_solar_projection[i],
        250
    )
    bundle$data$fdir[i] <- 401 * 3600
    expect_error(reference_test__annual(bundle), "physical inconsistency")
    bundle$data$fdir[i] <- bundle$data$rsds[i] <- 2000 * 3600
    expect_error(reference_test__annual(bundle), "DNI exceeds")
    bundle <- reference_test__bundle()
    bundle$data$fdir[1] <- bundle$data$rsds[1] <- 1
    expect_error(reference_test__annual(bundle), "without solar projection")
})

test_that("public reference conversion is offline, resumable and failure preserving", {
    local_mocked_bindings(cds__config = function(...) {
        stop("unexpected network")
    })
    dir <- withr::local_tempdir()
    input <- reference_test__bundle()
    one <- reference_test__run(dir, data = input)
    expect_identical(one$status, "complete")
    expect_false(one$reused)
    expect_true(file.exists(one$epw))
    expect_equal(EpwFile$new(one$epw)$header("GROUND TEMPERATURES"), "0")
    expect_equal(
        EpwFile$new(one$epw)$data()$liquid_precip_depth,
        rep(1, 8760)
    )
    one_missing <- reference_test__run(
        dir,
        data = input,
        precipitation = "missing"
    )
    expect_equal(
        EpwFile$new(one_missing$epw)$data()$liquid_precip_depth,
        rep(999, 8760)
    )
    two <- reference_test__run(dir, data = input)
    expect_true(two$reused)
    expect_identical(two$epw, one$epw)
    # A damaged output must not be accepted on a subsequent run.
    cat("\ncorrupt\n", file = one$epw, append = TRUE)
    three <- reference_test__run(dir, data = input)
    expect_false(three$reused)
    expect_true(file.exists(one$epw))
    expect_false(identical(one$epw, three$epw))
    hash <- checksum_file(three$epw)
    four <- reference_test__run(dir, data = input, resume = FALSE)
    expect_identical(checksum_file(four$epw), hash)
    input$data$tdps[1] <- input$data$tas[1] + 1
    expect_warning(
        failed <- reference_test__run(dir, data = input),
        "1 reference EPW job"
    )
    expect_identical(failed$status, "failed")
    expect_true(is.na(failed$epw))
    expect_true(file.exists(failed$receipt))
    expect_false(dir.exists(state__lock_path(file.path(dir, ".reference"))))
    expect_error(
        shift_epw_reanalysis(
            shift_era5(2001, product = "land"),
            reference_test__site(),
            dir,
            data = input
        ),
        "single_levels"
    )
    # Provider identity must be checked even if a caller supplies a structurally
    # valid future reanalysis descriptor with the same product name.
    other_provider <- shift_era5(2001)
    other_provider@dataset <- "era6"
    expect_error(
        shift_epw_reanalysis(other_provider, reference_test__site(), dir),
        "requires"
    )
    no_height <- shift_site("point", 113, 23, metadata = list(timezone = 8))
    expect_error(reference_test__run(dir, data = input, sites = no_height))
})

test_that("monthly CDS requests respect requested years and retain boundary days", {
    request <- era_epw__requests(shift_era5(1995:2014), reference_test__site())
    expect_length(request, 484)
    expect_identical(request[["1994-12-instant"]]$day, "31")
    expect_identical(request[["2015-01-accumulated"]]$day, "01")
    expect_length(request[["2000-02-instant"]]$day, 29)
    expect_length(request[["2001-02-instant"]]$variable, 6)
    expect_length(request[["2001-02-accumulated"]]$variable, 4)
    expect_equal(request[[1]]$area, c(23.325, 113.175, 23.075, 113.425))
    dir <- withr::local_tempdir()
    input_hash <- era_epw__hash(list(
        dataset = era5__dataset_id("single_levels", "cds"),
        request = request[[1]]
    ))
    era_epw__json(
        list(input_sha256 = input_hash, status = "submitting"),
        file.path(dir, "receipt.json")
    )
    local_mocked_bindings(cds__submit = function(...) stop("must not resubmit"))
    expect_error(
        era_epw__retrieve(request[[1]], shift_era5(1995), dir),
        "no remote locator"
    )
})

# Write a tiny rectilinear NetCDF with distinct point values so nearest-point
# selection is checked against known values, not another extraction helper.
reference_test__netcdf <- function(path) {
    handle <- RNetCDF::create.nc(path)
    on.exit(RNetCDF::close.nc(handle))
    for (axis in c("latitude", "longitude", "valid_time")) {
        RNetCDF::dim.def.nc(handle, axis, 2)
        RNetCDF::var.def.nc(handle, axis, "NC_DOUBLE", axis)
    }
    RNetCDF::var.put.nc(handle, "latitude", c(23, 23.25))
    RNetCDF::var.put.nc(handle, "longitude", c(113, 113.25))
    RNetCDF::var.put.nc(handle, "valid_time", c(0, 3600))
    RNetCDF::att.put.nc(
        handle,
        "valid_time",
        "units",
        "NC_CHAR",
        "seconds since 2000-01-01 00:00:00"
    )
    RNetCDF::var.def.nc(
        handle,
        "t2m",
        "NC_DOUBLE",
        c("longitude", "latitude", "valid_time")
    )
    RNetCDF::att.put.nc(handle, "t2m", "units", "NC_CHAR", "K")
    RNetCDF::var.put.nc(handle, "t2m", array(271:278, dim = c(2, 2, 2)))
}

test_that("reference NetCDF extraction selects bounded nearest point and unpacks scale/offset", {
    path <- withr::local_tempfile(fileext = ".nc")
    reference_test__netcdf(path)
    handle <- RNetCDF::open.nc(path)
    field <- tryCatch(
        era_epw__read_field(handle, "tas", reference_test__site()),
        finally = RNetCDF::close.nc(handle)
    )
    expect_equal(field$data$value, c(274, 278))
    expect_equal(field$grid, c(latitude = 23.25, longitude = 113.25))
    expect_equal(as.numeric(diff(field$data$utc_time), units = "secs"), 3600)
    expect_identical(field$units, "K")

    # Packed CF storage must be decoded before temperatures reach weather conversion.
    handle <- RNetCDF::open.nc(path, write = TRUE)
    RNetCDF::att.put.nc(handle, "t2m", "scale_factor", "NC_DOUBLE", 0.1)
    RNetCDF::att.put.nc(handle, "t2m", "add_offset", "NC_DOUBLE", 250)
    RNetCDF::close.nc(handle)
    handle <- RNetCDF::open.nc(path)
    withr::defer(RNetCDF::close.nc(handle))
    packed <- era_epw__read_field(handle, "tas", reference_test__site())
    expect_equal(packed$data$value, c(277.4, 277.8))

    # Unified hyperslab reader preserves numerical parity with era__read_netcdf()
    cf_read <- era__read_netcdf(path, "tas", reference_test__site())
    expect_equal(cf_read$data$value, packed$data$value)
    expect_equal(cf_read$data$grid_lat, rep(23.25, 2L))
    expect_equal(cf_read$data$grid_lon, rep(113.25, 2L))
    expect_identical(cf_read$units, "K")
    expect_identical(cf_read$variable, "t2m")
})

test_that("unified hyperslab reader enforces strict expver in EPW mode and collapses expver in CF mode", {
    path <- withr::local_tempfile(fileext = ".nc")
    handle <- RNetCDF::create.nc(path)
    for (axis in c("longitude", "latitude", "expver", "valid_time")) {
        n <- if (axis == "valid_time") 3L else 2L
        RNetCDF::dim.def.nc(handle, axis, n)
        RNetCDF::var.def.nc(handle, axis, "NC_DOUBLE", axis)
    }
    RNetCDF::var.put.nc(handle, "latitude", c(23, 23.25))
    RNetCDF::var.put.nc(handle, "longitude", c(113, 113.25))
    # Reversed expver order: 5 before 1; CF reader must prefer expver=1 first
    RNetCDF::var.put.nc(handle, "expver", c(5, 1))
    RNetCDF::var.put.nc(handle, "valid_time", c(0, 3600, 7200))
    RNetCDF::att.put.nc(
        handle,
        "valid_time",
        "units",
        "NC_CHAR",
        "seconds since 2000-01-01 00:00:00"
    )
    RNetCDF::var.def.nc(
        handle,
        "t2m",
        "NC_DOUBLE",
        c("longitude", "latitude", "expver", "valid_time")
    )
    RNetCDF::att.put.nc(handle, "t2m", "units", "NC_CHAR", "K")
    vals <- array(NA_real_, dim = c(2, 2, 2, 3))
    # Nearest point is (lon=2, lat=2) -> (113.25, 23.25)
    # expver slice 1 is expver=5; slice 2 is expver=1
    vals[2, 2, 1, ] <- c(295, 296, 297)
    vals[2, 2, 2, ] <- c(281, NA_real_, 283)
    RNetCDF::var.put.nc(handle, "t2m", vals)
    RNetCDF::close.nc(handle)

    nc <- RNetCDF::open.nc(path)
    withr::defer(RNetCDF::close.nc(nc))
    expect_error(
        era_epw__read_field(nc, "tas", reference_test__site()),
        "Ambiguous ERA5 dimension"
    )
    cf <- era__read_netcdf(path, "tas", reference_test__site())
    expect_equal(cf$data$value, c(281, 296, 283))
    expect_equal(cf$data$grid_lat, rep(23.25, 3L))
    expect_equal(cf$data$grid_lon, rep(113.25, 3L))
})

test_that("CDS interruption resumes the original job and validates cached bytes", {
    dir <- withr::local_tempdir()
    request <- list(variable = "test")
    submitted <- downloaded <- waits <- 0L
    local_mocked_bindings(
        cds__config = function() list(key = "private-test-key"),
        cds__submit = function(...) {
            submitted <<- submitted + 1L
            list(
                dataset_id = "era5",
                request_id = "same-job",
                monitor_url = "https://example.invalid/same-job",
                status = "accepted"
            )
        },
        cds__wait = function(job, ...) {
            waits <<- waits + 1L
            expect_identical(job$request_id, "same-job")
            if (waits == 1L) {
                stop("temporary interruption")
            }
            job$status <- "successful"
            job
        },
        cds__result = function(...) {
            list(url = "https://example.invalid/result")
        },
        cds__download = function(asset, target, ...) {
            downloaded <<- downloaded + 1L
            writeBin(charToRaw("known response"), target)
        }
    )
    expect_error(
        era_epw__retrieve(request, shift_era5(2001), dir),
        "temporary interruption"
    )
    path <- era_epw__retrieve(request, shift_era5(2001), dir)
    expect_equal(submitted, 1)
    expect_equal(downloaded, 1)
    expect_identical(era_epw__retrieve(request, shift_era5(2001), dir), path)
    expect_equal(downloaded, 1)
    expect_equal(waits, 2)
    writeBin(charToRaw("corrupted"), path)
    era_epw__retrieve(request, shift_era5(2001), dir)
    expect_equal(downloaded, 2)
    expect_equal(submitted, 1)
})

test_that("batch results retain absent years and lock ownership is respected", {
    dir <- withr::local_tempdir()
    lock <- state__lock_path(file.path(dir, ".reference"))
    dir.create(lock)
    writeLines("active test owner", file.path(lock, "owner.json"))
    expect_error(reference_test__run(dir), "locked")
    expect_true(file.exists(file.path(lock, "owner.json")))
    unlink(lock, recursive = TRUE)
    sites <- list(
        reference_test__site(),
        shift_site(
            "other",
            113.3,
            23.2,
            metadata = list(timezone = 8, elevation = 41)
        )
    )
    expect_warning(
        result <- reference_test__run(
            dir,
            year = 2001:2002,
            sites = sites,
            data = list(
                point = reference_test__bundle(),
                other = reference_test__bundle()
            )
        ),
        "2 reference EPW job"
    )
    expect_equal(nrow(result), 4)
    expect_equal(result[year == 2001, status], rep("complete", 2))
    expect_equal(result[year == 2002, status], rep("failed", 2))
})

# Store all ten fields on the same native hourly NetCDF axis for an end-to-end
# offline reader test; this also exercises unit and source-hash provenance.
reference_test__netcdf_year <- function(path, bundle) {
    handle <- RNetCDF::create.nc(path)
    on.exit(RNetCDF::close.nc(handle))
    RNetCDF::dim.def.nc(handle, "time", nrow(bundle$data))
    RNetCDF::var.def.nc(handle, "time", "NC_DOUBLE", "time")
    RNetCDF::var.put.nc(handle, "time", as.numeric(bundle$data$utc_time))
    RNetCDF::att.put.nc(
        handle,
        "time",
        "units",
        "NC_CHAR",
        "seconds since 1970-01-01 00:00:00"
    )
    for (axis in c("latitude", "longitude")) {
        RNetCDF::var.def.nc(handle, axis, "NC_DOUBLE", character())
        RNetCDF::var.put.nc(handle, axis, bundle$grid[[axis]])
    }
    manifest <- era5__variable_manifest()
    for (v in ERA_EPW_VARIABLES) {
        name <- manifest[variable_id == v]$aliases[[1L]][[1L]]
        RNetCDF::var.def.nc(handle, name, "NC_DOUBLE", "time")
        RNetCDF::att.put.nc(handle, name, "units", "NC_CHAR", bundle$units[[v]])
        RNetCDF::var.put.nc(handle, name, bundle$data[[v]])
    }
}

test_that("complete native NetCDF converts offline and missing per-site input stays offline", {
    skip_on_cran()
    path <- withr::local_tempfile(fileext = ".nc")
    dir <- withr::local_tempdir()
    bundle <- reference_test__bundle()
    reference_test__netcdf_year(path, bundle)
    downloads <- 0L
    local_mocked_bindings(
        cds__config = function(...) stop("unexpected network"),
        era_epw__download = function(...) {
            downloads <<- downloads + 1L
            stop("unexpected download")
        }
    )
    read <- era_epw__read_files(path, reference_test__site())
    expect_equal(
        as.numeric(read$data$utc_time),
        as.numeric(bundle$data$utc_time)
    )
    expect_equal(read$data$rlds, bundle$data$rlds)
    expect_identical(read$provenance$files$sha256, checksum_file(path))
    result <- reference_test__run(dir, data = path)
    expect_identical(result$status, "complete")
    expect_equal(nrow(EpwFile$new(result$epw)$data()), 8760)
    expect_error(
        era_epw__read_files(c(path, path), reference_test__site()),
        "duplicated"
    )

    # An explicit local-data map cannot authorize a remote fallback for missing data.
    missing <- shift_site(
        "missing",
        113.3,
        23.2,
        metadata = list(timezone = 8, elevation = 41)
    )
    expect_warning(
        res_miss <- reference_test__run(
            withr::local_tempdir(),
            sites = list(reference_test__site(), missing),
            data = list(point = bundle, missing = NULL)
        ),
        "1 reference EPW job"
    )
    expect_identical(downloads, 0L)
    expect_identical(res_miss$status, c("complete", "failed"))
    expect_match(res_miss$error[[2L]], "Local input is missing")
})

# A complete native UTC leap year plus padding, with independently calculable
# alternating accumulated inputs. Solar fields are zero to isolate timing.
fractional_test__bundle <- function() {
    time <- seq(
        as.POSIXct("1999-12-30", tz = "UTC"),
        as.POSIXct("2001-01-02", tz = "UTC"),
        by = "hour"
    )
    even <- (as.numeric(time) / 3600) %% 2 == 0
    bundle <- reference_test__bundle()
    bundle$data <- data.table::data.table(
        utc_time = time,
        tas = 280 + as.integer(even),
        tdps = 270,
        ps = 101325,
        uas = 3,
        vas = 4,
        rsds = 0,
        fdir = 0,
        rlds = data.table::fifelse(even, 200, 400),
        clt = 0.5,
        pr = data.table::fifelse(even, 1, 3)
    )
    bundle$units[c("uas", "vas", "rsds", "fdir", "rlds", "pr")] <- c(
        "m/s",
        "m/s",
        "Wh/m2",
        "Wh/m2",
        "Wh/m2",
        "mm"
    )
    bundle$grid <- list(latitude = -12.5, longitude = 131)
    bundle$provenance <- list(source = "synthetic fractional-offset test")
    bundle
}

test_that("fractional reference calendars preserve overlap energy and leap hours", {
    input <- era_epw__normalize(fractional_test__bundle())
    site <- shift_site(
        "darwin",
        lat = -12.415,
        lon = 130.877,
        metadata = list(timezone = 9.5, elevation = 31.4)
    )
    original <- serialize(input, NULL)
    annual <- reference_test__annual(
        normalized = input,
        year = 2000,
        leap_day = "keep",
        precipitation = "total_water_equivalent",
        site = site
    )
    expect_equal(nrow(annual$weather), 8784)
    expect_equal(annual$weather$dry_bulb_temperature, rep(280.5 - 273.15, 8784))
    expect_equal(
        annual$weather$horizontal_infrared_radiation_intensity_from_sky,
        rep(300, 8784)
    )
    expect_equal(annual$weather$liquid_precip_depth, rep(2, 8784))
    expect_equal(sum(annual$weather$liquid_precip_depth), 17568)
    expect_identical(serialize(input, NULL), original)
    expect_equal(
        annual$alignment$source_utc_lower[1],
        as.POSIXct("1999-12-31 15:00:00", tz = "UTC")
    )
    expect_equal(
        annual$alignment$source_utc_upper[1],
        as.POSIXct("1999-12-31 16:00:00", tz = "UTC")
    )
    expect_equal(annual$alignment$upper_weight, rep(0.5, 8784))
    dropped <- reference_test__annual(
        normalized = input,
        year = 2000,
        precipitation = "total_water_equivalent",
        site = site
    )
    expect_equal(nrow(dropped$weather), 8760)
    expect_equal(nrow(dropped$omitted), 24)
    expect_equal(sum(!dropped$alignment$retained), 24)
    quarter <- era_epw__calendar(2000, 5.75, "keep")
    aligned <- era_epw__align_local(input$data, quarter)
    expect_equal(unique(aligned$alignment$upper_weight), 0.25)
    expect_setequal(unique(aligned$data$rlds), c(250, 350))
    gap <- input
    gap$data <- gap$data[
        -which(gap$data$utc_time == annual$alignment$source_utc_lower[1])
    ]
    expect_error(
        reference_test__annual(normalized = gap, year = 2000, site = site),
        "Missing"
    )
    directory <- withr::local_tempdir()
    result <- reference_test__run(
        directory,
        year = 2000,
        sites = site,
        data = fractional_test__bundle(),
        leap_day = "keep"
    )
    expect_identical(result$status, "complete")
    expect_match(readLines(result$epw, n = 1), ",9.5,31.4$")
    mapping <- file.path(dirname(result$epw), "time-alignment.csv")
    expect_true(file.exists(mapping))
    expect_equal(nrow(data.table::fread(mapping)), 8784)
    reused <- reference_test__run(
        directory,
        year = 2000,
        sites = site,
        data = fractional_test__bundle(),
        leap_day = "keep"
    )
    expect_true(reused$reused)
})

# Two individually unsaturated endpoints can slightly overshoot saturation under
# linear T/e interpolation due to convexity of e_s(T). Fractional alignment
# clamps that convexity overshoot to saturation (Td = T) and audits it
# explicitly, while genuinely invalid endpoints still abort strictly.
test_that("fractional alignment audits convex saturation overshoot and rejects invalid endpoints", {
    input <- era_epw__normalize(fractional_test__bundle())$data[1:2]
    data.table::set(input, j = "tas", value = c(293.0739746, 291.6134949))
    data.table::set(input, j = "tdps", value = c(293.057251, 291.6097412))
    calendar <- era_epw__calendar(2000, 9.5, "keep")[1]
    calendar$utc_time <- input$utc_time[1] + 1800
    expect_true(all(input$tdps < input$tas))
    aligned <- era_epw__align_local(input, calendar)
    expect_equal(aligned$data$tdps, aligned$data$tas)
    expect_identical(
        aligned$adjustments$fractional_interpolation_saturation_clamped$hours,
        1L
    )
    expect_gt(
        aligned$adjustments$fractional_interpolation_saturation_clamped$max_delta,
        0
    )
    input$tdps <- 270
    input$rsds <- c(-1, 3)
    expect_error(
        era_epw__align_local(input, calendar),
        "physical inconsistency"
    )
    input$rsds <- 0
    input$ps <- c(100, 101325)
    expect_error(
        era_epw__align_local(input, calendar),
        "physical inconsistency"
    )
})

# Write a complete synthetic year with a known affine temperature field and
# opposing east/west winds. Independent analytic expectations expose errors
# in corner order, axis direction, derived-variable order and time alignment.
era_spatial_test__file <- function(
    path,
    reverse_lat = FALSE,
    longitude = c(-0.125, 0.125),
    missing_corner = FALSE
) {
    handle <- RNetCDF::create.nc(path)
    on.exit(RNetCDF::close.nc(handle))
    latitude <- if (reverse_lat) c(0.25, 0) else c(0, 0.25)
    time <- as.numeric(as.POSIXct("2001-01-01", tz = "UTC")) + (1:8760) * 3600
    axes <- list(longitude = longitude, latitude = latitude, time = time)
    for (axis in names(axes)) {
        RNetCDF::dim.def.nc(handle, axis, length(axes[[axis]]))
        RNetCDF::var.def.nc(handle, axis, "NC_DOUBLE", axis)
        RNetCDF::var.put.nc(handle, axis, axes[[axis]])
    }
    RNetCDF::att.put.nc(
        handle,
        "time",
        "units",
        "NC_CHAR",
        "seconds since 1970-01-01 00:00:00"
    )
    base <- c(
        t2m = 283.15,
        d2m = 273.15,
        sp = 101325,
        u10 = 0,
        v10 = 3,
        ssrd = 0,
        fdir = 0,
        strd = 1080000,
        tcc = 0.5,
        tp = 0
    )
    units <- c(
        "K",
        "K",
        "Pa",
        "m s-1",
        "m s-1",
        "J m-2",
        "J m-2",
        "J m-2",
        "1",
        "m"
    )
    for (i in seq_along(base)) {
        variable <- names(base)[[i]]
        RNetCDF::var.def.nc(handle, variable, "NC_DOUBLE", names(axes))
        RNetCDF::att.put.nc(handle, variable, "units", "NC_CHAR", units[[i]])
        corners <- rep(base[[i]], 4)
        if (variable %in% c("t2m", "d2m")) {
            corners <- corners + c(0, 4, 8, 12)
        }
        if (variable == "u10") {
            corners <- c(-2, 2, -2, 2)
        }
        if (missing_corner && variable == "t2m") {
            RNetCDF::att.put.nc(
                handle,
                variable,
                "_FillValue",
                "NC_DOUBLE",
                -9999
            )
            corners[[4L]] <- -9999
        }
        if (reverse_lat) {
            corners <- corners[c(3, 4, 1, 2)]
        }
        RNetCDF::var.put.nc(
            handle,
            variable,
            array(rep(corners, 8760), c(2, 2, 8760))
        )
    }
}

# Common site metadata isolates extraction from timezone and height choices.
era_spatial_test__site <- function(lon = 0, lat = 0.0625) {
    shift_site(
        "spatial",
        lon,
        lat,
        metadata = list(timezone = 0, elevation = 0)
    )
}

era_spatial_test__run <- function(
    directory,
    data,
    site = era_spatial_test__site(),
    method = "bilinear"
) {
    reference_test__run(
        directory,
        sites = site,
        data = data,
        extraction_method = method
    )
}

era_spatial_test__expect_tdb <- function(res, expected) {
    expect_identical(res$status, "complete")
    expect_equal(
        EpwFile$new(res$epw)$data()$dry_bulb_temperature,
        rep(expected, 8760)
    )
}

test_that("local ERA5 spatial methods produce traceable annual weather and distinct caches", {
    path <- withr::local_tempfile(fileext = ".nc")
    directory <- withr::local_tempdir()
    era_spatial_test__file(path)
    site <- era_spatial_test__site()
    results <- lapply(c("nearest", "bilinear", "mean"), function(method) {
        result <- era_spatial_test__run(directory, path, site, method)
        expect_identical(result$status, "complete")
        expect_false(result$reused)
        result
    })
    temperatures <- vapply(
        results,
        function(result) {
            weather <- EpwFile$new(result$epw)$data()
            expect_equal(nrow(weather), 8760)
            weather$dry_bulb_temperature[[1L]]
        },
        numeric(1L)
    )
    expect_equal(temperatures, c(10, 14, 16))
    # Averaging wind speed first would retain sqrt(13), rather than 3 m/s.
    expect_equal(EpwFile$new(results[[2L]]$epw)$data()$wind_speed, rep(3, 8760))
    receipt <- jsonlite::read_json(results[[2L]]$receipt, simplifyVector = TRUE)
    expect_identical(receipt$options$extraction_method, "bilinear")
    expect_equal(
        receipt$provenance$spatial$sources$weight,
        c(0.375, 0.375, 0.125, 0.125)
    )
    expect_identical(receipt$provenance$spatial$grid_role, "target_point")
    expect_equal(receipt$grid$latitude, 0.0625)
    expect_equal(
        receipt$provenance$spatial$sources$grid_lat,
        c(0, 0, 0.25, 0.25)
    )
    expect_true(all(is.finite(receipt$provenance$spatial$sources$grid_dist_km)))
    expect_length(unique(vapply(results, `[[`, character(1L), "receipt")), 3)
    again <- era_spatial_test__run(directory, path, site, "bilinear")
    expect_true(again$reused)
    expect_identical(again$epw, results[[2L]]$epw)
    idw <- era_spatial_test__run(
        directory,
        path,
        era_spatial_test__site(-0.125, 0),
        "idw"
    )
    era_spatial_test__expect_tdb(idw, 10)
    idw_receipt <- jsonlite::read_json(idw$receipt, simplifyVector = TRUE)
    expect_equal(idw_receipt$provenance$spatial$sources$weight, c(1, 0, 0, 0))
})

test_that("ERA5 interpolation respects descending axes, dateline and regional edges", {
    path <- withr::local_tempfile(fileext = ".nc")
    directory <- withr::local_tempdir()
    era_spatial_test__file(
        path,
        reverse_lat = TRUE,
        longitude = c(179.875, -179.875)
    )
    era_spatial_test__expect_tdb(
        era_spatial_test__run(directory, path, era_spatial_test__site(180)),
        14
    )
    # An exact eastern endpoint remains a valid cell boundary.
    era_spatial_test__expect_tdb(
        era_spatial_test__run(
            directory,
            path,
            era_spatial_test__site(-179.875, 0.25)
        ),
        22
    )
    expect_warning(
        outside <- era_spatial_test__run(
            directory,
            path,
            era_spatial_test__site(179.5)
        ),
        "failed"
    )
    expect_identical(outside$status, "failed")
    expect_match(outside$error, "outside")
})

test_that("ERA5 interpolation cannot silently drop missing sources or fetch point data", {
    path <- withr::local_tempfile(fileext = ".nc")
    directory <- withr::local_tempdir()
    era_spatial_test__file(path, missing_corner = TRUE)
    expect_warning(
        result <- era_spatial_test__run(
            directory,
            path,
            era_spatial_test__site(-0.125, 0),
            "idw"
        ),
        "failed"
    )
    expect_identical(result$status, "failed")
    expect_match(result$error, "finite")
    expect_error(
        shift_epw_reanalysis(
            shift_era5(2001, access = "arco"),
            era_spatial_test__site(),
            withr::local_tempdir(),
            extraction_method = "bilinear"
        ),
        "gridded CDS"
    )
    expect_error(
        era_spatial_test__run(
            withr::local_tempdir(),
            list(data = data.frame(x = 1)),
            method = "mean"
        ),
        "local NetCDF"
    )
})

# ERA5 diffuse shortwave and longwave contracts {{{
# Build matched hourly horizontal accumulations with a known diffuse residual.
longwave_test__era <- function() {
    time <- as.POSIXct("2001-01-01", tz = "UTC") + 0:3 * 3600
    make <- function(value) {
        list(
            units = "J m-2",
            data = data.table::data.table(
                utc_time = time,
                value = value * 3600,
                grid_lat = 23,
                grid_lon = 113,
                grid_dist_km = 0
            )
        )
    }
    list(rsds = make(c(0, 100, 300, 0)), fdir = make(c(0, 40, 250, 0)))
}

test_that("ERA5 diffuse uses matched horizontal fluxes and ARCO access", {
    raw <- longwave_test__era()
    expect_equal(
        era__canonical_hourly(raw, "rsdsdiff")$data$rsdsdiff,
        c(0, 60, 50, 0)
    )
    expect_equal(
        era__canonical_hourly(raw, "rsdsdiff")$data$utc_time,
        raw$rsds$data$utc_time - 3600
    )
    expect_identical(era5__source_variables("rsdsdiff"), c("rsds", "fdir"))
    expect_identical(era5__resolve_access(shift_era5(2001), "rsdsdiff"), "arco")
    expect_identical(
        era5__resolve_access(shift_era5(2001, access = "cds"), "rsdsdiff"),
        "cds"
    )
    expect_error(era5__source_variables("rsdsdiff", "land"), "does not provide")
    raw$fdir$data <- raw$fdir$data[-2]
    expect_error(
        era__canonical_hourly(raw, "rsdsdiff"),
        "identical complete hourly"
    )
    raw <- longwave_test__era()
    raw$fdir$data$value[2] <- 101 * 3600
    expect_error(era__canonical_hourly(raw, "rsdsdiff"), "FDIR exceeds SSRD")
    raw <- longwave_test__era()
    raw$fdir$units <- "K"
    expect_error(era__canonical_hourly(raw, "rsdsdiff"), "units")
})

test_that("longwave opt-in extends all roles without changing default contracts", {
    base <- hourly_transform("kernel_qdm")
    disabled <- hourly_transform("kernel_qdm", include_longwave = FALSE)
    enabled <- hourly_transform("kernel_qdm", include_longwave = TRUE)
    expect_identical(base@options, disabled@options)
    original <- transform__recipe(base)
    recipe <- transform__recipe(enabled)
    expect_true(recipe$options$include_longwave)
    restored <- transform__from_spec(transform__spec_value(enabled))
    expect_identical(restored@options, enabled@options)
    expect_false(identical(
        transform__spec_value(base),
        transform__spec_value(enabled)
    ))
    expect_true("rlds" %in% morpher__input_variables(recipe))
    expect_false("rlds" %in% morpher__input_variables(original))
    expect_true(
        "rlds" %in% reanalysis__variables(shift_era5(1995:2014), recipe)
    )
    expect_equal(morpher__recipe_required_frequency(recipe)[["rlds"]], "3hr")
    expect_error(
        hourly_transform("kernel_qdm", include_longwave = "yes"),
        "flag"
    )
})

# Unit conversions must preserve interval identity before the two radiation
# series are joined; a mixed-unit input previously shifted only one series.
test_that("ERA5 diffuse aligns mixed flux and energy units without changing inputs", {
    raw <- longwave_test__era()
    raw$fdir$units <- "W m-2"
    data.table::set(
        raw$fdir$data,
        j = "value",
        value = raw$fdir$data$value / 3600
    )
    original <- data.table::copy(raw$fdir$data)
    result <- era__canonical_hourly(raw, "rsdsdiff")$data
    expect_equal(result$rsdsdiff, c(0, 60, 50, 0))
    expect_equal(result$utc_time, original$utc_time - 3600)
    expect_identical(raw$fdir$data, original)
    raw$rsds$data <- raw$rsds$data[0]
    raw$fdir$data <- raw$fdir$data[0]
    expect_error(era__canonical_hourly(raw, "rsdsdiff"), "complete hourly")
})

# Public longwave options must reach the existing per-signal validator and IDs.
test_that("public longwave settings are validated and persisted", {
    enabled <- hourly_transform(
        "kernel_qdm",
        include_longwave = TRUE,
        rlds = list(grid_points = 128L, min_samples = 3L)
    )
    expect_identical(enabled@options$signal_overrides$rlds$grid_points, 128L)
    expect_identical(enabled@options$signal_overrides$rlds$min_samples, 3L)
    restored <- transform__from_spec(transform__spec_value(enabled))
    expect_identical(restored@options, enabled@options)
    expect_error(
        hourly_transform("kernel_qdm", rlds = list(grid_points = 128L)),
        "Unknown transformation variable"
    )
    expect_error(
        hourly_transform(
            "kernel_qdm",
            include_longwave = TRUE,
            rlds = list(grid_points = 1L)
        ),
        "grid_points"
    )
})
# }}}

# Live ERA5 workflow {{{
# Skip the real ERA5 workflow unless a developer has deliberately enabled it.
# Once enabled, missing credentials are a test failure rather than a skip so a
# scheduled workflow cannot appear healthy without exercising CDS.
# era5_live__skip_unless_enabled {{{
era5_live__skip_unless_enabled <- function() {
    run <- tolower(Sys.getenv("EPWSHIFTR_RUN_LIVE_ERA5", "false"))
    testthat::skip_if_not(
        run %in% c("1", "true", "yes"),
        "Set EPWSHIFTR_RUN_LIVE_ERA5=true to run the live ERA5 test."
    )
    skip_on_cran()
    skip_if_offline()
    cds__config()
    invisible(TRUE)
}
# }}}

test_that("ERA5 can be retrieved, normalized, persisted, and reused", {
    era5_live__skip_unless_enabled()
    store_path <- tempfile("era5-live-store-")
    store <- EsgStore$new(store_path)
    store$close()
    site <- shift_site(epw = get_cache_epw(), id = "SIN")
    stage <- shift_stage__new(
        ShiftFiles,
        "files",
        store_path = store_path
    )
    recipe <- transform__recipe(daily_transform("isimip3basd"))
    source <- shift_era5(
        years = 2000,
        variables = "tas",
        frequency = "day",
        access = "arco",
        timeout = 1800,
        poll_interval = 2
    )

    climate <- reanalysis__materialize(stage, recipe, site, source)
    files <- list.files(
        file.path(store_path, "sources", "reanalysis", "era5"),
        pattern = "[.]nc$",
        recursive = TRUE,
        full.names = TRUE
    )

    expect_true(S7::S7_inherits(climate, ShiftClimate))
    expect_true(all(shift_inspect(climate, "coverage")$complete))
    expect_length(files, 1L)
    expect_gt(file.info(files)$size, 0)

    reused <- reanalysis__materialize(stage, recipe, site, source)
    expect_true(S7::S7_inherits(reused, ShiftClimate))
    expect_true(reused@meta$reused)
    expect_identical(
        files,
        list.files(
            file.path(store_path, "sources", "reanalysis", "era5"),
            pattern = "[.]nc$",
            recursive = TRUE,
            full.names = TRUE
        )
    )
})
# }}}

test_that("era_epw__normalize keeps sha256 invariant to extra columns and align_local preserves caller immutability", {
    utc_time <- seq(
        as.POSIXct("2019-12-31 12:00:00", tz = "UTC"),
        as.POSIXct("2020-01-01 18:00:00", tz = "UTC"),
        by = 3600
    )
    n <- length(utc_time)
    df <- data.frame(
        utc_time = utc_time,
        tas = rep(300, n),
        tdps = rep(290, n),
        ps = rep(101325, n),
        uas = rep(2, n),
        vas = rep(1, n),
        clt = rep(0.4, n),
        pr = rep(0, n),
        rsds = rep(180, n),
        fdir = rep(90, n),
        rlds = rep(380, n)
    )
    units <- stats::setNames(
        c(
            "K",
            "K",
            "Pa",
            "m s-1",
            "m s-1",
            "1",
            "m",
            "J m-2",
            "J m-2",
            "J m-2"
        ),
        c(
            "tas",
            "tdps",
            "ps",
            "uas",
            "vas",
            "clt",
            "pr",
            "rsds",
            "fdir",
            "rlds"
        )
    )
    bundle_a <- list(
        data = df,
        units = units,
        grid = list(latitude = 1.37, longitude = 103.98),
        interval_seconds = 3600
    )
    df_extra <- df
    df_extra$extra_note <- seq_len(n)
    bundle_b <- utils::modifyList(bundle_a, list(data = df_extra))
    norm_a <- era_epw__normalize(bundle_a)
    norm_b <- era_epw__normalize(bundle_b)
    expect_identical(norm_a$sha256, norm_b$sha256)

    # Fractional timezone (-5.5) across New Year boundary: verify interpolation & immutability
    cal_frac <- list(
        year = c(2019L, 2020L),
        month = c(12L, 1L),
        day = c(31L, 1L),
        hour = c(18L, 19L),
        utc_time = as.POSIXct(
            c("2019-12-31 23:30:00", "2020-01-01 00:30:00"),
            tz = "UTC"
        ),
        retained = c(TRUE, TRUE)
    )
    src_copy <- data.table::copy(norm_a$data)
    aligned_frac <- era_epw__align_local(norm_a$data, cal_frac)
    expect_identical(norm_a$data, src_copy)
    data.table::set(aligned_frac$data, j = "tas", value = c(0, 0))
    expect_identical(norm_a$data, src_copy)

    # Whole-hour calendar (weight == 0) must also protect caller via copy
    cal_whole <- list(
        year = c(2019L, 2020L),
        month = c(12L, 1L),
        day = c(31L, 1L),
        hour = c(23L, 0L),
        utc_time = as.POSIXct(
            c("2019-12-31 23:00:00", "2020-01-01 00:00:00"),
            tz = "UTC"
        ),
        retained = c(TRUE, TRUE)
    )
    aligned_whole <- era_epw__align_local(norm_a$data, cal_whole)
    data.table::set(aligned_whole$data, j = "tas", value = c(0, 0))
    expect_identical(norm_a$data, src_copy)
})

test_that("shift_epw_reanalysis() records provenance$elevation_source and enforces elevation_source = 'explicit'", {
    bundle <- reference_test__bundle(2020L)
    site_exp <- shift_site(
        "exp_site",
        lon = 113.3,
        lat = 23.2,
        metadata = list(timezone = 8, elevation = 41, country = "China")
    )
    out_dir <- withr::local_tempdir()
    res <- shift_epw_reanalysis(
        shift_era5(2020L),
        sites = site_exp,
        dir = out_dir,
        data = bundle,
        elevation_source = "explicit"
    )
    expect_identical(res$status, "complete")
    receipt <- jsonlite::read_json(res$receipt, simplifyVector = TRUE)
    expect_identical(receipt$provenance$elevation_source, "explicit")

    site_missing_elev <- shift_site(
        "no_elev",
        lon = 113.3,
        lat = 23.2,
        metadata = list(timezone = 8, country = "China")
    )
    expect_error(
        shift_epw_reanalysis(
            shift_era5(2020L),
            sites = site_missing_elev,
            dir = withr::local_tempdir(),
            data = bundle,
            elevation_source = "explicit"
        ),
        "elevation"
    )
})

test_that("era_epw__job keeps its 7-parameter signature, preserves provenance$geopotential through normalize, and writes RFC 3339 UTC timestamps", {
    expect_identical(
        names(formals(era_epw__job)),
        c(
            "input",
            "metadata",
            "source",
            "year",
            "options",
            "directory",
            "resume"
        )
    )

    geo_sha <- strrep("a", 64L)
    bundle <- reference_test__bundle(2001L)
    bundle$provenance$geopotential <- list(
        asset_sha256 = geo_sha,
        grid_lat = 23.25,
        grid_lon = 113.25
    )
    norm <- era_epw__normalize(bundle)
    expect_identical(norm$provenance$geopotential$asset_sha256, geo_sha)
    expect_equal(norm$provenance$geopotential$grid_lat, 23.25)
    expect_equal(norm$provenance$geopotential$grid_lon, 113.25)

    # Receipt timestamps strictly conform to RFC 3339 UTC (YYYY-MM-DDTHH:MM:SSZ).
    rfc3339_pat <- "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}Z$"
    out_dir <- withr::local_tempdir()
    res_ok <- reference_test__run(out_dir, data = bundle)
    expect_identical(res_ok$status, "complete")
    rec_ok <- jsonlite::read_json(res_ok$receipt[[1L]], simplifyVector = FALSE)
    expect_true(grepl(rfc3339_pat, rec_ok$started_at))
    expect_identical(rec_ok$provenance$geopotential$asset_sha256, geo_sha)

    # Source-stage failure receipts also emit RFC 3339 UTC timestamps.
    bad_bundle <- reference_test__bundle(2001L)
    bad_bundle$interval_seconds <- 1800
    fail_dir <- withr::local_tempdir()
    expect_warning(
        res_fail <- reference_test__run(fail_dir, data = bad_bundle),
        "failed"
    )
    rec_fail <- jsonlite::read_json(
        res_fail$receipt[[1L]],
        simplifyVector = FALSE
    )
    expect_true(grepl(rfc3339_pat, rec_fail$time))
})

test_that("ERA5 packing quantization tolerances clamp audibly, preserve strict above-tolerance aborts, and handle fractional solar/saturation alignment", {
    # 1. Within-tolerance ERA5 ARCO float32/packing noise clamps cleanly and
    #    is audited in receipt$quantization_adjustments.
    bundle <- reference_test__bundle(2001L)
    cal <- era_epw__calendar(2001L, 8, "drop")
    noon_idx <- which(cal$month == 6L & cal$day == 21L & cal$hour == 13L)
    bundle$data$tdps[1L] <- bundle$data$tas[1L] + 0.00275
    bundle$data$rsds[2L] <- -3.24e-4 * 3600
    bundle$data$fdir[2L] <- 0
    bundle$data$rsds[noon_idx] <- 400 * 3600
    bundle$data$fdir[noon_idx] <- (400 + 5e-4) * 3600
    bundle$data$clt[3L] <- -5e-7
    bundle$data$clt[4L] <- 1 + 5e-7
    bundle$data$pr[5L] <- -5e-7 / 1000

    dir <- withr::local_tempdir()
    res <- reference_test__run(dir, data = bundle)
    expect_identical(res$status, "complete")
    rec <- jsonlite::read_json(res$receipt[[1L]], simplifyVector = TRUE)
    adj <- rec$quantization_adjustments
    expect_true(is.list(adj))
    expect_identical(as.integer(adj$tdps_above_tas$hours), 1L)
    expect_equal(adj$tdps_above_tas$max_delta, 0.00275, tolerance = 1e-6)
    expect_identical(as.integer(adj$rsds_negative$hours), 1L)
    expect_identical(as.integer(adj$fdir_above_rsds$hours), 1L)
    expect_identical(as.integer(adj$clt_bounds$hours), 2L)
    expect_identical(as.integer(adj$pr_negative$hours), 1L)

    # 2. Above-tolerance violations abort with diagnostic variable & magnitude.
    bad_td <- era_epw__normalize(reference_test__bundle(2001L))
    bad_td$data$tdps[1L] <- bad_td$data$tas[1L] + 0.05
    expect_error(
        reference_test__annual(normalized = bad_td),
        "tdps > tas"
    )
    bad_rsds <- era_epw__normalize(reference_test__bundle(2001L))
    bad_rsds$data$rsds[1L] <- -0.05
    expect_error(
        reference_test__annual(normalized = bad_rsds),
        "rsds < 0"
    )

    # 3. Twilight sunrise/sunset boundary hour with tiny refraction sliver
    #    reclassifies to diffuse conserving GHI = rsds; deep-night still aborts.
    geom <- solar__epw_interval_geometry(cal, 23.2, 113.3, 8)
    proj <- geom$effective_solar_projection
    # Find a dark hour immediately preceding a sunlit hour (sunrise boundary).
    sunrise_adj <- which(
        proj <= 0 & c(proj[-1L], proj[[1L]]) > 0
    )[[1L]]
    twi_bundle <- reference_test__bundle(2001L)
    twi_bundle$data$rsds[sunrise_adj] <- 0.06 * 3600
    twi_bundle$data$fdir[sunrise_adj] <- 0.02 * 3600
    twi_annual <- reference_test__annual(twi_bundle)
    expect_equal(
        twi_annual$weather$global_horizontal_radiation[sunrise_adj],
        0.06,
        tolerance = 1e-12
    )
    expect_equal(
        twi_annual$weather$diffuse_horizontal_radiation[sunrise_adj],
        0.06,
        tolerance = 1e-12
    )
    expect_equal(
        twi_annual$weather$direct_normal_radiation[sunrise_adj],
        0
    )
    expect_identical(
        twi_annual$adjustments$twilight_zero_projection_fdir$hours,
        1L
    )
    # Boundary hour exceeding twilight threshold still aborts strictly.
    twi_big <- reference_test__bundle(2001L)
    twi_big$data$rsds[sunrise_adj] <- 5 * 3600
    twi_big$data$fdir[sunrise_adj] <- 2 * 3600
    expect_error(
        reference_test__annual(twi_big),
        "without solar projection"
    )

    # 4. Fractional UTC+9.5 (Darwin): convex saturation interpolation and
    #    solar-projection-weighted shortwave splitting prevent dark-hour beam
    #    smearing and conserve shortwave energy.
    frac <- fractional_test__bundle()
    # Set saturated alternating hours (295 K and 300 K) to trigger Jensen
    # vapour-pressure convexity overshoot on fractional interpolation.
    frac$data$tas <- ifelse(
        (as.numeric(frac$data$utc_time) / 3600) %% 2 == 0,
        295,
        300
    )
    frac$data$tdps <- frac$data$tas
    # Inject realistic sunlit shortwave on a single Darwin daytime day.
    darwin <- shift_site(
        "darwin",
        lat = -12.415,
        lon = 130.877,
        metadata = list(timezone = 9.5, elevation = 31.4)
    )
    darwin_utc <- frac$data$utc_time
    sun_hours <- format(darwin_utc, "%Y-%m-%d", tz = "UTC") == "2000-06-15" &
        as.integer(format(darwin_utc, "%H", tz = "UTC")) %in% 0:9
    # Assign 200 Wh/m2 GHI and 100 Wh/m2 FDIR on sunlit UTC hours (including
    # sunset UTC hour 09:00 covering 17:30-18:30 local, straddling sunset).
    frac$data$rsds[sun_hours] <- 200
    frac$data$fdir[sun_hours] <- 100
    norm_frac <- era_epw__normalize(frac)
    annual_frac <- reference_test__annual(
        normalized = norm_frac,
        year = 2000L,
        leap_day = "drop",
        site = darwin
    )
    expect_true(all(
        annual_frac$weather$dew_point_temperature <=
            annual_frac$weather$dry_bulb_temperature + 1e-12
    ))
    expect_gt(
        annual_frac$adjustments$fractional_interpolation_saturation_clamped$hours,
        0L
    )
    # Total shortwave energy across June 15 local day is conserved exactly.
    june_mask <- annual_frac$weather$month == 6L &
        annual_frac$weather$day %in% 15:16
    expect_equal(
        sum(annual_frac$weather$global_horizontal_radiation[june_mask]),
        sum(frac$data$rsds[sun_hours]),
        tolerance = 1e-9
    )
})

test_that("shift_epw_reanalysis() returns a shift_table with reanalysis view", {
    out_dir <- withr::local_tempdir("era5-epw-shift-table-")
    res <- reference_test__run(out_dir)
    expect_s3_class(res, "shift_table")
    expect_identical(attr(res, "shift_view", exact = TRUE), "reanalysis")
    expect_identical(
        class(data.table::as.data.table(res)),
        c("data.table", "data.frame")
    )
})

# vim: fdm=marker :
