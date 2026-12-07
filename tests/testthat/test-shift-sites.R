# Plan against shared local catalogs; no live ESGF or network request is needed.
test_local_dependencies(list(
    availability = test_cmip6_availability,
    shift_resolve__cmip6_period_coverage = test_cmip6_period_coverage
))

sites_test__epw <- function(
    city = "Beijing",
    state = "Beijing",
    country = "CHN",
    wmo = "545110",
    lat = 39.8,
    lon = 116.47,
    tz = 8,
    elev = 31.3,
    file = tempfile(
        pattern = paste0(gsub("[^A-Za-z0-9]", "_", city), "_"),
        fileext = ".epw"
    )
) {
    lines <- readLines(get_cache_epw(), warn = FALSE)
    lines[[1L]] <- sprintf(
        "LOCATION,%s,%s,%s,TEST,%s,%.2f,%.2f,%.1f,%.1f",
        city,
        state,
        country,
        wmo,
        lat,
        lon,
        tz,
        elev
    )
    writeLines(lines, file)
    normalizePath(file, winslash = "/", mustWork = TRUE)
}

test_that("shift_site() inherits EPW LOCATION metadata and honors caller overrides", {
    epw_path <- sites_test__epw(
        city = "Beijing",
        state = "BJ",
        country = "CHN",
        wmo = "545110",
        lat = 39.8,
        lon = 116.47,
        tz = 8,
        elev = 31.3
    )
    on.exit(unlink(epw_path), add = TRUE)

    site_from_path <- shift_site(epw_path)
    expect_equal(site_from_path@metadata$timezone, 8)
    expect_equal(site_from_path@metadata$elevation, 31.3)
    expect_identical(site_from_path@metadata$state, "BJ")
    expect_identical(site_from_path@metadata$country, "CHN")
    expect_identical(site_from_path@metadata$wmo_number, "545110")
    expect_identical(site_from_path@metadata$metadata_source, "epw")

    # Explicit coordinates and label still inherit EPW LOCATION metadata.
    site_explicit <- shift_site(
        id = "BJ",
        lon = 116.4,
        lat = 39.9,
        label = "Beijing Explicit",
        epw = epw_path
    )
    expect_equal(site_explicit@metadata$timezone, 8)
    expect_equal(site_explicit@metadata$elevation, 31.3)
    expect_identical(site_explicit@metadata$country, "CHN")
    expect_identical(site_explicit@metadata$metadata_source, "epw")

    # EpwFile object input also inherits EPW metadata.
    site_from_obj <- shift_site(epw_file_read(epw_path))
    expect_equal(site_from_obj@metadata$timezone, 8)
    expect_equal(site_from_obj@metadata$elevation, 31.3)
    expect_identical(site_from_obj@metadata$wmo_number, "545110")
    expect_identical(site_from_obj@metadata$metadata_source, "epw")

    # Caller metadata takes precedence without mutating caller's list.
    caller_meta <- list(timezone = 9, elevation = 50, custom_tag = "urban")
    caller_copy <- caller_meta
    site_override <- shift_site(epw_path, metadata = caller_meta)
    expect_identical(caller_meta, caller_copy)
    expect_equal(site_override@metadata$timezone, 9)
    expect_equal(site_override@metadata$elevation, 50)
    expect_identical(site_override@metadata$state, "BJ")
    expect_identical(site_override@metadata$country, "CHN")
    expect_identical(site_override@metadata$wmo_number, "545110")
    expect_identical(site_override@metadata$metadata_source, "epw")
    expect_identical(site_override@metadata$custom_tag, "urban")
})

test_that("shift_sites() builds validated ShiftSites from tables, EPWs, lists, and dots", {
    cities_df <- data.frame(
        id = sprintf("city_%02d", 1:10),
        label = c(
            "Beijing",
            "Shanghai",
            "Guangzhou",
            "Singapore",
            "Tokyo",
            "Mumbai",
            "London",
            "Paris",
            "New York",
            "Sydney"
        ),
        lon = c(
            116.41,
            121.47,
            113.26,
            103.98,
            139.69,
            72.88,
            -0.13,
            2.35,
            -74.01,
            151.21
        ),
        lat = c(
            39.90,
            31.23,
            23.13,
            1.37,
            35.69,
            19.08,
            51.51,
            48.86,
            40.71,
            -33.87
        ),
        timezone = c(8, 8, 8, 8, 9, 5.5, 0, 1, -5, 10),
        elevation = c(43, 4, 21, 15, 40, 14, 11, 35, 10, 19),
        state = c(
            "BJ",
            "SH",
            "GD",
            NA_character_,
            "Tokyo",
            "MH",
            NA_character_,
            "IDF",
            "NY",
            "NSW"
        ),
        country = c(
            "CHN",
            "CHN",
            "CHN",
            "SGP",
            "JPN",
            "IND",
            "GBR",
            "FRA",
            "USA",
            "AUS"
        ),
        stringsAsFactors = FALSE
    )

    from_df <- shift_sites(cities_df)
    from_dt <- shift_sites(data.table::as.data.table(cities_df))

    expect_true(S7::S7_inherits(from_df, ShiftSites))
    expect_true(S7::S7_inherits(from_df, S7::S7_object))
    expect_false(S7::S7_inherits(from_df, ShiftStage))
    expect_identical(length(from_df), 10L)
    expect_identical(names(from_df), cities_df$id)
    expect_identical(
        data.table::as.data.table(from_df),
        data.table::as.data.table(from_dt)
    )

    dt <- data.table::as.data.table(from_df)
    expect_s3_class(dt, "data.table")
    expect_identical(
        names(dt),
        c(
            "id",
            "label",
            "lon",
            "lat",
            "timezone",
            "elevation",
            "state",
            "country",
            "epw"
        )
    )
    expect_equal(nrow(dt), 10L)
    expect_equal(dt$timezone[[6L]], 5.5)
    expect_true(is.na(dt$state[[4L]]))
    expect_true(all(is.na(dt$epw)))

    # Subsetting and extraction methods
    sub_num <- from_df[c(1L, 6L, 10L)]
    expect_true(S7::S7_inherits(sub_num, ShiftSites))
    expect_identical(length(sub_num), 3L)
    expect_identical(names(sub_num), c("city_01", "city_06", "city_10"))

    sub_chr <- from_df[c("city_09", "city_02")]
    expect_identical(names(sub_chr), c("city_09", "city_02"))

    sub_lgl <- from_df[seq_len(10L) <= 2L]
    expect_identical(names(sub_lgl), c("city_01", "city_02"))

    sub_all <- from_df[]
    expect_identical(names(sub_all), names(from_df))

    s_one <- from_df[[6L]]
    expect_true(S7::S7_inherits(s_one, ShiftSite))
    expect_identical(s_one@id, "city_06")
    expect_equal(s_one@metadata$timezone, 5.5)

    s_named <- from_df[["city_10"]]
    expect_identical(s_named@label, "Sydney")
    expect_equal(s_named@metadata$timezone, 10)

    # Subsetting errors
    expect_error(from_df["missing_city"], "Unknown site ID")
    expect_error(from_df[99L], "out of bounds")
    expect_error(from_df[0L], "at least one site")
    expect_error(from_df[c(1L, 1L)], "unique")
    expect_error(from_df[NA_integer_], "NA")
    expect_error(from_df[["missing_city"]], "Unknown site ID")
    expect_error(from_df[[11L]], "out of bounds")
    expect_error(from_df[[0L]], "1")

    # Character vector of local EPWs and EPW-backed data.frame
    epw1 <- sites_test__epw(
        city = "Beijing",
        state = "BJ",
        country = "CHN",
        wmo = "545110",
        lat = 39.8,
        lon = 116.47,
        tz = 8,
        elev = 31.3
    )
    epw2 <- sites_test__epw(
        city = "Tokyo",
        state = "TYO",
        country = "JPN",
        wmo = "476620",
        lat = 35.69,
        lon = 139.69,
        tz = 9,
        elev = 40
    )
    on.exit(unlink(c(epw1, epw2)), add = TRUE)

    from_epws <- shift_sites(c(epw1, epw2))
    expect_identical(length(from_epws), 2L)
    epw_dt <- data.table::as.data.table(from_epws)
    expect_equal(epw_dt$timezone, c(8, 9))
    expect_equal(epw_dt$elevation, c(31.3, 40))
    expect_identical(epw_dt$country, c("CHN", "JPN"))
    expect_identical(epw_dt$epw, c(epw1, epw2))

    from_epw_df <- shift_sites(data.frame(
        id = c("bj", "tyo"),
        epw = c(epw1, epw2),
        timezone = c(NA_real_, 9.5),
        stringsAsFactors = FALSE
    ))
    expect_identical(names(from_epw_df), c("bj", "tyo"))
    expect_equal(from_epw_df[["bj"]]@metadata$timezone, 8)
    expect_equal(from_epw_df[["tyo"]]@metadata$timezone, 9.5)

    # List, single ShiftSite, existing ShiftSites, and ...
    s1 <- shift_site("s1", lon = 10, lat = 20)
    s2 <- shift_site("s2", lon = 30, lat = 40)
    from_list <- shift_sites(list(s1, s2))
    from_dots <- shift_sites(s1, s2)
    from_single <- shift_sites(s1)
    from_existing <- shift_sites(from_dots)
    from_mixed <- shift_sites(s1, epw2)

    expect_identical(names(from_list), c("s1", "s2"))
    expect_identical(names(from_dots), c("s1", "s2"))
    expect_identical(names(from_single), "s1")
    expect_identical(names(from_existing), c("s1", "s2"))
    expect_identical(length(from_mixed), 2L)
    expect_equal(from_mixed[[2L]]@metadata$timezone, 9)
})

test_that("shift_sites() rejects duplicate IDs, invalid coordinates, and empty inputs", {
    expect_error(
        shift_sites(data.frame(
            id = c("dup", "dup"),
            lon = c(10, 20),
            lat = c(30, 40),
            stringsAsFactors = FALSE
        )),
        "unique|duplicated"
    )
    expect_error(
        shift_sites(
            shift_site("dup", lon = 10, lat = 30),
            shift_site("dup", lon = 20, lat = 40)
        ),
        "unique|duplicated"
    )
    expect_error(
        shift_sites(data.frame(
            id = "bad_lon",
            lon = 361,
            lat = 10,
            stringsAsFactors = FALSE
        )),
        "360"
    )
    expect_error(
        shift_sites(data.frame(
            id = "bad_lat",
            lon = 10,
            lat = -95,
            stringsAsFactors = FALSE
        )),
        "-90"
    )
    expect_error(
        shift_sites(data.frame(
            id = "missing_coord",
            lon = NA_real_,
            lat = 10,
            stringsAsFactors = FALSE
        )),
        "lon"
    )
    expect_error(shift_sites(), "Supply at least one site")
    expect_error(shift_sites(list()), "empty")
    expect_error(shift_sites(character()), "non-empty")
    expect_error(
        shift_sites(data.frame(
            id = character(),
            lon = numeric(),
            lat = numeric()
        )),
        "at least 1"
    )
    expect_error(
        shift_sites(
            shift_site("s1", 10, 20),
            timezone_resolve = "lutz"
        ),
        "Unexpected named argument"
    )
    expect_error(
        shift_sites(list(shift_site("s1", 10, 20), 42L)),
        "ShiftSite"
    )
})

test_that("shift_sites() resolves administrative timezones via lutz without longitude approximation", {
    coords_df <- data.frame(
        id = c("beijing", "mumbai", "new_york", "sydney"),
        lon = c(116.4074, 72.8777, -74.0060, 151.2093),
        lat = c(39.9042, 19.0760, 40.7128, -33.8688),
        stringsAsFactors = FALSE
    )

    # Default "strict" never fabricates missing timezone.
    strict_sites <- shift_sites(coords_df)
    expect_true(all(is.na(data.table::as.data.table(strict_sites)$timezone)))
    expect_null(strict_sites[["beijing"]]@metadata$timezone)

    calls <- list()
    mock_lookup <- function(lat, lon) {
        calls[[length(calls) + 1L]] <<- list(lat = lat, lon = lon)
        if (abs(lat - 39.9042) < 1e-3 && abs(lon - 116.4074) < 1e-3) {
            return("Asia/Shanghai")
        }
        if (abs(lat - 19.0760) < 1e-3 && abs(lon - 72.8777) < 1e-3) {
            return("Asia/Kolkata")
        }
        if (abs(lat - 40.7128) < 1e-3 && abs(lon - (-74.0060)) < 1e-3) {
            return("America/New_York")
        }
        if (abs(lat - (-33.8688)) < 1e-3 && abs(lon - 151.2093) < 1e-3) {
            return("Australia/Sydney")
        }
        NA_character_
    }

    testthat::local_mocked_bindings(shift_spec__lutz_lookup = mock_lookup)

    resolved <- shift_sites(coords_df, timezone_resolver = "lutz")
    dt <- data.table::as.data.table(resolved)
    expect_equal(dt$timezone, c(8, 5.5, -5, 10))
    expect_identical(
        resolved[["beijing"]]@metadata$iana_timezone,
        "Asia/Shanghai"
    )
    expect_identical(resolved[["beijing"]]@metadata$timezone_source, "lutz")
    expect_identical(
        resolved[["mumbai"]]@metadata$iana_timezone,
        "Asia/Kolkata"
    )
    expect_identical(
        resolved[["new_york"]]@metadata$iana_timezone,
        "America/New_York"
    )
    expect_identical(
        resolved[["sydney"]]@metadata$iana_timezone,
        "Australia/Sydney"
    )
    expect_length(calls, 4L)

    # [0, 360] longitude is normalized to [-180, 180] before lutz lookup.
    calls <- list()
    ny_360 <- shift_sites(
        shift_site("ny360", lon = 360 - 74.0060, lat = 40.7128),
        timezone_resolver = "lutz"
    )
    expect_equal(ny_360[["ny360"]]@metadata$timezone, -5)
    expect_equal(calls[[1L]]$lon, -74.0060, tolerance = 1e-6)

    # Explicit and EPW-inherited timezones are preserved without invoking lutz.
    epw_path <- sites_test__epw(
        city = "Beijing",
        lat = 39.8,
        lon = 116.47,
        tz = 8,
        elev = 31.3
    )
    on.exit(unlink(epw_path), add = TRUE)
    calls <- list()
    mixed <- shift_sites(
        shift_site(
            "explicit",
            lon = 116.4,
            lat = 39.9,
            metadata = list(timezone = 7)
        ),
        shift_site(epw_path),
        shift_site("resolve_me", lon = 72.8777, lat = 19.0760),
        timezone_resolver = "lutz"
    )
    expect_length(calls, 1L)
    expect_equal(mixed[["explicit"]]@metadata$timezone, 7)
    expect_null(mixed[["explicit"]]@metadata$timezone_source)
    expect_equal(mixed[[2L]]@metadata$timezone, 8)
    expect_identical(mixed[[2L]]@metadata$metadata_source, "epw")
    expect_equal(mixed[["resolve_me"]]@metadata$timezone, 5.5)
    expect_identical(mixed[["resolve_me"]]@metadata$timezone_source, "lutz")

    # Open-ocean NA coordinate aborts with actionable message.
    expect_error(
        shift_sites(
            shift_site("ocean", lon = -30, lat = 0),
            timezone_resolver = "lutz"
        ),
        "Supply .*timezone.* explicitly"
    )
})

test_that("shift_spec__lutz_lookup() aborts clearly when lutz is not installed and falls back to fast without sf", {
    testthat::local_mocked_bindings(
        is_installed = function(pkg, ...) FALSE,
        .package = "rlang"
    )
    expect_error(
        shift_sites(
            shift_site("bj", lon = 116.4074, lat = 39.9042),
            timezone_resolver = "lutz"
        ),
        "Install the optional .*lutz.* package or supply .*timezone.* explicitly"
    )

    seen_methods <- character()
    seen_warns <- list()
    fake_lutz <- function(lat, lon, method = "fast", warn = TRUE) {
        seen_methods <<- c(seen_methods, method)
        seen_warns <<- c(seen_warns, list(warn))
        "Asia/Shanghai"
    }

    # Without sf installed, lutz uses method = "fast" with warn = FALSE.
    if (rlang::is_installed("lutz")) {
        testthat::local_mocked_bindings(
            is_installed = function(pkg, ...) identical(pkg, "lutz"),
            .package = "rlang"
        )
        testthat::local_mocked_bindings(
            tz_lookup_coords = fake_lutz,
            .package = "lutz"
        )
        expect_identical(
            shift_spec__lutz_lookup(lat = 39.9042, lon = 116.4074),
            "Asia/Shanghai"
        )
        expect_identical(seen_methods, "fast")
        expect_identical(seen_warns[[1L]], FALSE)

        # With sf installed, lutz uses method = "accurate".
        testthat::local_mocked_bindings(
            is_installed = function(pkg, ...) pkg %in% c("lutz", "sf"),
            .package = "rlang"
        )
        expect_identical(
            shift_spec__lutz_lookup(lat = 39.9042, lon = 116.4074),
            "Asia/Shanghai"
        )
        expect_identical(seen_methods, c("fast", "accurate"))
    }
})

test_that("shift_spec__resolve_timezone_lutz() rejects open-ocean longitude-band and UTC/GMT timezones", {
    rejected_tzs <- c(
        "Etc/GMT+2",
        "Etc/GMT-8",
        "Etc/GMT",
        "Etc/UTC",
        "UTC",
        "GMT"
    )
    for (tz_name in rejected_tzs) {
        testthat::local_mocked_bindings(
            shift_spec__lutz_lookup = function(lat, lon) tz_name
        )
        expect_error(
            shift_sites(
                shift_site("ocean_site", lon = -30, lat = 0),
                timezone_resolver = "lutz"
            ),
            "supply .*timezone.* explicitly"
        )
    }

    # Verify live lutz lookup also rejects an open-ocean Atlantic coordinate.
    if (rlang::is_installed("lutz")) {
        expect_error(
            shift_sites(
                shift_site("mid_atlantic", lon = -30, lat = 0),
                timezone_resolver = "lutz"
            ),
            "supply .*timezone.* explicitly"
        )
    }
})

test_that("ShiftSites print() renders bounded semantic tables and returns invisibly", {
    withr::local_options(cli.num_colors = 1L)
    df <- data.frame(
        id = sprintf("site_%02d", 1:12),
        label = sprintf("City %02d", 1:12),
        lon = seq(100, 111),
        lat = seq(20, 31),
        timezone = rep(8, 12L),
        elevation = seq(10, 120, by = 10),
        stringsAsFactors = FALSE
    )
    sites <- shift_sites(df)

    vis <- NULL
    msg <- capture.output(
        vis <- withVisible(print(sites, width = 72L, n = 3L)),
        type = "message"
    )
    expect_false(vis$visible)
    expect_identical(vis$value, sites)
    plain <- paste(cli::ansi_strip(msg), collapse = "\n")
    expect_match(plain, "EPW Sites", fixed = TRUE)
    expect_match(plain, "Sites: 12", fixed = TRUE)
    expect_match(plain, "With timezone: 12/12", fixed = TRUE)
    expect_match(plain, "9 more rows", fixed = TRUE)
    expect_lte(max(cli::ansi_nchar(cli::ansi_strip(msg), type = "width")), 72L)

    epw_dir <- tempfile("sites-print-")
    dir.create(epw_dir, recursive = TRUE)
    on.exit(unlink(epw_dir, recursive = TRUE), add = TRUE)
    epw_path <- sites_test__epw(
        city = "VerboseCity",
        tz = 8,
        elev = 25,
        file = file.path(epw_dir, "city.epw")
    )
    epw_sites <- shift_sites(epw_path)
    compact_msg <- paste(
        cli::ansi_strip(capture.output(
            print(epw_sites, width = 120L, n = Inf),
            type = "message"
        )),
        collapse = "\n"
    )
    verbose_msg <- paste(
        cli::ansi_strip(capture.output(
            print(epw_sites, width = 200L, verbose = TRUE),
            type = "message"
        )),
        collapse = "\n"
    )
    expect_match(compact_msg, "With EPW: 1/1", fixed = TRUE)
    expect_match(compact_msg, "city.epw", fixed = TRUE)
    expect_no_match(compact_msg, substr(epw_path, 1L, 12L), fixed = TRUE)
    expect_match(verbose_msg, substr(epw_path, 1L, 12L), fixed = TRUE)
})

test_that("shift_batch__sites() and shift_epw_future() accept ShiftSites collections", {
    epw1 <- sites_test__epw(
        city = "South",
        lat = 1.37,
        lon = 103.98,
        tz = 8,
        elev = 15
    )
    epw2 <- sites_test__epw(
        city = "North",
        lat = 39.8,
        lon = 116.47,
        tz = 8,
        elev = 31.3
    )
    on.exit(unlink(c(epw1, epw2)), add = TRUE)

    s1 <- shift_site("South", epw = epw1)
    s2 <- shift_site("North", epw = epw2)
    sites_obj <- shift_sites(s1, s2)

    norm <- shift_spec__normalize_sites(sites_obj)
    expect_type(norm, "list")
    expect_length(norm, 2L)
    expect_error(
        shift_spec__normalize_sites(
            shift_sites(shift_site("no_epw", 10, 20)),
            require_epw = TRUE
        ),
        "needs a baseline EPW"
    )

    dt_from_obj <- shift_batch__sites(sites_obj)
    dt_from_list <- shift_batch__sites(list(s1, s2))
    expect_identical(dt_from_obj$site_id, dt_from_list$site_id)
    expect_identical(dt_from_obj$checksum, dt_from_list$checksum)

    store <- tempfile("shift-sites-batch-store-")
    out_dir <- tempfile("shift-sites-batch-out-")
    on.exit(unlink(c(store, out_dir), recursive = TRUE), add = TRUE)

    batch_obj <- shift_epw_future(
        sites = sites_obj,
        climate = shift_cmip6(
            "EC-Earth3",
            "ssp585",
            member = "r1i1p1f1",
            grid = "gr"
        ),
        periods = list(`2060s` = 2060L),
        transform = monthly_transform("epwshiftr"),
        dir = out_dir,
        store = store,
        control = shift_control(strict = FALSE, dry_run = TRUE)
    )
    batch_list <- shift_epw_future(
        sites = list(s1, s2),
        climate = shift_cmip6(
            "EC-Earth3",
            "ssp585",
            member = "r1i1p1f1",
            grid = "gr"
        ),
        periods = list(`2060s` = 2060L),
        transform = monthly_transform("epwshiftr"),
        dir = out_dir,
        store = store,
        control = shift_control(strict = FALSE, dry_run = TRUE)
    )
    expect_true(S7::S7_inherits(batch_obj, ShiftBatch))
    expect_identical(batch_obj@ids$batch_id, batch_list@ids$batch_id)
    expect_setequal(batch_obj@meta$manifest$site_id, c("North", "South"))
})

test_that("shift_spec__sites_from_table() handles integerish wmo_number and NULL/empty list-column cells", {
    tbl <- data.frame(
        id = c("gz", "sg"),
        lon = c(113.3, 103.8),
        lat = c(23.1, 1.35),
        wmo_number = c(592870, 486980L),
        stringsAsFactors = FALSE
    )
    tbl$timezone <- list(8, NULL)
    tbl$elevation <- list(41, numeric(0))
    tbl$country <- list("China", character(0))

    sites <- shift_sites(tbl)
    expect_identical(sites@sites[[1L]]@metadata$wmo_number, "592870")
    expect_identical(sites@sites[[2L]]@metadata$wmo_number, "486980")
    expect_equal(sites@sites[[1L]]@metadata$timezone, 8)
    expect_null(sites@sites[[2L]]@metadata$timezone)
    expect_equal(sites@sites[[1L]]@metadata$elevation, 41)
    expect_null(sites@sites[[2L]]@metadata$elevation)
    expect_identical(sites@sites[[1L]]@metadata$country, "China")
    expect_null(sites@sites[[2L]]@metadata$country)

    bad_tbl <- data.frame(
        id = "x",
        lon = 10,
        lat = 20,
        stringsAsFactors = FALSE
    )
    bad_tbl$timezone <- list(c(8, 9))
    expect_error(shift_sites(bad_tbl), "scalar values")
})

test_that("S7 external-generic registrations leave no non-function placeholders in epwshiftr namespace", {
    ns <- asNamespace("epwshiftr")
    external_generics <- c(
        "[",
        "[[",
        "length",
        "names",
        "print",
        "format",
        "summary",
        "as.character",
        "as.POSIXct",
        "as.list",
        "convert"
    )
    for (nm in external_generics) {
        expect_false(
            exists(nm, envir = ns, inherits = FALSE),
            info = sprintf(
                "S7_on_build() must strip temporary placeholder `%s` from epwshiftr namespace.",
                nm
            )
        )
        obj <- get(nm, envir = ns, inherits = TRUE)
        expect_true(
            is.function(obj),
            info = sprintf(
                "Namespace lookup for external generic `%s` must resolve to a function, not %s.",
                nm,
                paste(class(obj), collapse = "/")
            )
        )
    }
    expect_identical(
        do.call("[", list(1:3, 2L), envir = ns),
        2L
    )
    # Verify S7 dispatch for ShiftSites base methods remains intact.
    sites <- shift_sites(
        shift_site("A", 113.3, 23.1),
        shift_site("B", 103.8, 1.35)
    )
    expect_identical(length(sites), 2L)
    expect_identical(names(sites), c("A", "B"))
    expect_identical(names(sites["B"]), "B")
    expect_identical(sites[["A"]]@id, "A")
})

# vim: fdm=marker :
