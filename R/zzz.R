# nocov start
# reference: https://github.com/Rdatatable/data.table/blob/master/R/onLoad.R
# .onLoad {{{
.onLoad <- function(libname, pkgname) {
    S7::methods_register()
    registerS3method(
        "as.data.table",
        "epwshiftr::ShiftStage",
        shift_inspect__stage_as_data_table,
        envir = asNamespace("data.table")
    )
    registerS3method(
        "as.data.table",
        "epwshiftr::ShiftSite",
        shift_inspect__site_as_data_table,
        envir = asNamespace("data.table")
    )
    registerS3method(
        "as.data.table",
        "epwshiftr::ShiftSites",
        shift_inspect__sites_as_data_table,
        envir = asNamespace("data.table")
    )
    # Register base primitive methods on ShiftSites directly in base so S7
    # never creates non-function `[` / `[[` / `length` / `names` bindings
    # inside the epwshiftr namespace.
    registerS3method(
        "length",
        "epwshiftr::ShiftSites",
        shift_sites__length,
        envir = asNamespace("base")
    )
    registerS3method(
        "names",
        "epwshiftr::ShiftSites",
        shift_sites__names,
        envir = asNamespace("base")
    )
    registerS3method(
        "[",
        "epwshiftr::ShiftSites",
        shift_sites__subset,
        envir = asNamespace("base")
    )
    registerS3method(
        "[[",
        "epwshiftr::ShiftSites",
        shift_sites__extract,
        envir = asNamespace("base")
    )
    # S7 refreshes the package method table during load. Re-register the
    # dependency-free byte vector methods afterwards so base format()/print()
    # keep the established human-readable EsgResult size contract.
    registerS3method(
        "format",
        "epwshiftr_bytes",
        format.epwshiftr_bytes,
        envir = asNamespace("base")
    )
    registerS3method(
        "print",
        "epwshiftr_bytes",
        print.epwshiftr_bytes,
        envir = asNamespace("base")
    )
    cache__configure(pkgname)
    # Installed workers load their namespace; never retain an installation staging path.
    DOWNLOADER_RUNTIME$source <- NULL
    DOWNLOADER_RUNTIME$offline <- cache__offline
    # Host logging policy is read lazily for each message.
    DOWNLOADER_RUNTIME$verbose <- function() {
        getOption("epwshiftr.verbose", FALSE)
    }
    DOWNLOADER_RUNTIME$sync_store <- store__sync_download_job
    # Register standalone scientific and reusable pipeline components at load
    # time so downstream pipelines can resolve them without constructing a
    # complete EPW recipe.
    bias__register_linear_scaling_component()
    bias__register_delta_change_component()
    qm__register_component()
    qdm__register_component()
    kqdm__register_component()
    sdm__register_component()
    cdft__register_component()
    edcdf__register_component()
    isimip__register_component()
    temporal__register_linear_component()
    solar__register_component()
    weather_interp__register_component()
    hourly_calendar__register_component()
    sequence__register_direct_model_component()
    hourmap__register_component()
    direct_epw__register_component()
    sequence__register_epw_output_component()
    daily__register_temperature_components()
    btws__register_hourly_component()
    daily_adjustment__register_components()
    hourly_kqdm__register_components()

    # set package options
    .opts <- list(
        "epwshiftr.verbose" = FALSE,
        "epwshiftr.progress" = interactive(),
        "epwshiftr.threshold_alpha" = 3,
        # TRUE = normal caching, FALSE = no caching, "offline" = cache-only (no network)
        "epwshiftr.cache" = TRUE,
        "epwshiftr.dir_store" = store_normalize_path(tools::R_user_dir(
            "epwshiftr",
            "data"
        )),
        "epwshiftr.dir_cache" = store_normalize_path(tools::R_user_dir(
            "epwshiftr",
            "cache"
        ))
    )
    missing <- setdiff(names(.opts), names(options()))
    if (length(missing)) {
        do.call(options, .opts[missing])
    }

    invisible()
}
# }}}
# nocov end

# vim: fdm=marker :
