#' epwshiftr: Create future EnergyPlus Weather files using CMIP6 data
#'
#' Query, download climate change projection data from the [CMIP6 (Coupled Model
#' Intercomparison Project Phase 6) project](https://pcmdi.llnl.gov/CMIP6/) in
#' the [ESGF (Earth System Grid Federation) platform](https://esgf.llnl.gov),
#' and create future [EnergyPlus](https://energyplus.net) Weather (EPW) files
#' adjusted from climate changes using data from Global Climate Models (GCM).
#'
#' @section Package options:
#'
#' All package options use a uniform `epwshiftr.<domain>.<key>` naming scheme:
#'
#' * `epwshiftr.dir.store`: The persistent store directory for query snapshots,
#'   dictionaries, source mirrors, downloads, extraction results, outputs, and
#'   the store manifest. If not set, [tools::R_user_dir()] with type `"data"`
#'   will be used.
#' * `epwshiftr.dir.cache`: The directory for disposable cache entries. Deleting
#'   this directory can require re-fetching or re-parsing data, but should not
#'   invalidate a persistent store.
#' * `epwshiftr.cache.mode`: Controls caching behavior. `TRUE` enables normal
#'   caching (default), `FALSE` disables caching entirely, and `"offline"`
#'   enables offline mode where only cached data is used and no network
#'   requests are made. Default: `TRUE`.
#' * `epwshiftr.cache.max_size`: Disposable cache capacity in bytes, default 1 GiB.
#' * `epwshiftr.cache.max_age`: Disposable cache lifetime in seconds, default 1800.
#' * `epwshiftr.cache.max_n`: Maximum cache entries, default `Inf`.
#'   Cache limits are applied when the session's cache is first initialized.
#' * `epwshiftr.ui.verbose`: If `TRUE`, more detailed messages will be printed.
#'   Default: `FALSE`.
#' * `epwshiftr.ui.progress`: If `TRUE`, progress bars are shown for long-running
#'   operations that support them. Default: [base::interactive()].
#' * `epwshiftr.ui.height`: Optional terminal display height; unset by default.
#' * `epwshiftr.execution.workers`: Default maximum concurrent remote source
#'   workers, default `4`. Set to `1` for serial reads across all remote
#'   sources. Single-task and batch workflows share this ceiling.
#' * `epwshiftr.query.timeout`: Catalog request timeout in seconds, default 300.
#' * `epwshiftr.query.connect_timeout`: Catalog connection timeout in seconds,
#'   default 30.
#' * `epwshiftr.cmip6.workers`: Optional CMIP6/ESGF remote worker override,
#'   default `NULL` (inheriting `epwshiftr.execution.workers`).
#' * `epwshiftr.cmip6.node_workers`: Optional maximum concurrent OPeNDAP
#'   readers per ESGF data node for [shift_extract()] with [shift_cmip6()].
#'   Default `NULL` (resolving to `min(workers, 4L)`).
#' * `epwshiftr.cmip6.replica_cooldown`: Seconds (`0` to `3600`) to cool down
#'   a failed OPeNDAP endpoint or data node during remote [shift_extract()]
#'   with [shift_cmip6()]. Default `60`; set to `0` to disable cooldown (all
#'   endpoints stay eligible for immediate retry across rounds without deferral
#'   or early absence bypass). When `> 0` under `acquisition = "auto"`, sources
#'   whose compatible OPeNDAP replicas are merely cooling on transient failures
#'   remain deferred for OPeNDAP retry until the retry budget is exhausted,
#'   whereas endpoints whose error explicitly indicates a missing resource (e.g.,
#'   HTTP `404`/`410` or `"file not found"`) or whose retry budget is exhausted
#'   fall back to `HTTPServer`.
#' * `epwshiftr.cmip6.timeout`: Inactivity timeout in seconds (`>= 0.1`) for
#'   remote [shift_extract()] with [shift_cmip6()]. Default `180`. During
#'   OPeNDAP reads, the timer resets whenever a subset block is saved; HTTP
#'   fallback downloads enforce a minimum integer timeout of `30` seconds via
#'   `ceiling()`.
#' * `epwshiftr.reanalysis.workers`: Optional ERA5/reanalysis remote worker
#'   override, default `NULL` (resolving to
#'   `min(getOption("epwshiftr.execution.workers", 4L), 3L)` to respect
#'   Copernicus CDS per-account queue limits). Set to `1` for serial reanalysis
#'   downloads.
#' * `epwshiftr.morph.threshold_alpha`: Threshold of the absolute value for
#'   alpha, i.e. monthly-mean fractional change, when performing morphing
#'   operations. Default: `3`. If the morphing methods are set `"stretch"` or
#'   `"combined"`, and the absolute alpha exceeds the threshold value, warnings
#'   are issued and the morphing method falls back to `"shift"` to avoid
#'   unrealistic morphed values.
#'
#' Execution settings are captured when a workflow attempt starts and forwarded
#' to detached processes and source workers. They do not change scientific plan
#' identities. Development and test dependency substitutions are not options.
#'
#'
#' @include utils.R
#' @author Hongyuan Jia
## usethis namespace: start
#' @importFrom collapse %iin% %!iin%
#' @importFrom data.table :=
#' @importFrom data.table data.table
#' @importFrom mirai daemons mirai
# Required because R6::R6Class() is evaluated at package build/load time rather than inside runtime function bodies
#' @importFrom R6 R6Class
# Required at runtime by cli::cli_abort() / cli::cli_warn() / cli::cli_inform() (cli only Suggests rlang)
#' @importFrom rlang abort
#' @importFrom utils flush.console head menu tail
#' @importFrom S7 convert
#' @rawNamespace if (getRversion() < "4.3.0") importFrom("S7", "@")
## usethis namespace: end
"_PACKAGE"

# package internal environment
this <- new.env(parent = emptyenv())
this$dicts <- new.env(parent = emptyenv())
this$data_max_limit <- 10000L

# vim: fdm=marker :
