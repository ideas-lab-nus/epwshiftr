# epwshiftr (development version)

## Breaking changes

* Replaced the legacy `data.table`-oriented workflow (`init_cmip6_index()`,
  `summary_database()`, `match_coord()`, `extract_data()`, `morphing_epw()`,
  `future_epw()`, `EsgfQuery`, `esgf_query()`, and related helpers) with a
  store-native, manifest-backed architecture built on `duckdb`, `mirai`,
  `S7 (>= 1.0.0)`, and `collapse`. The public API is organized into pure
  `snake_case` function families (`shift_*()`, `esg_*()`,
  `weather_transforms()` / `monthly_transform()` / `daily_transform()` /
  `hourly_transform()`, `climate_aggregate()`, `epw_aggregate()`, and
  `epwshiftr_cli*()`), with no
  exported R6 or S7 class constructors; low-level store operations
  (`read_subset()`, `subset_status()`, `import_subsets()`, `resume_subset()`,
  `downloader()`) are methods on stores returned by `esg_store()`. Users who
  require `v0.1.4` behavior can install `v0.1.4` or use the `legacy` branch on
  GitHub. See the legacy migration vignette for a step-by-step mapping (#103,
  #107, #110, #334, #338, #341).

* Removed the `eplusr`, `psychrolib`, `units`, `fst`, `future.apply`,
  `progressr`, `pingr`, `PCICt`, and `rappdirs` runtime dependencies. EPW files
  are now parsed and written directly (objects inheriting from `Epw` remain
  accepted via a dependency-free conversion), ASHRAE saturation-pressure and
  dew-point equations are implemented internally, and climate unit conversions
  use explicit supported unit pairs (#110, #126, #335).

* Updated the canonical Belcher monthly morphing implementation
  (`monthly_transform("original_morphing")`) to apply the published combined
  mean-and-diurnal-range temperature transformation using historical and future
  `tas`, `tasmax`, and `tasmin`, and added CMIP6 precipitation (`pr`) support.
  Outputs that previously used mean-only temperature shifts will change (#122,
  #126).

* Replaced the grid-extraction `nearest` count option with explicit spatial
  extraction methods: `"nearest"`, `"idw"`, `"bilinear"`, and `"mean"` (#123).

* Standardized all package options to a uniform `epwshiftr.<domain>.<key>`
  hierarchy, migrating `v0.1.4` options (`epwshiftr.dir`, `epwshiftr.verbose`,
  `epwshiftr.threshold_alpha`) to `epwshiftr.dir.store` / `epwshiftr.dir.cache`,
  `epwshiftr.ui.verbose`, and `epwshiftr.morph.threshold_alpha`, alongside
  `epwshiftr.cache.*`, `epwshiftr.ui.*`, `epwshiftr.execution.workers`,
  `epwshiftr.query.*`, `epwshiftr.cmip6.*`, and `epwshiftr.reanalysis.workers`.
  See the legacy migration vignette for the complete option mapping (#355).

## New features

### High-level & staged future EPW workflows

* Added `shift_epw_future()` with `shift_site()`, `shift_sites()`,
  `shift_cmip6()`, `shift_reference()`, `shift_control()`, and `shift_ui()` for
  reproducible multi-site, multi-model, and multi-method future EPW generation.
  `shift_site()` automatically inherits `timezone`, `elevation`, `state`,
  `country`, and `wmo_number` from local EPW `LOCATION` headers while preserving
  caller `metadata` overrides, and `shift_sites()` builds validated multi-city
  collections from tables, local EPW paths, or `shift_site()` objects with
  optional administrative timezone lookup (`timezone_resolver = "lutz"`).
  Identical workflow calls automatically detect and reuse persisted selections,
  extractions, stored 2x2 `subset_blocks` neighborhoods (including
  coordinate-matched reuse across renamed sites), and EPW outputs unless
  `shift_control(refresh = TRUE)` is requested. Passing `aggregate =
  epw_aggregate(...)` chains multi-year EPW synthesis automatically after
  foreground completion and exposes the persisted aggregated manifest via
  `shift_outputs(batch, aggregated = TRUE)` (#254, #271, #273, #338, #339,
  #340, #341, #353).

* Added composable standalone stages—`shift_request()`, `shift_collect()`,
  `shift_download()`, `shift_extract()`, `shift_morph()`, and `shift_write()`—
  that carry persisted run and step lineage automatically and accept piped
  `ShiftRun` handles. `shift_extract()` supports both catalog-backed extraction
  and direct independent multi-city CMIP6 acquisition from `shift_cmip6()`
  (accepting named ESGF index-node aliases such as `"ORNL"` and `"DKRZ"` as
  well as full URLs, defaulting to an `"ORNL"`-first failover order with local
  time filtering of multi-file CMIP6 catalogs and distinct index-node transport
  vs JSON parse diagnostics) without requiring baseline EPWs, including separate historical and scenario
  year ranges (`years = list(historical = ..., future = ...)`), `transform`- or
  `variables`-driven selection, `acquisition = c("opendap", "auto", "http")`
  (OPeNDAP multi-replica failover with optional per-file HTTP fallback into the
  unified 2x2 native grid `subset_blocks` store—when
  `epwshiftr.cmip6.replica_cooldown > 0`, deferring transiently cooling OPeNDAP
  replicas for OPeNDAP retry under `"auto"` while falling back immediately when
  errors explicitly indicate a missing resource or the retry budget is
  exhausted, and exposing per-source `status`, `acquisition_method`, `gap_kind`,
  and `retry_after` via `shift_inspect(..., "coverage")` and
  `subset_status(..., "coverage")`—configurable via `epwshiftr.cmip6.workers`,
  `epwshiftr.cmip6.node_workers`, `epwshiftr.cmip6.replica_cooldown`, and
  `epwshiftr.cmip6.timeout`), strict frequency matching with no silent
  cross-frequency resampling, and direct spatial resampling (`"nearest"`,
  `"bilinear"`, `"idw"`, `"mean"`) into `shift_morph()` and `shift_epw_future()`
  with zero duplicate remote calls (#107, #126, #334, #340, #352, #354, #355,
  #358, #364).

* Added detached background execution, live terminal dashboards (with compacted
  `<tempdir>` output paths in batch snapshots, worker-exit synchronization in
  `shift_watch()`, and transient read-only DuckDB lock retries), and durable
  cross-session inspection and recovery via `shift_run()`, `shift_id()`,
  `shift_get()`, `shift_watch()`, `shift_resume()`, `shift_cancel()`,
  `shift_status()`, `shift_inspect()`, `shift_outputs()`, `shift_data()`
  (supporting raw 2x2 native neighborhoods as well as `"nearest"`, `"bilinear"`,
  `"idw"`, and `"mean"` point resampling), `shift_history()`, and
  `shift_summary()` (returning compact `shift_table` views with `<tempdir>`
  path compaction that prioritize QA, `mean_*` weather-summary, and non-empty
  fields with word-wrapped footers, `as.data.table()` unwrap, and
  `print(..., all = TRUE)` support), alongside `shift_check()` (#255, #288,
  #334, #338, #340, #362, #363, #364, #366).

* Added write-time EPW readback verification, lightweight timeline/abnormal-value/
  physical-plausibility QA auditing, and deterministic, path-independent
  `product_id` identifiers across future and multi-year aggregated EPWs.
  `shift_outputs()` and `shift_epw_aggregate()` expose `product_id`, file
  checksums (`sha256`, `baseline_epw_sha256`), `file_size`, `package_version`,
  `config_hash`, and persisted QA summaries (`qa_status`, `readback_verified`,
  `qa_warning_count`, `qa_abnormal_replaced`, `qa_physical_issues`, `qa_json`),
  and `shift_check()` validates file existence, readback verification, and QA
  diagnostics across `ShiftOutputs`, `ShiftRun`, and `ShiftBatch` (including
  aggregated EPWs) (#344, #350).

* Added `shift_prune()` and the matching `epwshiftr shift prune` CLI command
  (defaulting to `dry_run = TRUE`, with `--apply`, `--run`, `--batch`,
  `--scope`, `--older-than`, and `--no-compact`) to safely reclaim stale or
  redundant artifacts across default scopes (`"shared_acquisitions"`,
  `"morph_parquet"`, `"exported_outputs"`, `"tmp"`, `"orphan_records"`) and
  opt-in scopes (`"morph_process"`, `"untracked_files"`, `"extracts"`), with
  optional DuckDB compaction, non-mutating active-run/batch/downloader
  protection, canonical root checks, and symlink-safe accounting. Combined
  with `shift_control(internal_outputs = FALSE)` (default), future EPW
  runs now publish verified external EPWs directly without duplicating internal
  copies and automatically reclaim intermediate morph Parquet files once
  deliveries verify intact (#360, #363).

* Added standard JSON Schema (Draft 2020-12) reproducible workflow
  specifications (`Spec`) and execution provenance locks (`Lock`) spanning all
  five native pipelines (`future_epw`, `extract_cmip6`, `extract_era5`,
  `reanalysis_epw`, and `aggregate_epw`)—exported on demand via `shift_spec()`
  and `shift_lock()`, optionally emitted automatically on terminal completion
  (foreground, resumed, and background runs) via `shift_control(write_lock =
  TRUE)`, and checked offline via `shift_verify()` (accepting `dir` or `store`
  for store-relative extraction locks saved outside the store root, with
  console-width-responsive, segment-preserving `product_id` display). Locks bind `spec_sha256`,
  software environment versions, baseline EPW metadata and SHA-256 digests,
  CMIP6 climate file identities separated from file replica candidates, 2x2
  spatial neighborhoods with native CF calendars, ERA5 provenance and raw asset
  hashes, expanded transform/aggregation settings, deterministic `product_id`
  identifiers, per-member exported paths, >2 GiB file sizes, and distinct
  acquisition vs. research-usability statuses without serializing credentials
  or mandatory absolute paths (#345, #356, #357, #369, #370).

* Added `shift_replay()` supporting `"strict"`, `"upgrade"`, and `"verify"`
  reproduction modes across all five native pipelines, with cross-machine
  baseline and input path rebinding (`baselines`, `inputs`), cross-node CMIP6
  replica failover preserving pinned `version`/`tracking_id`/checksum and
  OPeNDAP 2x2 boundaries, fail-fast diagnostics on baseline mismatches (with
  compacted `<tempdir>` paths) or retracted climate files, 3-tier output drift
  classification (`"bit_exact"`, `"numerically_equivalent"`,
  `"materially_drifted"`) under configurable per-field physical tolerances,
  evidence-only `drift_causes` attribution, structural drift explanations (such
  as missing-sentinel or timeline mismatches) in replay details, and chained
  provenance locks via `parent_lock_sha256`. Added matching CLI support for
  Draft 2020-12 declarative `Spec` workflow configuration (`epwshiftr shift
  config example|validate` and `epwshiftr shift run --config`) alongside
  `epwshiftr shift spec`, `shift lock`, `shift verify`, and `shift replay`
  subcommands with compacted local display paths and compact `product_id`
  tables, documented in the `reproducible-workflows` article (#346, #350, #369).

* Added `shift_cmip6_avail()` to discover CMIP6 model/member/grid availability
  across scenarios and optional historical experiments by variable set or by
  transform specification without downloading NetCDF payloads (defaulting
  `index_nodes` to `"ORNL"` like `shift_cmip6()`'s primary node) (#133, #242,
  #269, #364).

### ERA5 reference weather & reanalysis EPW workflows

* Added `shift_era5()`, `shift_extract(shift_era5(...))`, and
  `shift_epw_reanalysis()` to acquire, validate, and convert ERA5 reanalysis
  data into annual reference EPW files without a baseline EPW, backed by an
  incrementally extensible `<store>/reanalysis/` store (DuckDB metadata,
  content-addressed raw NetCDF assets, and normalized hourly UTC Parquet
  partitions) shared across `shift_extract()`, `shift_epw_reanalysis()`, and
  `shift_epw_future(..., calibration = shift_era5(...))` with zero duplicate
  downloads. Supports both CDS and ERA5 ARCO sources (with the ARCO time-series
  fast path enabled by default for `extraction_method = "nearest"`), bounded
  `mirai` remote retrieval concurrency (`options(epwshiftr.execution.workers)`,
  `epwshiftr.cmip6.workers`, and `epwshiftr.reanalysis.workers` defaulting to
  `min(epwshiftr.execution.workers, 3L)` with single-writer store commits, request
  deduplication, and file-local ambiguous-submission state tracking), per-slice
  partial-failure recovery with fail-fast auth/licence checks and resumable
  `"partial"`/`"failed"` status tracking, diffuse shortwave radiation and total cloud cover, cached static
  ERA5 `geopotential` (`z / 9.80665`) elevation fallback, default
  `precipitation = "total_water_equivalent"` (with `"missing"` available to
  leave EPW liquid precipitation unset), fractional fixed UTC offsets (with
  solar-projection-weighted shortwave splitting and audited float32 packing
  tolerances recorded in `receipt.json`, with matching bounded packing
  tolerances applied in the hourly ERA5 CF calibration adapter),
  multi-site/multi-year requests, transient CDS download-stream retries,
  `shift_table` output printing, and durable resumable downloads (#283, #319,
  #334, #335, #339, #349, #353, #359, #366).

* Added `epw_aggregate()` and `shift_epw_aggregate()` to synthesize 8760-hour
  EPW files from multi-year annual EPWs using ISO 15927-4 (`"tmy"`), Sandia /
  Wilcox & Marion 2008 (`"tmy3"`), Extreme Meteorological Year (`"xmy"`, across
  whole years or stitched months for cooling/heating degree-hours, mean/peak
  dry-bulb, or solar radiation), quantile-based intact real-year selection
  (`"select_year"`), or user-supplied functions (`"custom"` with explicit `id`,
  supporting 12-row month selection or 8760-row hourly weather), with smooth
  cosine month-boundary blending (disabled by default for intact-year methods),
  mandatory ASHRAE physical closure with full per-field clamp auditing in
  receipts, recalculated EPW headers, and content-addressed receipt caching
  (#339, #341, #353).

### Weather generation methods & physical closure

* Added a typed, inspectable transform catalog (`weather_transforms()`,
  including `min_period_years` preflight metadata enforced before remote
  discovery) with scale-specific constructors (#145, #246, #250, #341):
  - `monthly_transform()`: production `"epwshiftr"` (enhanced monthly morphing
    with guarded combined temperature morphing, cyclic month-boundary
    smoothing, specific-humidity state path, integrated solar/RBL/Perez
    radiation, optional `snd` scaling, optional `precipitation = "off"`, and
    recalculated EPW headers) and `"original_morphing"` (Belcher et al.), plus
    experimental `"bws_btws"` (Eames et al. 2024) (#126, #252, #261).
  - `daily_transform()`: experimental `"epwshiftr"` (calendar-neutral circular
    daily morphing with `"power"` or `"btws"` hourly temperature
    reconstruction, defaulting to `variables = "all"` to project all EPW
    meteorological variables—dry-bulb temperature, `huss`/`hurs` humidity with
    ASHRAE thermodynamic closure, `psl`/`ps` atmospheric pressure, sky longwave
    `rlds`, shortwave `rsds` with RBL 2010/preserve diffuse splitting and Perez
    1990/preserve illuminance, wind `sfcWind`, total/opaque sky cover `clt`, and
    optional liquid precipitation `pr` via `precipitation = c("required",
    "off")`—plus `variables = "temperature"` for lightweight temperature-only
    projection), `"sobie_curry"` (preferring published daily `(huss, ps)` inputs
    while also supporting native daily `hurs` paired with `ps` or `psl`),
    `"ek"`, `"qm_morphing"` (Arima et al.),
    and eight native R daily bias-adjustment methods (`"linear_scaling"`,
    `"delta_change"`, `"qm"`, `"qdm"`, `"sdm"`, `"cdf_t"`, `"edcdfm"`, and
    `"isimip3basd"`) supporting both representative-year (`output =
    "representative_year"`) and year-by-year multi-year (`output =
    "multi_year"`, preserving day-to-day sequence and event persistence across
    360-, 365-, and 366-day CF calendars) EPW generation (#137–#177, #341,
    #342, #351).
  - `hourly_transform()`: experimental `"kernel_qdm"` supporting three- and
    six-hourly point-state, solar-radiation, and longwave temporal
    interpolation, optional daily `tasmin`/`tasmax` anchors, explicit
    kernel-density boundary support (`support_policy = c("lower_reflection",
    "bounded_reflection", "unbounded")`, defaulting to Silverman non-negative
    reflection for bounded variables such as diurnal solar radiation with
    nighttime zeros while preserving `"unbounded"` strict zero-denominator
    rejection and per-month reflection diagnostics), native CF-calendar
    mapping, and year-addressable multi-year EPW outputs (#181–#199, #238–#244,
    #350).

* Added `climate_aggregate()` to configure signal-level multi-year climatology
  aggregation across monthly and daily transforms using `"mean"` (default,
  bit-for-bit parity), `"median"`, `"quantile"`, `"trimmed_mean"`,
  `"weighted_mean"` (`"linear_trend"` or explicit named year weights), or
  `"custom"` (with mandatory explicit `id` and function-hash cache isolation),
  including automatic `tasmin <= tas <= tasmax` ordering repair with diagnostic
  warnings (#341).

* Added a shared EPW physical-closure layer and calculation-only missing-code
  view across all built-in methods so missing, out-of-range, and special EPW
  values are handled consistently and restored to canonical EPW codes on write
  (#87, #199).

* Built a store-native resumable morphing engine and internal backend registry
  powering `shift_morph()` and `shift_write()` (#105, #111, #115, #290).

### Store, ESGF query, OPeNDAP & downloader infrastructure

* Added `esg_store()` (`esg_store_dir()`, `esg_store_reset()`), a DuckDB-backed
  persistent store (schema `3.0.0`, tracking artifact `storage_state` and
  `pruned_at` lifecycles) managing query snapshots, dictionaries, file catalogs,
  downloads, consolidated single-file ZSTD Parquet extractions
  (`part-<plan_id>.parquet`), unified root-store batch coordination under
  `batches/<batch_id>/` without per-child DuckDB databases, and EPW outputs,
  with multi-site planning (`plan_regions()`, `plan_sources()`), direct
  validated-Parquet payload verification on ERA5 extract reuse, and cross-store
  artifact/plan exchange with zero-copy import receipts (#103, #316, #318, #338,
  #360).

* Reworked ESGF discovery and dictionaries around `esg_query()`, typed ESGF
  result objects (`[.EsgResult`), project-aware `esg_dict()` (`esg_dict_check()`,
  `esg_dict_option()`), and `esg_node_status()` (#100, #102, #338).

* Added remote OPeNDAP NetCDF access and pooled multi-site reading without
  downloading complete files, with full CF-calendar support (`standard`,
  `gregorian`, `proleptic_gregorian`, `360_day`, `365_day`, `366_day`, and
  `julian`), explicit climatology/interval-bound handling, bounded multi-site
  sparse reads, reliable concurrent URL reachability checks with wave-level
  per-host connection limits, and automatic HTTPServer fallback recovery
  (including Range-GET verification for ambiguous HTTP `HEAD` responses and
  DRS-facet replica discovery on ESGF 1.5 bridge nodes) (#101, #278, #307, #309,
  #317, #330, #343, #361).

* Added a persistent store-bound downloader (`store$downloader()`, also
  structured for standalone reuse via `standalone-downloader.R`) with resumable
  HTTP transfers, checksum verification, node health tracking, background jobs,
  daemon mode, event logs, and manifest inspection/lifecycle methods
  (`candidates()`, `close()`) (#103, #278, #315, #336, #338).

* Added raw native 2x2 neighborhood subset acquisition and recovery tools via
  `EsgResultFile$access_plan()`, `fetch_subset()`, `store$subset_status()`,
  `store$read_subset()`, `store$import_subsets()`, and `store$resume_subset()`
  (#297, #299, #305, #312, #321, #335, #338, #340).

### Command-line interface

* Added the `epwshiftr` CLI (`epwshiftr_cli()`, `epwshiftr_cli_install()`,
  `epwshiftr_cli_uninstall()`) with `shift`, `query`, `download`, `extract`,
  `morph`, `storage`, `esgf`, and `doctor` command groups, supporting
  interactive dashboards, quiet/log modes, and machine-readable JSON/JSONL
  output (#104, #114, #255, #338).

## Performance & reliability

* Vectorized core weather interpolation, morphing, bias-adjustment, catalog,
  and extraction hot paths using `collapse` and `data.table`, standardized
  internal equi-joins and keyed lookups on `collapse::join()`,
  `collapse::fmatch()`, and `collapse::whichv()`, alongside keyed DuckDB SQL
  pushdown, chunked multi-file Parquet reads, batched manifest updates, and
  compiled schema reuse (#295, #334, #335, #336, #337, #362).

* Shared physical NetCDF reads across sites in bounded native-time windows,
  standardized session-scoped local `mirai` worker pools on loopback TCP with
  worker-local NetCDF handle caching and hardened async shutdown, and added
  locked, content-addressed extraction and ERA5 caches across child stores
  (#254, #278, #285, #324, #326, #331, #334, #335, #337).

* Unified ESGF replica and data-node ranking (`"fastest"`, `"first"`,
  `"stable"`) using recorded HTTP transfer latency and throughput, strengthened
  source ownership and immutable acquisition lineage, and added safe resumable
  HTTP GET/Range handling for verified offline reuse (#330, #334, #335, #336,
  #340).

## Documentation

* Rewrote the README around the `shift_*()` workflow with live OPeNDAP
  terminal recordings of the multi-site `shift_epw_future()` workflow (#273,
  #364).

* Added a dedicated `v0.1.4` migration guide and split vignettes covering ESGF
  queries, dictionaries, stores, downloader usage, OPeNDAP acquisition, ERA5
  reference EPWs (with live-executed multi-city ERA5 ARCO conversion,
  TMY/TMY3/XMY comparison plots, and shared-store extraction), EPW morphing,
  future EPW workflows (with live-executed `shift_epw_future()`, background
  `shift_watch()`, and ERA5 calibration examples), reproducible workflows (with
  live-executed zero-credential CMIP6 `Spec`/`Lock` export, offline
  verification, strict and upgrade replay, and a study handoff checklist),
  troubleshooting, and the CLI (#108, #121, #286, #335, #338, #364, #366,
  #369, #370).

# epwshiftr 0.1.4

## Major changes

* `match_coord()` has been refactored to correct the calculation method of
  geographical distance. Previously, epwshiftr assumes that distance on
  longitude and latitude is the same which is not true. Now it uses a spheroid
  formula to calculate the tunnel distance (#39). For details, please see [Tunnel
  Distance](https://en.wikipedia.org/wiki/Geographical_distance#Tunnel_distance)
  . The structure of the returned `epw_cmip6_coord` object has also changed.
  The `coord` column in the `coord` `data.table` is also a `data.table` which
  contains 6 columns describing the matched coordinates:
  * `index`: the indices of matched coordinates
  * `ind_lon`, `ind_lat`: The value indices of longitude or latitude in the
    NetCDF coordinate grids. These values are used to extract the corresponding
    variable values
  * `lon`, `lat`: the actual longitude or latitude in the NetCDF coordinate
    grids
  * `dist`: the distance in km between the coordinate values in NetCDF and input
    EPW

  Besides, the usage of the input `threshold` and `max_num` has been changed a
  little bit:

  - `threshold`: Due to the change in distance calculation, the meaning of the
    `threshold` input has been changed.  Instead of directly being used to get
    the 'closest' grid points in NetCDF, the longitude and latitude threshold
    is only used to help exclude grid points that are definitely too far away
    from the target location. The default threshold, which is 1 degree for both
    longitude and latitude, is still reasonable for common use cases and is kept
    unchanged.  Also `threshold` now can be set to `NULL`. In this case, the
    distances between the target location and all grid points will be
    calculated. But this may be only useful for rare cases.
  - `max_num`: Now the value `max_num` is the key input to control how many grid
    points are to be matched. The points will always be ordered in descending
    order in terms of the distances.
* The `data` in the returned value of `extract_data()` has been updated to
  include a new column `dist` which gives the spherical distance in km between
  EPW location and grid coordinates (#39).
* The document on the return value structure for `extract_data()` and
  `morphing_epw()` has been fixed (#29). And the column order for all metadata
  in the returned `data.table` from `extract_data()` and `morphing_epw()` are
  not consistent. The columns will always be in the order below (#45):
  - `activity_drs`
  - `institution_id`
  - `source_id`
  - `experiment_id`
  - `member_id`
  - `table_id`
  - `lon`
  - `lat`
  - `dist`

## New features

* A new parameter `full` is added to `future_epw()`. When setting to `TRUE`, 
  a `data.table` containing information about how the
  data are split by the `by` argument and also the generated future EPWs and
  their paths are returned (#18).
* Now `summary_database()` can append results to the previous scan and detect if
  any previously matched NetCDF files do not exist. It stores the metadata of
  those missing files as a new attribute `not_found` in the results. Warnings
  are issued if `warning` is set to `TRUE`. Also, a new parameter `miss` has
  been added to control how to manage those invalid entries. You can set it to
  `"keep"`, which is the default, to do nothing about it or `"overwrite"` to
  overwrite those entries based on the newly matched NetCDF files if possible
  (#40).
* `extract_data()` now supports non-standard calendar, e.g. `360_day` (#32).
* A new parameter `warning` has been added in `morphing_epw()`. If set to `TRUE`,
  warnings will be issued for cases with input data less than a decade (10 years)
  . This is because using data that only covers a short period of time may not
  be able to capture the average of future climate (#41).
* Now epwshiftr is able to download, parse and store CMIP6 Controlled
  Vocabularies (CVs) and Data Request data using the `EsgDict` class. Please
  see `?EsgDict` for details (#53).
* A new option `epwshiftr.morph.threshold_alpha` has been added to set the threshold
  of the absolute value for alpha, i.e. monthly-mean fractional change when
  performing morphing operations. The default value is set to `3`. If the
  morphing methods are set `"stretch"` or `"combined"`, and the absolute alpha
  exceeds the threshold value, warnings are issued and the morphing method is
  fallbacked to `"shift"` to avoid unrealistic morphed values (#54).
* Now HDF5 format is supported (#60).
* Now `replica` can be `NULL` in `esgf_query()` and `init_cmip6_index()`. In
  this case, both the master record and replicas are all returned (#61).
* New class `EsgfQuery` is added to support more flexible APIs for ESGF search
  services. Please see `?EsgfQuery` for details (#63, #69).

## Bug fixes

* Fix the error in `summary_database()` when no NetCDF files are found in the
  input directory (#25).
* Fix the error about overwriting temporary EPW file when `epw` in `match_coord() `
  is a search string (#25).
* Now `morphing_epw()` can correctly fall back to use "Shift" method when any
  missing values are detected in maximum and minimum prediction values of
  climate variables (#25).
* Fix the wrong warning messages when `combined` method is used in
  `morphing_epw()` (#25).
* Now `get_data_node()` works again (#80)

## Internal refactor

* `fields` parameter is used to directly filter the ESGF query responses (#66).
* Improve URL encoding (#62).
* Update minimal version of depended packages (#75).

# epwshiftr 0.1.3

## Minor changes

* Remove `LazyData` in `DESCRIPTION` (#16).

# epwshiftr 0.1.2

## New features

* The type of morphing methods can be specified using the newly added `methods`
  argument in `morphing_epw()`.

## Bug fixes

* `esgf_query()` can accept `NULL` `resolution` argument (#12).
* `load_cimp6_index()` can be correctly load local CMIP6 output index file when
  `force` is `TRUE` (#8).

# epwshiftr 0.1.1

## Bug fixes

* `esgf_query()` will give an informative message when LLNL ESGF node is not
  available (#3).
* `extract_data()` will automatically detect input NetCDF dimensions (#6).
* `summary_database()` now will proceed when no matched found (#6).

# epwshiftr 0.1.0

* Initial CRAN version
