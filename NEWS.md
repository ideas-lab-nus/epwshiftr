# epwshiftr (development version)

## Breaking changes

* Replaced the legacy `data.table`-oriented workflow with a store-native,
  manifest-backed architecture built on `duckdb`, `mirai`, `S7`, and `collapse`.
  Legacy functions (`init_cmip6_index()`, `summary_database()`, `match_coord()`,
  `extract_data()`, `morphing_epw()`, `future_epw()`, `EsgfQuery`,
  `esgf_query()`, and related helpers) have been removed; use `shift_*()`,
  `esg_store()`, `esg_query()`, `esg_dict()`, and `esg_node_status()` instead.
  Users who require `v0.1.4` behavior can install `v0.1.4` or use the `legacy`
  branch on GitHub. See the legacy migration vignette for a step-by-step mapping
  (#103, #107, #110, #334).

* Consolidated the public API surface from 77 exports down to 42 pure
  `snake_case` functions with zero exported R6 or S7 class constructors:
  - Unified prefixes across namespaces: `esg_store()`, `esg_store_dir()`,
    `esg_store_reset()`, `esg_query()`, `esg_dict()`, `esg_dict_option()`,
    `esg_dict_check()`, `esg_node_status()`, `epwshiftr_cli_install()`, and
    `epwshiftr_cli_uninstall()`.
  - Consolidated workflow helpers into `shift_reference()` (replacing
    `historical_reference()` and `shift_reference_from_plan()`), `shift_get()`
    (replacing `shift_run_get()` and `shift_batch_get()`), `shift_inspect()`
    with `what = ...` (replacing `shift_diagnostics()`, `shift_cases()`,
    `shift_missing()`, `shift_coverage()`, `shift_selection()`,
    `shift_explain()`, `shift_logs()`, and `shift_files()`), and `shift_write()`
    (renamed from `shift_epw_write()`).
  - Narrowed `shift_epw_future()` to 10 core arguments (moving `dry_run` and
    `background` into `shift_control()`, removing `methods` and
    `observed_reference`), aligned parameter names across `shift_cmip6_avail()`,
    `shift_request()`, `shift_extract()`, `shift_morph()`, and the store
    downloader (`workers`), and detached `ShiftSite` from `ShiftStage` so it
    inherits directly from `S7::S7_object`.
  - Internalized low-level R6/S7 classes and helper constructors (`EsgStore`,
    `EsgQuery`, `EsgDict`, `EsgDataset`, `Downloader`, `EpwMorpher`,
    `EpwMorphBackend`, `epw_morph_*()`, `esg_result()`, `esgdict_*_default()`,
    `solr_date()`, `source_pool()`, `shift_datasets()`, and low-level reanalysis
    stage helpers), while exposing `store$read_subset()`,
    `store$subset_status()`, `store$import_subsets()`, and `store$downloader()`
    directly on stores returned by `esg_store()` (#338).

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

* Folded dev-only `resume_subsets()` into `store$resume_subset()` and
  standard `EsgResultFile$fetch_subset()` acquisition, removing the exported
  `resume_subsets()` function and local study-harness configuration (#335).

* Changed the default `shift_epw_reanalysis()` `precipitation` policy from
  `"missing"` to `"total_water_equivalent"`, writing ERA5 total precipitation
  into EPW liquid precipitation depth (with provenance recording unresolved
  rain/snow phase) so generated ERA5 EPWs work out-of-the-box with default
  `monthly_transform()` workflows. Pass `precipitation = "missing"` to keep EPW
  liquid precipitation missing (#339).

* Removed the dev-only dictionary `build(dreq_tag)` parameter alias (use
  `request_tag` instead) and consolidated internal morphing, UI, and solar
  geometry helpers without changing published APIs (#335).

## New features

### High-level & staged future EPW workflows

* Added `shift_epw_future()` with `shift_site()`, `shift_cmip6()`,
  `shift_reference()`, `shift_control()`, and `shift_ui()` for reproducible
  multi-site, multi-model, and multi-method future EPW generation. Identical
  calls automatically detect and reuse persisted selections, extractions, and
  EPW outputs unless `shift_control(refresh = TRUE)` is requested (#254, #271,
  #273).

* Added composable standalone stages—`shift_request()`, `shift_collect()`,
  `shift_download()`, `shift_extract()`, `shift_morph()`, and `shift_write()`—
  that carry persisted run and step lineage automatically. `ShiftRun` handles
  can be piped directly across stages, and `shift_write()` exports existing
  `ShiftOutputs` directly (#107, #126, #334).

* Added detached background execution, live terminal dashboards, and durable
  cross-session inspection and recovery via `shift_run()`, `shift_get()`,
  `shift_watch()`, `shift_resume()`, `shift_cancel()`, `shift_status()`,
  `shift_inspect()`, `shift_outputs()`, `shift_data()`, `shift_history()`,
  `shift_summary()`, and `shift_check()` (#255, #288, #334).

* Added `shift_sites()` to construct validated multi-city `ShiftSites`
  collections from a `data.frame`/`data.table`, character vector of local EPW
  paths, list of `shift_site()` objects, or `...`, with optional administrative
  timezone lookup via `timezone_resolver = "lutz"` (standard non-DST UTC offset
  without longitude approximation). `shift_site()` now also automatically
  inherits `timezone`, `elevation`, `state`, `country`, and `wmo_number` from
  local EPW `LOCATION` headers while preserving caller `metadata` overrides
  (#339).

* Added `shift_cmip6_avail()` to discover CMIP6 model/member/grid availability
  across scenarios and optional historical experiments by variable set or by
  transform specification without downloading NetCDF payloads (#133, #242,
  #269).

* Extended `shift_extract()` to accept `shift_cmip6()` specifications directly
  for independent multi-city CMIP6 acquisition without requiring baseline EPWs,
  supporting separate historical and scenario year ranges (`years = list(
  historical = ..., future = ...)`), `transform`- or `variables`-driven
  selection, and `acquisition = c("opendap", "auto", "http")` (OPeNDAP
  multi-replica failover with optional per-file HTTP fallback into the unified
  2x2 native grid `subset_blocks` store). Added a spatial resampling and
  materialization adapter (`nearest`, `bilinear`, `idw`, `mean`) bridging
  stored `subset_blocks` directly into `shift_morph()`, `shift_epw_future()`
  (with zero duplicate remote calls and coordinate-matched reuse across
  renamed sites), and `shift_data()` (`spatial = "raw_neighborhood"` or point
  resampling), while enforcing strict frequency matching with no silent
  cross-frequency resampling.

### ERA5 reference weather & reanalysis EPW workflows

* Added `shift_epw_reanalysis()` and `shift_era5()` to acquire, validate, and
  convert ERA5 reanalysis data into annual reference EPW files without a
  baseline EPW. Supports both CDS and ERA5 ARCO sources, diffuse shortwave
  radiation and total cloud cover, fractional fixed UTC offsets,
  multi-site/multi-year requests, and durable resumable downloads (#283, #319,
  #334, #335).

* Added a unified, incrementally extensible ERA5 store (`<store>/reanalysis/`,
  backed by DuckDB metadata, content-addressed raw NetCDF assets, and
  normalized hourly UTC Parquet partitions) and `shift_extract(shift_era5(...),
  sites = ..., store = ...)` returning a `ShiftClimate` stage inspectable with
  `shift_data()` and `shift_status()`. `shift_epw_reanalysis()` now accepts a
  shared `store`, unlocks the ERA5 ARCO time-series fast path as the default
  for `extraction_method = "nearest"`, and falls back to cached static ERA5
  `geopotential` (`z / 9.80665`) when site elevation is omitted, reusing
  acquired ERA5 slices across `shift_extract()`, `shift_epw_reanalysis()`, and
  `shift_epw_future(..., calibration = shift_era5(...))` with zero duplicate
  downloads (#339).

* Added `epw_aggregate()` and `shift_epw_aggregate()` to synthesize 8760-hour
  Typical Meteorological Year (TMY) EPW files from multi-year annual EPWs using
  ISO 15927-4 (`"tmy"`) or Sandia / Wilcox & Marion 2008 (`"tmy3"`)
  Finkelstein-Schafer ranking, smooth cosine month-boundary blending, ASHRAE
  physical closure, recalculated EPW headers, and content-addressed receipt
  caching (#339).

### Weather generation methods & physical closure

* Added a typed, inspectable transform catalog (`weather_transforms()`) with
  scale-specific constructors (#145, #246, #250):
  - `monthly_transform()`: production `"epwshiftr"` (enhanced monthly morphing
    with guarded combined temperature morphing, cyclic month-boundary
    smoothing, specific-humidity state path, integrated solar/RBL/Perez
    radiation, optional `snd` scaling, optional `precipitation = "off"`, and
    recalculated EPW headers) and `"original_morphing"` (Belcher et al.), plus
    experimental `"bws_btws"` (Eames et al. 2024) (#126, #252, #261).
  - `daily_transform()`: experimental `"epwshiftr"` (calendar-neutral circular
    daily temperature projection with `"power"` or `"btws"` hourly
    reconstruction), `"sobie_curry"`, `"ek"`, `"qm_morphing"` (Arima et al.),
    and eight native R daily bias-adjustment methods (`"linear_scaling"`,
    `"delta_change"`, `"qm"`, `"qdm"`, `"sdm"`, `"cdf_t"`, `"edcdfm"`, and
    `"isimip3basd"`) (#137–#177).
  - `hourly_transform()`: experimental `"kernel_qdm"` supporting three- and
    six-hourly point-state, solar-radiation, and longwave temporal
    interpolation, optional daily `tasmin`/`tasmax` anchors, native CF-calendar
    mapping, and year-addressable multi-year EPW outputs (#181–#199, #238–#244).

* Added a shared EPW physical-closure layer and calculation-only missing-code
  view across all built-in methods so missing, out-of-range, and special EPW
  values are handled consistently and restored to canonical EPW codes on write
  (#87, #199).

* Built a store-native resumable morphing engine and internal backend registry
  powering `shift_morph()` and `shift_write()` (#105, #111, #115, #290).

### Store, ESGF query, OPeNDAP & downloader infrastructure

* Added `esg_store()` (`esg_store_dir()`, `esg_store_reset()`), a DuckDB-backed
  persistent store managing query snapshots, dictionaries, file catalogs,
  downloads, Parquet extractions, and EPW outputs, with multi-site planning
  (`plan_regions()`, `plan_sources()`) and cross-store artifact/plan exchange
  (#103, #316, #318).

* Reworked ESGF discovery and dictionaries around `esg_query()`, typed ESGF
  result objects (`[.EsgResult`), project-aware `esg_dict()` (`esg_dict_check()`,
  `esg_dict_option()`), and `esg_node_status()` (#100, #102).

* Added remote OPeNDAP NetCDF access and pooled multi-site reading without
  downloading complete files, with full CF-calendar support (`standard`,
  `gregorian`, `proleptic_gregorian`, `360_day`, `365_day`, `366_day`, and
  `julian`), explicit climatology/interval-bound handling, bounded multi-site
  sparse reads, and automatic HTTPServer fallback recovery (#101, #278, #307,
  #309, #317, #330).

* Added a persistent store-bound downloader (`store$downloader()`, also
  structured for standalone reuse via `standalone-downloader.R`) with resumable
  HTTP transfers, checksum verification, node health tracking, background jobs,
  daemon mode, event logs, and manifest inspection/lifecycle methods
  (`candidates()`, `close()`) (#103, #278, #315, #336).

* Added raw native 2x2 neighborhood subset acquisition and recovery tools via
  `EsgResultFile$access_plan()`, `fetch_subset()`, `store$subset_status()`,
  `store$read_subset()`, `store$import_subsets()`, and `store$resume_subset()`
  (#297, #299, #305, #312, #321, #335).

### Command-line interface

* Added the `epwshiftr` CLI (`epwshiftr_cli()`, `epwshiftr_cli_install()`,
  `epwshiftr_cli_uninstall()`) with `shift`, `query`, `download`, `extract`,
  `morph`, `storage`, `esgf`, and `doctor` command groups, supporting
  interactive dashboards, quiet/log modes, and machine-readable JSON/JSONL
  output (#104, #114, #255).

## Performance & reliability

* Adopted `collapse` utilities across core hourly weather interpolation, daily
  temperature projection, Sobie-Curry alignment, CMIP6 availability/resolution,
  store catalog aggregation, and sparse region slicing, alongside vectorized
  QDM/QM, solar-geometry, replica/OPeNDAP/exchange, and batched SQL kernels
  with compiled schema reuse (#295, #334, #335).

* Shared physical NetCDF reads across sites in bounded native-time windows and
  added locked, content-addressed extraction and ERA5 caches across child
  stores (#254, #278).

* Strengthened source ownership, immutable acquisition lineage, and safe
  resumable HTTP GET/Range handling across ordinary and pooled store
  extraction, enabling verified offline reuse and explicit detection of missing
  evidence or changed payloads (#330, #334).

* Adopted S7 package lifecycle hooks (`S7_on_build()`, `S7_on_load()`, and
  `S7_on_unload()`, with fallback to `S7::methods_register()` on older S7
  releases) and restored idiomatic `S7::method()` registrations for `ShiftSites`
  base generics (`[`, `[[`, `length`, `names`), ensuring external-generic
  placeholders are stripped cleanly at package build time.

* Standardized local `mirai` worker pools on loopback TCP across platforms and
  hardened async worker retirement and Store transaction publishing (#285, #324,
  #326, #331, #334, #335).

* Unified ESGF replica and data-node ranking across download plans, catalog
  candidate selection, and OPeNDAP subsetting (`"fastest"`, `"first"`, and
  `"stable"`), recording real HTTP transfer latency and throughput in the
  downloader manifest (`download_node` schema `1.3.0`) and renaming dev-only
  check parameters, methods (`record_checks()`), columns (`check_*`), and CLI
  flags (`--check`/`--no-check`, `--check-concurrency`,
  `--check-cache-seconds`) consistently (#335).

* Pushed keyed DuckDB `WHERE`/`IN` filtering into store metadata, catalog
  queries, download sync and plans, extraction resume, subset reads, and
  morph diagnostic updates; unified vectorized CMIP6 availability/resolution
  matching; replaced recursive OPeNDAP subset fetching with an iterative phase
  loop; and decomposed internal morphing, subset-store, CF-time, CDS
  transport, `shift_run` persistence, and terminal rendering boundaries into
  acyclic modules with copy-safe preflight and sealed R6 seams (#336).

* Reused session-scoped `mirai` pools and worker-local NetCDF handle caches
  across multi-slice OPeNDAP and store extraction reads; unified chunked
  multi-file Parquet reads (`store$read_subset()`, `shift_data()`, store
  exchange, and morphing); batched bulk artifact registration, run-event
  appends, derived `hurs` commits, and pending subset adoption; added
  pre-indexed morphing case lookups, single-pass workflow caching, and an
  incremental OPeNDAP attempt ledger; and consolidated `EsgResultService`,
  weather-method metadata/bias-correction factories, hyperslab ERA5/CDS
  retrieval, and standalone downloader internals (#337).

## Documentation

* Rewrote the README around the `shift_*()` workflow with a recorded multi-site
  example (#273).

* Added a dedicated `v0.1.4` migration guide and split vignettes covering ESGF
  queries, dictionaries, stores, downloader usage, OPeNDAP acquisition, ERA5
  reference EPWs, EPW morphing, future EPW workflows, troubleshooting, and the
  CLI (#108, #121, #286, #335).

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
* A new option `epwshiftr.threshold_alpha` has been added to set the threshold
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
