
<!-- README.md is generated from README.Rmd. Please edit that file -->

# epwshiftr <img src="man/figures/logo.svg" align="right" />

<!-- badges: start -->

[![R build
status](https://github.com/ideas-lab-nus/epwshiftr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ideas-lab-nus/epwshiftr/actions/workflows/R-CMD-check.yaml)
[![r-universe
status](https://hongyuanjia.r-universe.dev/badges/epwshiftr)](https://hongyuanjia.r-universe.dev/epwshiftr)
<!-- badges: end -->

**epwshiftr** is an R package for generating future, ERA5 reference, and
TMY EnergyPlus Weather (EPW) files from CMIP6 climate projections and
reanalysis data for building simulation.

## Features

- **Generate future EPWs at scale**: run monthly, daily, and hourly
  weather-generation methods across cities (`shift_sites()`), CMIP6
  models, and scenarios with automatic write-time EPW readback and QA
  checks.
- **Build ERA5 reference and TMY EPWs**: download hourly ERA5 reanalysis
  once into a shared incremental store (with ARCO fast-path access),
  convert to annual EPWs (`shift_epw_reanalysis()`), and synthesize ISO
  15927-4 TMY or Sandia TMY3 files (`shift_epw_aggregate()`).
- **Extract only what you need**: check ESGF CMIP6 coverage
  (`shift_cmip6_avail()`) and pull site-level OPeNDAP neighborhoods into
  a local DuckDB/Parquet store without downloading whole climate files.
- **Reproduce and audit studies**: export portable JSON Schema (Draft
  2020-12) workflow specs and provenance locks (`shift_spec()`,
  `shift_lock()`), verify delivered artifacts offline
  (`shift_verify()`), and replay workflows in strict or drift-aware
  upgrade modes (`shift_replay()`).
- **Work from R or the CLI**: run detached background jobs, monitor live
  progress, and resume interrupted runs identically from R or the
  standalone `epwshiftr` CLI (`epwshiftr_cli_install()`).

## Installation

Install the development version from r-universe:

``` r
install.packages(
    "epwshiftr",
    repos = c(
        "https://hongyuanjia.r-universe.dev",
        "https://cran.r-project.org"
    )
)

# Optional: install the standalone `epwshiftr` command-line executable
epwshiftr::epwshiftr_cli_install()
```

Upgrading from archived CRAN v0.1.4? See the [migration
guide](https://ideas-lab-nus.github.io/epwshiftr/articles/legacy-migration.html).

## Examples

### Future EPWs from CMIP6

Generate future weather files for Singapore and San Francisco using two
monthly morphing methods and emit a portable provenance lock
(`write_lock = TRUE`). Place your baseline EPWs in the working
directory; this example uses [Singapore
IWEC](https://github.com/ideas-lab-nus/epwshiftr/blob/master/inst/extdata/examples/SGP_Singapore.486980_IWEC.epw)
and [San Francisco
TMY3](https://energyplus-weather.s3.amazonaws.com/north_and_central_america_wmo_region_4/USA/CA/USA_CA_San.Francisco.Intl.AP.724940_TMY3/USA_CA_San.Francisco.Intl.AP.724940_TMY3.epw).
Missing baseline precipitation is retained with `precipitation = "off"`.

``` r
library(epwshiftr)

batch <- shift_epw_future(
    sites = shift_sites(c("Singapore.epw", "SanFrancisco.epw")),
    climate = shift_cmip6(
        model = "MIROC6",
        scenarios = "ssp585",
        member = "r1i1p1f1"
    ),
    periods = list(`2060s` = 2055:2065),
    transform = list(
        monthly_transform("original_morphing", precipitation = "off"),
        monthly_transform("bws_btws")
    ),
    reference = shift_reference(1995:2014),
    dir = "future-epw-batch",
    store = "store",
    control = shift_control(write_lock = TRUE)
)
```

<picture>
<source media="(prefers-color-scheme: dark)" srcset="man/figures/README/example-dark.svg">
<img src="man/figures/README/example.svg" width="100%" alt="Actual terminal recording of two-city future EPW generation.">
</picture>

*Actual terminal recording of `shift_epw_future()`, condensed for
playback.*

Verify every delivered EPW offline against `lock.json` and summarize
weather statistics:

``` r
shift_verify("future-epw-batch/lock.json")
#> ══ Lock Verification [future_epw] ══════════════════════════════════════════════
#> • Result: 4/4 output(s) valid (ok: 4)
#> • Lock SHA-256: 50c5bf14b7e1
#> • Spec SHA-256: f5b221b1e07e
#> ── Outputs ─────────────────────────────────────────────────────────────────────
#> ┌──────────────────────────────┬────────┬──────┬─────┬──────────┬────┐
#> │ Product Id                   │ Status │ Size │ SHA │ Readback │ QA │
#> ├──────────────────────────────┼────────┼──────┼─────┼──────────┼────┤
#> │ SanFrancisco--b...ws--121fdc │ ok     │   ✔  │  ✔  │     ✔    │  ✔ │
#> │ SanFrancisco--o...ng--c6de39 │ ok     │   ✔  │  ✔  │     ✔    │  ✔ │
#> │ Singapore--bws_btws--328b12  │ ok     │   ✔  │  ✔  │     ✔    │  ✔ │
#> │ Singapore--orig...ng--39a5a8 │ ok     │   ✔  │  ✔  │     ✔    │  ✔ │
#> └──────────────────────────────┴────────┴──────┴─────┴──────────┴────┘

summary <- shift_summary(batch, weather = TRUE)
summary[, .(site_id, method, weather_hours, mean_temperature_c)]
#> # <shift_table> 4 x 4
#> ┌──────────────┬───────────────────┬───────────────┬────────────────────┐
#> │ site_id      │ method            │ weather_hours │ mean_temperature_c │
#> │ <char>       │ <char>            │ <int>         │ <num>              │
#> ├──────────────┼───────────────────┼───────────────┼────────────────────┤
#> │ SanFrancisco │ original_morphing │          8760 │             15.757 │
#> │ SanFrancisco │ bws_btws          │          8760 │             15.757 │
#> │ Singapore    │ original_morphing │          8760 │              28.39 │
#> │ Singapore    │ bws_btws          │          8760 │              28.39 │
#> └──────────────┴───────────────────┴───────────────┴────────────────────┘
```

### ERA5 reference and TMY EPWs

Build annual reference EPWs directly from ERA5 reanalysis (requires a
Copernicus CDS personal access token in `ECMWF_DATASTORES_KEY`,
`~/.ecmwfdatastoresrc`, or `~/.cdsapirc`) and synthesize an ISO 15927-4
TMY EPW with a provenance lock:

``` r
sg <- shift_site(
    "Singapore",
    lon = 103.9833,
    lat = 1.3667,
    metadata = list(timezone = 8, elevation = 16, country = "Singapore")
)

era5_epws <- shift_epw_reanalysis(
    shift_era5(c(2020L, 2021L, 2023L)),
    sites = sg,
    dir = "era5-epw",
    store = "era5-store"
)

tmy <- shift_epw_aggregate(
    era5_epws,
    method = epw_aggregate("tmy"),
    dir = "era5-tmy",
    ui = shift_ui("none")
)
#> Warning: Site 'Singapore' has only 3 input year(s); at least 10 years are recommended
#> for stable TMY selection.
shift_lock(tmy, path = "era5-tmy/lock.json")
#> ══ Workflow Lock [aggregate_epw] ═══════════════════════════════════════════════
#> • Schema: 1.0.0
#> • Created: 2026-12-18T05:59:43Z
#> • Spec SHA-256: 3a35ed5f235d
#> • Environment: epwshiftr 0.1.4.9001 · R 4.6.1 (aarch64-apple-darwin23)
#> • Input EPWs: 3 files (2020, 2021, 2023)
#> ── Outputs (1) ─────────────────────────────────────────────────────────────────
#> ┌──────────────────────────┬────────┬──────────────────────┬────┬──────────┐
#> │ Product Id               │ Size   │ Status               │ QA │ Readback │
#> ├──────────────────────────┼────────┼──────────────────────┼────┼──────────┤
#> │ Singapore--...15ae970b22 │ 2.3 MB │ usable_with_warnings │  ✔ │     ✔    │
#> └──────────────────────────┴────────┴──────────────────────┴────┴──────────┘
```

## Documentation

| Task | Guide |
|----|----|
| Plan, run, monitor, or resume a future EPW workflow | [Future EPW workflow](https://ideas-lab-nus.github.io/epwshiftr/articles/future-epw-workflow.html) |
| Build ERA5 reference and TMY/TMY3 EPW files | [ERA5 reference EPWs](https://ideas-lab-nus.github.io/epwshiftr/articles/era5-reference-epw.html) |
| Export specs and locks, verify outputs, and replay workflows | [Reproducible workflows](https://ideas-lab-nus.github.io/epwshiftr/articles/reproducible-workflows.html) |
| Acquire native four-corner climate values and resume | [Raw OPeNDAP neighborhoods](https://ideas-lab-nus.github.io/epwshiftr/articles/opendap-acquisition.html) |
| Choose methods, settings, and required inputs | [Weather transformations](https://ideas-lab-nus.github.io/epwshiftr/articles/epw-morpher.html) |
| Automate workflows from the shell | [CLI guide](https://ideas-lab-nus.github.io/epwshiftr/articles/cli-esgf-store.html) |
| Diagnose access, coverage, or download failures | [Troubleshooting](https://ideas-lab-nus.github.io/epwshiftr/articles/esgf-troubleshooting.html) |
| Find every function and argument | [API reference](https://ideas-lab-nus.github.io/epwshiftr/reference/index.html) |

## Citation and license

Jia, H., Chong, A., and Ning, B. (2023). *Epwshiftr: Incorporating Open
Data of Climate Change Prediction into Building Performance Simulation
for Future Adaptation and Mitigation.* Building Simulation 2023,
pp. 3201–3207. [DOI:
10.26868/25222708.2023.1612](https://doi.org/10.26868/25222708.2023.1612).
Run `citation("epwshiftr")` for the full citation and BibTeX entry.

Developed by Hongyuan Jia and Adrian Chong. The package is released
under the [MIT
license](https://github.com/ideas-lab-nus/epwshiftr/blob/master/LICENSE.md).
Climate data has separate terms: follow the official [CMIP licensing and
citation
guidance](https://wcrp-cmip.org/cmip-data-citation-and-licenses/),
Copernicus CDS terms for ERA5, and the terms of any baseline dataset you
use.

[Report an issue](https://github.com/ideas-lab-nus/epwshiftr/issues).
