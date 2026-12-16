# Inequality in Air Pollution Monitoring and Exposure

This repository is the replication package for *Inequality in Air Pollution Monitoring and Exposure: 
Evidence from Four Latin American Cities* (Bogotá, Mexico City, Santiago, and São Paulo). The 
paper studies how ground air-quality monitoring (station presence, continuity, and redundancy)
and exposure vary across socio-economic groups. It uses 2023 PM10 and PM2.5 data for 25+ adults,
grouped by highest level of education completed. In Mexico City and São Paulo, it also compares 
income groups. Exposure is estimated by interpolating cleaned hourly station readings to census 
units with inverse-distance weighting (IDW).

This repository is organized around one principle: **a reader should be able to open any script
in RStudio, run a few lines, inspect the named objects, and see what the paper actually
computes without first learning how the pipeline works.** At the same time, a single command
rebuilds every manuscript figure and table from scratch inside a locked container. While
doing so it also checks all 330 analytical products against a reviewed snapshot.
New to the repository's terms? Start with the [10-term glossary](doc/reference/glossary.md).

## How the pieces work together

Reproducibility breaks when any single piece of the software stack drifts. Five tools each
pin one part — and they only work together:

- **Git** pins the exact code and settings at a named commit.
- **`renv`** (`renv.lock`) pins every R package version.
- **Docker** pins the operating system, R version, and spatial libraries (GDAL, GEOS,
  PROJ). A *container* is a self-contained Linux snapshot packaging those exact libraries
  and R packages so the code runs the same way on any machine.
- **`targets`** (`_targets.R`, `config/targets/`) runs every manuscript step in dependency
  order and rebuilds only what changed.
- **Separate download scripts** (`scripts/download_data/`) acquire provider files online
  into `data/downloads/` once, so all analytical processing runs completely offline.

None of these guarantees repeatability alone: pinned R code still shifts under a different
GDAL or OS version; a container cannot rebuild offline if a provider changes a download
URL; and loose scripts run by hand risk mixing stale and fresh tables. Together, they keep
inputs, code, packages, system libraries, and build order locked.

## Current status

The reference environment is the Docker image. On 2–4 December 2026, two isolated Docker
rebuilds of revision `94bb08b` established and confirmed a reviewed
[baseline](doc/reference/glossary.md) across all **330** registered products in
[`config/verification_comparisons.csv`](config/verification_comparisons.csv) (tables
byte-identical, numerical tables and plotted figure layers within derived rounding bounds,
and all 176 figure PDFs pixel-identical page for page) and exported all **128** manuscript
artifacts in [`config/paper_artifacts.csv`](config/paper_artifacts.csv). Every run and
comparison is recorded in the
[implementation record](doc/planning/implementation-record.md).

- Because the current documentation and structural cleanup wave lands after `94bb08b`, a
  new revision-matched release baseline is cut once the final commit of this wave lands.
- The local `results/` directory predates the 30 November 2026 Bogotá hour-interval fix
  (8 of 24 tables differ from the 4 December verified run).
- Matching a reviewed baseline proves computational repeatability on these inputs, not
  that the scientific specification is correct — scientific validity is evaluated through
  peer review and the documented methods, which repeatable results support.
- Independent reproduction by another researcher on another machine is a separate claim.
- Restricted or non-redistributable provider files are not distributed in this repository.

## Data availability and provenance

All original files (`data/downloads/`, `data/raw/`, `data/_legacy/`) are read-only
*inputs of record*: processing scripts contain no download code — they read only from
preserved local files and never overwrite them. Each root, provider, access note, and
acquisition script is listed in
[`config/input_sources.csv`](config/input_sources.csv).

- **Ground stations and census microdata** come from public national and municipal agencies
  in Colombia (DANE, RMCAB, SISAIRE), Mexico (INEGI, SINAICA), Chile (INE, SINCA), and
  Brazil (IBGE, CETESB/QUALAR). Some inputs have changing provider endpoints, restricted
  laboratory access, or non-redistributable terms; confirm redistribution rights with each
  provider.
- **Optional satellite comparisons** use NASA MERRA-2 granules, which require a free NASA
  Earthdata account configured outside the repository (never committed).
- See [Setup and data acquisition](doc/guides/setup-and-acquisition.md#online-acquisition-and-input-preparation)
  for exact preservation paths and automatic `.source.json` provenance receipts.

## Computational requirements

- **Portable synthetic tests (no source data needed):** R 4.6.1 with `renv::restore()`,
  running in ~1 minute on any standard laptop (`Rscript tests/testthat.R --mode=synthetic`).
- **Full isolated Docker verification:** Docker Desktop (or Linux Docker) with **at least
  24 GB of RAM assigned to Docker** (leaving ~8 GB for the host operating system); full
  rebuild takes ~2 hours (peaking near 22.8–23.0 GB at 24 GB Docker RAM). DuckDB sizes
  itself automatically (`idw_duckdb_mem_gb <- "auto"` in `config/analysis_settings.R`).
  Details in [Machine memory](doc/HOW_TO_RUN.md#machine-memory).

## Where to find every figure, table, and script

- **Every manuscript figure and table → its exact producing script:**
  [`config/paper_artifacts.csv`](config/paper_artifacts.csv) (117 figures + 11 tables).
- **Script-by-script RStudio execution order:**
  [Run order](doc/guides/run-order.md) and [Scripts map](scripts/README.md).
- **Variable definitions and education crosswalks:**
  [Data dictionary](doc/reference/data_dictionary.md).
- **Worked-by-hand method tutorials:**
  [IDW exposure](doc/tutorials/idw_golden_test.md),
  [Outlier cleaning](doc/tutorials/outlier_cleaning.md), and
  [Variance decomposition](doc/tutorials/variance_decomposition.md).

```text
src/                        Reusable R functions (sourcing never downloads or runs analysis)
scripts/                    Recipes by stage (download_data/, process_data/, tables_images/)
config/analysis_settings.R  Shared analytical choices as plain named values
config/paper_artifacts.csv  128 manuscript artifacts mapped to producing scripts
config/targets/             Manuscript targets modules (launched via _targets.R)
data/                       downloads/ raw/ interim/ processed/ _legacy/ (git-ignored)
results/                    figures/ and tables/, organized by analysis
doc/                        Human guides & reference (doc/README.md); agent rules (doc/ai/)
tools/                      Verification, paper export, link checks, harness adapters
```

## Instructions to replicators

Run all commands from the repository root:

```sh
# 1. Portable check of core math and contracts (no source data required)
Rscript tests/testthat.R --mode=synthetic

# 2. Full isolated Docker verification (rebuilds everything offline and compares 330 products)
Rscript tools/reproduction/verify.R --full

# 3. Local manuscript build via targets (requires preserved inputs in data/downloads/)
Rscript scripts/run_pipeline.R
```

To inspect one stage interactively in RStudio without touching `targets`, open
`Coding.Rproj` and step through any recipe in [Run order](doc/guides/run-order.md).

### Choose a guide

| If you want to… | Start here |
|---|---|
| Set up R/`renv`, launch browser RStudio in Docker, or download data | [Setup and data acquisition](doc/guides/setup-and-acquisition.md) |
| Verify a run, inspect memory limits, or export tables/figures | [Run, verify, and export](doc/HOW_TO_RUN.md) |
| Browse all documentation by audience | [Documentation index](doc/README.md) |
| Look up repository terminology | [10-term glossary](doc/reference/glossary.md) |
| Walk through a small toy example first (student) | [First run](doc/guides/first-run.md) |
| Follow every manuscript script in RStudio | [Run order](doc/guides/run-order.md) |
| Inspect scientific decisions and open evidence | [Evidence index](doc/ai/evidence.md) |
| Read the optional specification-sensitivity study | [Specification sensitivity](doc/guides/specification-sensitivity.md) |
| Read the dated repository assessment | [Repository review, 21 September 2026](doc/reviews/repository/2026-09-21.md), [review catalog](doc/reviews/README.md) |
| Contribute code or configure an AI coding assistant | [Contributor guide](doc/guides/contributing.md), [AGENTS.md](AGENTS.md) |

## Citation, license, and contact

Authors: Marcos Paulo, Bridget Hoffmann, Patricio Dominguez, and Maria Paula Medina.
Citation metadata is in [`CITATION.cff`](CITATION.cff); code is released under the
[MIT License](LICENSE.md).

Contact: Bridget Hoffmann, Inter-American Development Bank,
[bridgeth@iadb.org](mailto:bridgeth@iadb.org).
