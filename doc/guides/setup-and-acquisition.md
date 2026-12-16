# Setup and data acquisition

Navigation:

- Feeling a bit lost? Go back to the [documentation index](../README.md)
- Unsure about a repository term? Check the [glossary](../reference/glossary.md)
- Ready to run scripts, verify results, or export to the manuscript? Read [run, verify, and export](../HOW_TO_RUN.md)
- Want a one-minute practice check? Try [first run](first-run.md)
- Stepping through scripts in RStudio? Follow [run order](run-order.md)

Use this guide the **first time** you set up your R or Docker environment, or when you
need to acquire or audit original source data in `data/downloads/`. Once your environment
and preserved inputs are ready, use [Run, verify, and export](../HOW_TO_RUN.md) to run
scripts, verify results, and export to the manuscript.

---

## Local R and RStudio setup

**Why version matching matters.** Spatial and tabular R packages (`sf`, `terra`, `arrow`,
`duckdb`) depend on compiled system libraries (installed on your machine) and the exact R
version. For example, we cannot guarantee that a different version of `GEOS` will compute
spatial distances the same way our version did. Running the scripts locally requires
matching the R version and package library recorded in `renv.lock`.

**How to set up locally:**

1. Install **R 4.6.1** (the version recorded in `renv.lock` and `Dockerfile`) along with
   the system libraries required by `sf`, `terra`, and `arrow` (GDAL, GEOS, PROJ, and Java
   for `XLConnect`). If you prefer not to install these system libraries natively, use
   [Interactive RStudio in Docker](#interactive-rstudio-in-docker) below.
2. Open `Coding.Rproj` in RStudio.
3. In the RStudio **Console**, run:

```r
renv::restore()
```

`renv` is the project's package manager. `renv::restore()` reads `renv.lock` and installs
the exact package versions this repository uses into an isolated project-local library,
leaving your other R projects untouched.

> Seeing warnings asking to upgrade packages, or compilation failures on macOS? See
> [Troubleshooting R binaries and `renv` warnings](#troubleshooting-r-binaries-and-renv-warnings)
> below instead of upgrading packages.

---

## Interactive RStudio in Docker

**Why use Docker.** Docker packages Linux, R 4.6.1, all system spatial libraries (GDAL,
GEOS, PROJ, Java), and every locked R package from `renv.lock` into one container so the
analysis runs identically across macOS, Windows, and Linux.

**How browser RStudio works.** Docker does **not** connect to your computer's native
desktop RStudio application. Instead, `docker compose` starts **RStudio Server** inside
the container on port `8787`, and you open **`http://localhost:8787`** in your web browser
(Chrome, Safari, Firefox) to use the full RStudio IDE inside the locked Linux environment.

**What `.env` is.** `.env` is a plain text file of `KEY=value` settings read automatically
by `docker compose` at startup (git-ignored so passwords and API keys are never
committed). Development mode (`docker-compose.yml`) reads your RStudio Server login from
`.env`, so copy `.env.example` to `.env` before starting it (the defaults set
`RSTUDIO_USER=rstudio` and `RSTUDIO_PASSWORD=replication`; leave the optional NASA
Earthdata and Stadia Maps keys blank unless you plan to run optional satellite or basemap
scripts).

**How to start interactive Docker RStudio:**

In your Terminal app, navigate to the repository folder and run:

```sh
# 1. One-time setup for development mode (copies safe defaults: rstudio / replication)
cp .env.example .env

# 2. Start RStudio Server with live-mounted code (edits reflect immediately)
docker compose up --build

# Optional: also start the Selenium Firefox container for web-scraping download scripts
docker compose --profile acquisition up --build

# Optional: start RStudio with image-baked code and read-only inputs (no .env needed;
# login is rstudio / replication)
docker compose -f docker-compose.release.yml up --build
```

Then open **`http://localhost:8787`** in your browser and sign in.

- Pass `--build` whenever `Dockerfile` or baked code changes (without it, Compose reuses
  its last cached image).
- Stop the container when finished with `Ctrl+C` (or `docker compose down` in another
  terminal).
- Keep optional NASA Earthdata or provider credentials outside the repository (for example
  in `~/.netrc` or a git-ignored `.Renviron`, which `docker-compose.yml` mounts
  read-only). Never commit `.env`, `.Renviron`, or `.netrc`.

For automated batch verification (no browser, no network, empty outputs, full 330-product
baseline check), use `Rscript tools/reproduction/verify.R --full` as described in
[Isolated batch verification](../HOW_TO_RUN.md#isolated-batch-verification).

---

## Online acquisition and input preparation

**Why downloading is kept separate from analysis.** This repository splits data collection
(`scripts/download_data/inputs/`) from analytical processing (`scripts/process_data/`
onward) for three reasons:

1. **Transparency:** The download scripts document where each public dataset comes from
   (agency portals, API queries, and R packages) and how it was fetched.
2. **Offline repeatability:** Saving the original downloads once into a read-only local
   collection (`data/downloads/`) lets every analytical script run completely offline,
   protecting results from temporary portal outages or silent upstream edits.
3. **Auditing and updating data:** Researchers can re-run download scripts later to check
   whether an agency revised historical readings, or adapt them to pull newer years (such
   as 2024–2026) and compare them against the preserved snapshot.

**Important limits.** We control our download scripts and our local snapshot, not external
government websites: portals change URLs, update page layouts (affecting Selenium
scrapers), or retire old files, so re-running download scripts years later is not
guaranteed to succeed. Because `data/downloads/` is git-ignored (due to file sizes and
provider redistribution rules), external replicators either receive the preserved files
through an authorized replication archive or acquire them directly from each agency under
the provider's terms. Each root, provider, access note, and download script is listed in
[`config/input_sources.csv`](../../config/input_sources.csv).

### How offline processing works

- **No download code in processing scripts:** Every recipe in
  `scripts/process_data/inputs/process_<city>_data.R` reads strictly from `data/downloads/`
  and contains no network or download logic. If a required source file is absent,
  `require_local_sources()` stops immediately with an error naming the missing file and the
  acquisition call needed.
- **Automatic provenance receipts (`.source.json`):** Whenever you run one of the project's
  download or preservation functions, R automatically writes a small companion file next to
  the saved file (`<filename>.source.json`) recording the provider or URL, requested
  version, UTC timestamp, and SHA-256 hash. You never create `.source.json` files by hand;
  older pre-existing archives without a sidecar simply leave retrieval dates unrecorded.
- **Inputs of record stay read-only:** Never edit or overwrite files inside `data/raw/`,
  `data/downloads/`, `data/_legacy/`, or `renv.lock`. File hashes record which local file
  was used; they do not confer redistribution rights or certify equivalence to an
  unavailable earlier provider version.
- **Rebuilding on a machine that already holds older outputs:** On a fresh clone,
  `data/interim/`, `data/processed/`, and `results/` do not exist yet. If you are
  rebuilding from scratch on a machine that already has outputs from an earlier run, clear
  those three folders first — or run `Rscript tools/reproduction/verify.R --full`, which
  mounts fresh empty output directories automatically.

Santiago's `censo2017` database and São Paulo's `censobr` population file are declared
local sources under `data/downloads/`; processing never reads an unmanaged package cache.

---

## Appendix

### Acquiring missing geographic or package-managed census sources only

If station files are already preserved in `data/downloads/` and you only need to fetch or
preserve the four declared geographic and package-managed census prerequisites without
re-running station downloads, run in R:

```r
source(here::here("src", "general_utilities", "config_utils_download_data.R"))
source(here::here("src", "city_specific", "registry.R"))
source(here::here("src", "city_specific", "santiago.R"))
santiago_download_geography_2017()
santiago_acquire_census_2017()

source(here::here("src", "city_specific", "sao_paulo.R"))
sao_paulo_download_weighting_areas(year = 2010)
sao_paulo_acquire_census_2010()
```

Existing preserved copies are reused unless you pass `overwrite_source = TRUE` (geography)
or `overwrite = TRUE` (census). If you already have an unfiltered local cache of the
Santiago or São Paulo census files, you can preserve them offline with automatic SHA-256
verification and `.source.json` receipt creation:

```r
santiago_acquire_census_2017(local_source = "/path/to/censo2017_duckdb_v155.sql")
sao_paulo_acquire_census_2010(local_source = "/path/to/2010_population_v0.5.0.parquet")
```

| Source | Preserved location under `data/downloads/` |
|---|---|
| Santiago 2017 ArcGIS responses | `santiago/metro_area/2017/GRAN_SANTIAGO_13_metro.geojson`, `GRAN_SANTIAGO_13_zonas.geojson`, `GRAN_SANTIAGO_13_count.json` |
| São Paulo 2010 weighting areas (unfiltered) | `sao_paulo/metro_area/sp_weighting_areas_2010.rds` |
| Santiago 2017 census database | `santiago/census/2017/censo2017.duckdb` |
| São Paulo 2010 population Parquet | `sao_paulo/census/2010_population.parquet` |

During isolated verification, `verify.R --full` checks these four prerequisites and records
their status in `preparation-inputs.csv` before rebuilding.

### Troubleshooting R binaries and `renv` warnings

If `renv::restore()` asks to upgrade packages, rebuilds binaries unexpectedly, or behaves
differently between RStudio and your terminal, the usual cause is two different R
installations on the same machine (for example, CRAN Framework R alongside Homebrew R on
macOS).

On macOS arm64, this project's locked library uses CRAN Framework R 4.6.1 at
`/Library/Frameworks/R.framework/Versions/4.6/Resources/bin/Rscript`. Rather than upgrading
packages to mask a binary mismatch, run these four checks in **both** your terminal and
the RStudio Console and confirm they agree:

```r
R.home()
Sys.which("Rscript")
.libPaths()
sessionInfo()
```

Both sessions should report the same R 4.6.1 installation and point `.libPaths()` to the
project's `renv/library/` directory first. If they disagree, point RStudio or your shell
`PATH` to the R 4.6.1 binary and re-run `renv::restore()`.
