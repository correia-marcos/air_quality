# Run, verify, and export

Navigation: [documentation index](README.md) · [glossary](reference/glossary.md) ·
[first run](guides/first-run.md) · [run order](guides/run-order.md) ·
[data dictionary](reference/data_dictionary.md) ·
[comparison baseline](guides/verification-baseline.md) ·
[specification sensitivity](RESOLUTION_SENSITIVITY.md).

This how-to guide covers the three operational jobs in order:
**1. Running the repository** and how the four run modes differ;
**2. Verification**, that is, what each check establishes and how to run it;
**3. Exporting results to the manuscript**, followed by brief pointers to optional
supporting analyses.

---

## Running the repository

**Why four ways exist.** Different readers need different guarantees: a student or referee
inspecting one calculation wants to step through a single script in RStudio (hopefully,
with a good first impression), whereas a release check needs a clean-room rebuild inside
Docker. Every mode calls the same scientific functions in `src/` and settings in `config/analysis_settings.R`.

| Mode | Command / entry point | What it does | When to use it |
|---|---|---|---|
| **Standalone scripts** | Open any file in `scripts/` in RStudio | Runs one stage at a time and exposes named intermediate objects | Reading, auditing, or modifying one step interactively |
| **Local `targets` pipeline** | `Rscript scripts/run_pipeline.R` | Runs every manuscript step in dependency order, skipping unchanged steps | Rebuilding the manuscript locally during development |
| **Interactive Docker** | `docker compose up --build` | Opens RStudio inside the locked Linux container (`renv` + spatial stack) | Working interactively with the exact reference software |
| **Isolated verification** | `Rscript tools/reproduction/verify.R --full` | Rebuilds everything from scratch offline in Docker and checks 330 products | Referee verification and release baseline checks |

### Development and acquisition

#### Local R setup

Restore the locked R package library before running scripts locally:

```r
renv::restore()
```

Use an R binary matching the restored library. On macOS arm64, this project's library uses
Framework R 4.6.1 (`/Library/Frameworks/R.framework/Versions/4.6/Resources/bin/Rscript`).
Check `R.home()`, `Sys.which("Rscript")`, `.libPaths()`, and `sessionInfo()` in both
terminal and RStudio rather than upgrading packages to mask a binary mismatch.

#### Interactive Docker Compose

Use Docker Compose when you want RStudio with the exact Linux operating system, R version,
and spatial libraries (GDAL, GEOS, PROJ) pinned by `Dockerfile`:

```sh
docker compose up --build                               # live-code RStudio for development
docker compose --profile acquisition up --build         # development + Selenium for scraping
docker compose -f docker-compose.release.yml up --build # image-baked RStudio, read-only inputs
```

Pass `--build` whenever the code or `Dockerfile` changes (without it, Compose reuses its
last cached image). Copy `.env.example` to `.env` only for interactive RStudio settings;
keep NASA Earthdata and provider credentials outside the repository.

#### Online acquisition

**Why downloading is separate.** Provider portals change URLs and files over time. Keeping
downloads in `scripts/download_data/inputs/` lets you fetch authorized provider files into
`data/downloads/` once, so all analytical processing runs offline from those preserved
files.

Treat `data/raw/`, `data/downloads/`, `data/_legacy/`, and `renv.lock` as read-only
*inputs of record*. File hashes record which local file was used; they do not confer
redistribution rights or certify equivalence to an unavailable earlier provider version.

### Input preparation

City processing prepares geographic layers from preserved local archives with
`allow_download = FALSE`: missing sources stop with an actionable error instead of
contacting a provider or silently reusing stale derived files.

To rebuild cleanly from preserved sources:

1. Acquire authorized sources online into `data/downloads/`.
2. Preserve the downloaded files alongside their `.source.json` metadata sidecars.
3. Start from empty `data/interim/`, `data/processed/`, and `results/` folders (or run
   `verify.R --full`, which isolates them automatically).
4. Run city processing or `Rscript scripts/run_pipeline.R` offline.

Santiago's `censo2017` database and São Paulo's `censobr` population file are declared
local sources; processing never reads an unmanaged package cache.

#### Acquiring missing geographic or package-managed census sources only

To preserve those four sources without re-running station downloads:

```r
source(here::here("src", "general_utilities", "config_utils_download_data.R"))
source(here::here("src", "city_specific", "registry.R"))
source(here::here("src", "city_specific", "santiago.R"))
santiago_download_metro_area_2017(allow_download = TRUE)
santiago_acquire_census_2017()

source(here::here("src", "city_specific", "sao_paulo.R"))
sao_paulo_download_weighting_areas(
  keep_municipality = sao_paulo_cfg$cities_in_metro, allow_download = TRUE)
sao_paulo_acquire_census_2010()
```

Existing copies are reused unless `overwrite_source = TRUE` (geography) or
`overwrite = TRUE` (census). You can also preserve an already-cached local file offline
with checksum verification:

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

New acquisitions write `.source.json` sidecars recording provider, requested version,
acquisition timestamp, and SHA-256 (preserved cache copies record preservation time
separately; older archives without sidecars leave retrieval dates unknown). The verifier's
`preparation-inputs.csv` checks these four prerequisites before rebuilding.

### Manuscript pipeline

Once preserved inputs are in `data/downloads/`, build every manuscript output locally:

```sh
Rscript scripts/run_pipeline.R
# or, inside RStudio:
source(here::here("scripts", "run_pipeline.R"))
```

This runs the manuscript [targets graph](#the-targets-graph) (`_targets.R` and
`config/targets/`): city processing, distances, outlier cleaning, descriptives,
monitoring, exposure, imputation, station-only hourly temporal profiles, all four
robustness checks (`buffer_5km`, `individual_regression`, `education_group3`,
`education_level6`), manuscript figures and tables, and `verification_records`
(particulate screening records, imputation counts, and IT2 episodes checked by the
verifier).

Because `targets` tracks content hashes rather than timestamps, reruns skip unchanged
steps. Build a single stage or preview what would rerun:

```sh
Rscript scripts/run_targets.R robustness
Rscript scripts/run_targets.R all --outdated
```

The temporal appendix reads the cleaned observed station partitions for `analysis_year`
(no imputation or satellite inputs needed): `prepare_station_hourly.R` computes city-hour
PM2.5 means and `figure_station_temporal.R` draws the four ridgelines, the IT2 episode
figure, and `episodes_it2_<year>.csv` (missing hours break episodes; values ≥ 50 µg/m³
count toward IT2).

### Inspecting the analysis in RStudio

Every manuscript step has a standalone recipe in `scripts/` calling the same functions as
the targets graph. Follow [Run order](guides/run-order.md) to step through them one at a
time. If you do not have preserved city inputs locally, start with the synthetic
[first-run tutorial](guides/first-run.md).

For a concrete walkthrough, open `Coding.Rproj` and then
`scripts/process_data/inputs/generate_distance_matrices.R`:

1. Run **Section I** to load functions, settings, and the eight geographic/station files.
2. Run **Section II** to compute `bogota_distances` (containing `station_matrix` and
   `geo_station_matrix`) via `compute_distance_matrices()` in
   `src/general_utilities/process_data/distances.R` using choices from
   `config/analysis_settings.R`.
3. Run **Section III** to save the Parquet matrices.

Other direct entry points:

- **City processing (`scripts/process_data/inputs/process_<city>_data.R`):** exposes
  `station_locations`, `metro_<year>`, and `stations_<year>` before Section III saves
  GeoPackages. Sample large Arrow datasets (`pollution`) and file-backed census outputs
  (`census_2018[["collapsed"]]`) lazily without loading everything into RAM:

```r
preview <- pollution |>
  dplyr::filter(year == 2023L) |>
  utils::head(10L) |>
  dplyr::collect()

census_2018_summary <- arrow::read_parquet(census_2018[["collapsed"]])
```

- **Analysis and tables:** inspect named summaries in `compute_descriptive_tables.R` and
  `estimate_exposure.R`, named LaTeX objects in `render_*_tables.R`, and named ggplot
  lists in `figure_station_scatter.R` and `generate_exposure_plots.R`.
- **Optional specification sensitivity:** inspect `robustness[[id]][[city]]` in
  `estimate_resolution_sensitivity.R` and `sample_ids`, `contrasts`, `decomposition`, and
  `checks` in `estimate_design_a_grid.R`.
- **Legacy validation:** `compare_bogota.R` exposes comparison objects read by
  `bogota_report.qmd`.

### The targets graph

`_targets.R` combines ordinary `tar_target()` modules from `config/targets/`, tracks files
and directory membership, and never downloads inputs or installs packages:

```sh
Rscript scripts/run_targets.R bogota_geography   # one target and its prerequisites
Rscript scripts/run_targets.R all                # same full build as run_pipeline.R
Rscript scripts/run_targets.R all --outdated     # preview what would rerun
```

Each runtime keeps its own targets store because `targets` records absolute paths:

- Local runs use `_targets/`.
- Development and release Docker containers share `_targets_docker/` (mounted as
  `_targets/` inside `/air_monitoring`).
- `verify.R --full` creates a fresh store inside each run folder under
  `data/verification/`.

`AIR_TARGETS_STORE` overrides the store path only; it does not isolate `data/` or
`results/` writes (use `verify.R --full` for isolated comparison runs).

City stages can also be called directly through the city registry (`geography`,
`stations_filter`, `pollution_parquet`, `census`; prerequisites run automatically):

```r
source(here::here("src", "general_utilities", "base_utils.R"))
source(here::here("src", "city_specific", "registry.R"))
load_city_modules()
processed <- city_process("bogota")
geography <- city_process("santiago", steps = "geography")
```

Inspect `city_processing_inputs("bogota", city_cfg("bogota"))` for the stage input
contract. Bogotá's main pipeline builds its 2018 geography and census; the 2005 inputs for
legacy validation come from
`scripts/process_data/not_in_paper/legacy_validation/prepare_bogota_2005_inputs.R`.
Outlier datasets retain all years, and each IDW city/vintage target writes exposure and
census adults for its declared buffers.

---

## Verification: what it checks and how to run it

**Why verification has separate layers.** A single green checkmark hides too much. This
repository separates four distinct kinds of evidence so readers and referees can see
exactly what has been established and what still requires human judgment:

1. **Automated tests (`tests/testthat.R`):** Following standard software-engineering and
   scientific-reproducibility practice, the repository includes small, transparent checks
   on hand-worked toy examples (such as the [IDW](reference/idw_golden_test.md) and
   [outlier-cleaning](reference/outlier_cleaning.md) worked examples). Passing tests show
   that individual functions and processing rules behave as we intend — and fail cleanly
   on edge cases they should reject.
2. **Completed isolated rebuild (`verify.R --full`):** Rebuilds every manuscript dataset,
   table, and figure from scratch inside Docker, offline, with read-only inputs of record.
   A completed rebuild proves the code runs end to end in the locked software environment
   without hidden files or manual steps.
3. **Reviewed baseline match (`config/verification_comparisons.csv`):** Compares all
   **330** rebuilt analytical products — tables, spatial layers, manuscript `.tex` files,
   and the plotted data behind every figure ([plot layers](reference/glossary.md)) —
   against a human-reviewed **baseline**. Once the manuscript checks and edits are
   finalized, that reviewed baseline represents the vetted snapshot of the paper's results
   (and manuscript export checks it by default so draft mismatches cannot slip into the
   paper). Matching the baseline proves *computational repeatability* on these exact inputs
   and code revision.
4. **Scientific correctness and independent reproduction:** Whether the paper's scientific
   specification (estimands, sample rules, census crosswalks, clustering) is right is
   decided through peer review, coauthor scrutiny, and clear documentation — not by a
   passing computer check. Matching a baseline does not answer whether the specification
   is right, but it supports that evaluation by guaranteeing that the numbers in the paper
   come faithfully from the documented code. Likewise, an independent reproduction by
   another researcher on a separate machine is always recorded separately.

### Portable and local checks

Run fast checks locally before committing or starting a full Docker build:

```sh
Rscript tests/testthat.R --mode=synthetic   # portable tests on small toy fixtures (~1 min)
Rscript tests/testthat.R --mode=release     # full-data contracts; missing local data fails
Rscript tools/reproduction/verify.R         # local inventories, tests, and export check (no Docker)
```

### Isolated batch verification

**What it does.** `--full` builds the Docker image and runs `docker-compose.verify.yml`.
It mounts `data/raw/`, `data/downloads/`, and `data/_legacy/` read-only, starts
`data/interim/`, `data/processed/`, `results/`, and the targets store empty, runs code
baked into the image, and disables runtime networking. Inside the container it runs
`Rscript scripts/run_targets.R all`, runs `--mode=release` tests, checks all 330 products
against `data/verification/baseline/`, and writes a full run report.

**How to run it:**

```sh
Rscript tools/reproduction/verify.R --full
```

Counts, identifiers, and manuscript `.tex` tables must match identically; floating-point
columns must stay within a bound derived from each calculation's rounding steps (because
multithreaded DuckDB queries add terms in different orders across runs). A baseline
belongs to one exact Git revision and code hash (`candidate_revision` and
`candidate_code_sha256` in `data/verification/baseline/baseline-review.json`), so run the
matching revision.

At the end, the verifier prints its exit status, reproduction status, failed stages, and
log paths. Inspect both the outer `report.json` and the nested `report/report.json`: a
successful Docker connection or image build does not mean rebuilding, release tests, or
comparisons passed. If a container worker crashes, Linux cgroup counters
(`memory_events_before`, `memory_events_after`, and `memory_peak_gb` in
`report/report.json`) indicate whether an out-of-memory kill occurred.

> For maintainer details — deriving numerical rounding bounds, installing and reviewing a
> new baseline, archiving a verified Docker image by content digest, or updating
> `renv.lock` — see the [comparison-baseline guide](guides/verification-baseline.md).

### Machine memory

The largest manuscript step, Bogotá's 20 km IDW, joins about 57,000 census units with 48
stations for every hour of a month in DuckDB. Two settings govern whether it fits:

- **Docker's memory.** On macOS and Windows, Docker Desktop allocates a fixed RAM share to
  containers (*Settings → Resources → Memory*). Set **at least 24 GB** and leave about
  8 GB for the host operating system (more does no harm, though 32 GB was not faster). On
  Linux, containers use host RAM directly.
- **DuckDB's limit.** `idw_duckdb_mem_gb` in `config/analysis_settings.R` is `"auto"`:
  each IDW run takes container/machine RAM minus an 8 GB reserve for R
  (`DuckDB memory limit: 15 GB` with Docker at 24 GB) and spills to disk
  above that limit. Set a numeric value in `config/analysis_settings.R` to override it.

`verify.R --full` checks Docker memory before building and stops below
`required_docker_memory_gb` (`23`, since Docker Desktop at 24 GB reports ~23.4 GB). At
24 GB Docker RAM, full isolated rebuilds of revision `94bb08b` (1–4 December 2026) ran in
~2 hours and peaked at 22.8–23.0 GB with zero out-of-memory events; 16 GB is not enough
because R itself holds large census tables in memory (Bogotá's census has 9 million
records). Runs at other memory settings are logged in the
[implementation record](planning/implementation-record.md).

### Acceptance limits

An accepted release reproduction requires a fresh isolated run, declared and unchanged
inputs of record, a revision-matched reviewed baseline (including plot layers), a
page-by-page rendering review (`pdftoppm`), and a recorded independent researcher run.
Never fill review flags on another person's behalf, raise a row's `rounding_steps` without
a documented mathematical basis
([comparison-baseline guide](guides/verification-baseline.md#numerical-comparison-rule)),
or silently substitute newer provider inputs.

---

## Results and manuscript export

**Why export is guarded.** Updating a paper draft with files from an unverified local
`results/` directory risks putting stale or unreviewed numbers into the manuscript that do
not match the reviewed baseline.

**What the exporter checks.**
[`config/paper_artifacts.csv`](../config/paper_artifacts.csv) maps all **128** manuscript
artifacts (117 figures + 11 tables) to their destination paths and producer scripts.
`tools/reproduction/export_paper.R` validates every source path, checks that `--source`
points to a passing verified run (`reproduction_verified: true` in both `report.json` and
`report/report.json`), verifies that every file still matches the SHA-256 hash recorded in
the run's `outputs.csv`, stages copies with checksums, and never edits TeX or deletes
unrelated files.

- Non-dry-run export **refuses** by default if `--source` is omitted or unverified.
- `--dry-run` always prints the copy plan and reports whether the source is verified.
- Pass `--allow-unverified` only when you intentionally want to export a working draft
  outside a verified baseline run (coding agents are blocked from using it).

**How to export and audit manuscript TeX references:**

```sh
RUN="data/verification/<verified-run-id>"   # e.g. 20261204T143130 on revision 94bb08b
PAPER="$HOME/paper_export"                  # local manuscript copy, or a new folder
Rscript tools/reproduction/export_paper.R --source "$RUN" --destination "$PAPER" --dry-run
Rscript tools/reproduction/export_paper.R --source "$RUN" --destination "$PAPER" --overwrite
Rscript tools/reproduction/check_manuscript.R doc/paper/paper_draft_part1.tex
```

`check_manuscript.R` checks literal figure and table includes against
`config/paper_artifacts.csv` and reports absent includes or dynamic TeX macros it cannot
resolve (such as `part1_methods_appendix.tex`) for manual inspection; it is not a full
TeX compiler.

---

## Supporting analyses

These optional workflows stay outside the manuscript graph (prerequisites for every script
are listed in [remaining work](planning/remaining-work.md)):

- **Satellite comparisons (MERRA-2):** require additional MERRA-2/NASA inputs and the
  manuscript station-hourly checkpoints. Run in order:

```sh
Rscript scripts/process_data/not_in_paper/satellite/generate_panel_air_quality_merra2.R
Rscript scripts/process_data/not_in_paper/satellite/prepare_station_temporal.R
Rscript scripts/process_data/not_in_paper/satellite/process_merra2_panels.R
Rscript scripts/tables_images/not_in_paper/satellite/figure_merra2_vs_stations.R
Rscript scripts/tables_images/not_in_paper/satellite/figure_aerosol_composition.R
```

- **Context maps:** run
  `Rscript scripts/tables_images/not_in_paper/supporting/figure_study_area_maps.R` after
  the manuscript build (Stadia basemap tiles may require network access and credentials).
- **Santiago 2024 communes (not in paper):** after the manuscript build, run
  `process_santiago_2024_data.R` and `estimate_santiago_2024_exposure.R` in
  `scripts/process_data/not_in_paper/santiago_2024/`, then
  `scripts/tables_images/not_in_paper/santiago_2024/figure_santiago_2024_exposure.R`.
- **Optional alternative Santiago administrative-commune layer:**
  `Rscript scripts/process_data/not_in_paper/supporting/prepare_santiago_alternative_geography.R`.
- **Legacy validation (Step 0–4):** run `prepare_bogota_2005_inputs.R` and then
  `compare_bogota.R` in `scripts/process_data/not_in_paper/legacy_validation/` with
  authorized legacy inputs in `data/_legacy/`.

### Optional three-city specification sensitivity

The specification-sensitivity analysis for Bogotá, Santiago, and São Paulo reads frozen
derived inputs and never modifies or exports manuscript outputs:

```sh
# Freeze inputs, then run Designs A/B/C for all declared variants
Rscript scripts/process_data/specification_sensitivity/prepare_resolution_inputs.R
Rscript scripts/process_data/specification_sensitivity/estimate_resolution_sensitivity.R
Rscript scripts/tables_images/specification_sensitivity/figure_resolution_sensitivity.R

# Or run one declared variant via the separate specification targets graph
Rscript scripts/run_targets.R resolution_quintile_20km

# Primary Design A: IDW buffer x exponent grid, panel, variance decomposition, figures, and tables
Rscript scripts/process_data/specification_sensitivity/estimate_idw_specification_grid.R
Rscript scripts/process_data/specification_sensitivity/estimate_design_a_grid.R
Rscript scripts/process_data/specification_sensitivity/build_specification_panel.R
Rscript scripts/process_data/specification_sensitivity/estimate_specification_variance_decomposition.R
Rscript scripts/tables_images/specification_sensitivity/figure_design_a_grid.R
Rscript scripts/tables_images/specification_sensitivity/table_specification_descriptives.R
```

Variants (IDW buffer × education grouping) are declared in `config/analysis_settings.R`
(`resolution_specifications`). Undeclared values run through
`Rscript tools/explore/run_resolution_sensitivity.R --run-id=<id> --buffer-km=<km> --grouping=<g>`,
which writes only under `data/exploration/<id>/`. See the
[folder file map](../scripts/process_data/specification_sensitivity/README.md) and the
[specification-sensitivity guide](RESOLUTION_SENSITIVITY.md).
