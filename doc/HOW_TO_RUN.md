# Run, verify, and export

Navigation: [documentation index](README.md) · [glossary](reference/glossary.md) ·
[first run](guides/first-run.md) · [data dictionary](reference/data_dictionary.md) ·
[specification sensitivity](RESOLUTION_SENSITIVITY.md).

This guide starts with the **referee / verification route** (isolated rebuild, memory
settings, manuscript export, and portable tests), then covers **interactive RStudio
inspection**, **developer setup and data acquisition**, and **optional supporting
analyses**.

Passing tests, a completed rebuild, reviewed numerical parity, and independent researcher
reproduction are separate claims. Matching a baseline shows repeatability on these inputs,
not that the scientific specification is right.

## Isolated batch verification

```sh
Rscript tools/reproduction/verify.R --full
```

This command rebuilds every manuscript product from its preserved source files inside
Docker and compares the outputs against a **baseline** (a human-reviewed snapshot of an
earlier run of the same code revision). Three pieces hold the environment fixed: Git fixes
the code, `renv.lock` fixes every R package, and the Docker image fixes the operating
system, R, and the spatial libraries (GDAL, GEOS, PROJ).

The comparison covers all **330** products registered in
[`config/verification_comparisons.csv`](../config/verification_comparisons.csv):
numerical tables, spatial layers, manuscript `.tex` tables, and the plotted data behind
every figure ([plot layers](reference/glossary.md)). Counts, identifiers, and manuscript
`.tex` tables must match identically; floating-point values must stay within a bound
derived from each calculation's rounding steps (since multithreaded sums add terms in
different orders across runs).

- A matching run shows that this code, on these inputs, reproduces the reviewed results.
- It does not prove that the scientific choices are right, and it is not an independent
  reproduction by another researcher.
- A baseline belongs to one exact Git revision and code hash (`candidate_revision` and
  `candidate_code_sha256` in `data/verification/baseline/baseline-review.json`), so run
  that revision. Maintainer details on deriving bounds and installing a baseline are in
  the [comparison-baseline guide](guides/verification-baseline.md).

`--full` builds the Docker image and runs `docker-compose.verify.yml`. It mounts
`data/raw/`, `data/downloads/`, and `data/_legacy/` read-only, starts `data/interim/`,
`data/processed/`, `results/`, and the targets store empty, uses code baked into the
image, and disables runtime networking. Inside the container it runs
`Rscript scripts/run_targets.R all`, recreating geography and all analytical products from
the preserved source files.

At the end, the verifier prints its exit status, reproduction status, failed stages, and
log paths. Read both the outer `report.json` and the nested `report/report.json`: a
successful Docker connection or image build does not mean rebuilding, release tests, or
export succeeded. When a container R worker crashes, Linux cgroup counters
(`memory_events_before` / `memory_events_after` and `memory_peak_gb` in
`report/report.json`) indicate whether an out-of-memory kill occurred.

### Machine memory

The largest manuscript step, Bogotá's 20 km IDW, joins about 57,000 census units with 48
stations for every hour of a month in DuckDB. Two settings govern whether it fits:

- **Docker's memory.** On macOS and Windows, Docker Desktop allocates a fixed RAM share to
  containers (*Settings → Resources → Memory*). Set **at least 24 GB** and leave about
  8 GB for the operating system (more does no harm, though 32 GB was not faster). On
  Linux, containers use host RAM directly.
- **DuckDB's limit.** `idw_duckdb_mem_gb` in `config/analysis_settings.R` is `"auto"`:
  each IDW run takes machine/container RAM minus an 8 GB reserve for R (`DuckDB memory
  limit: 15 GB` with Docker at 24 GB) and spills to disk above that limit. Set a numeric
  value in `config/analysis_settings.R` to override it.

`verify.R --full` checks Docker memory before building and stops below
`required_docker_memory_gb` (`23`, since Docker Desktop at 24 GB reports ~23.4 GB). At
24 GB Docker RAM, full isolated rebuilds of revision `94bb08b` (1–4 December 2026) ran in
~2 hours and peaked at 22.8–23.0 GB with zero out-of-memory events; 16 GB is not enough
because R itself holds large census tables in memory (Bogotá's census has 9 million
records). Runs at other memory settings are logged in the
[implementation record](planning/implementation-record.md).

To archive a verified Docker image by its content digest rather than a mutable tag:

```sh
docker image inspect air-monitoring-verification:local --format '{{.Id}}'
docker save -o air-monitoring-tested-image.tar air-monitoring-verification:local
shasum -a 256 air-monitoring-tested-image.tar
```

## Results and manuscript export

[`config/paper_artifacts.csv`](../config/paper_artifacts.csv) maps each of the 128
selected manuscript files (117 figures + 11 tables) to its destination path and producer
script. Export only from a verified isolated run (`--source` names that run's folder;
omitting `--source` exports the local development `results/` tree):

```sh
RUN="data/verification/<verified-run-id>"   # e.g. 20261204T143130 on revision 94bb08b
PAPER="$HOME/paper_export"                  # local manuscript copy, or a new folder
Rscript tools/reproduction/export_paper.R --source "$RUN" --destination "$PAPER" --dry-run
Rscript tools/reproduction/export_paper.R --source "$RUN" --destination "$PAPER" --overwrite
Rscript tools/reproduction/check_manuscript.R doc/paper/paper_draft_part1.tex
```

The exporter validates the manifest, verifies copied-file SHA-256 hashes, and never edits
TeX or deletes unrelated files. `check_manuscript.R` reports absent includes and dynamic
TeX macros it cannot resolve (such as `part1_methods_appendix.tex`) for manual inspection;
it is not a full TeX compiler.

## Acceptance limits

An accepted release reproduction requires a fresh isolated run, declared and unchanged
inputs of record, a revision-matched reviewed baseline (including plot layers), a
page-by-page rendering review (`pdftoppm`), and a recorded independent researcher run.
Never fill review flags on another person's behalf, raise a row's `rounding_steps` without
a documented mathematical basis
([comparison-baseline guide](guides/verification-baseline.md#numerical-comparison-rule)),
or silently substitute newer provider inputs.

## Checks

```sh
Rscript tests/testthat.R --mode=synthetic
Rscript tests/testthat.R --mode=release
Rscript tools/reproduction/verify.R
```

- `--mode=synthetic` runs portable tests on small fixtures with no source data needed.
- `--mode=release` checks full-data contracts and treats missing local data as incomplete.
- `verify.R` (without `--full`) records local code and input inventories, test results,
  export status, and limitations without starting Docker.

## Manuscript pipeline

To build all manuscript outputs locally once preserved inputs are in `data/downloads/`:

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
(particulate screening records, imputation counts, and IT2 episodes compared by the
verifier).

Targets compares content hashes rather than timestamps, so reruns skip unchanged steps.
Build one stage or inspect what would rerun:

```sh
Rscript scripts/run_targets.R robustness
Rscript scripts/run_targets.R all --outdated
```

The temporal appendix reads the cleaned observed station partitions for `analysis_year`
(no imputation or satellite inputs required): `prepare_station_hourly.R` computes city-hour
PM2.5 means and `figure_station_temporal.R` draws the four ridgelines, the IT2 episode
figure, and `episodes_it2_<year>.csv` (missing hours break episodes; values ≥ 50 µg/m³
count toward IT2).

## Inspect the analysis in RStudio

Every manuscript step has a standalone recipe in `scripts/` calling the same functions as
the targets graph. Follow [Run order](guides/run-order.md) to run them one at a time.

For a quick walkthrough, open `Coding.Rproj` and then
`scripts/process_data/inputs/generate_distance_matrices.R`:

1. Run **Section I** to load functions, settings, and the eight geographic/station files.
2. Run **Section II** to compute `bogota_distances` (containing `station_matrix` and
   `geo_station_matrix`) via `compute_distance_matrices()` in
   `src/general_utilities/process_data/distances.R` using choices from
   `config/analysis_settings.R`.
3. Run **Section III** to save the Parquet matrices.

Other direct inspection entry points:

- **City processing (`scripts/process_data/inputs/process_<city>_data.R`):** exposes
  `station_locations`, `metro_<year>`, and `stations_<year>` before Section III saves
  GeoPackages. Large Arrow datasets (`pollution`) and file-backed census outputs
  (`census_2018[["collapsed"]]`) can be sampled lazily without loading everything into RAM:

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

If you do not have the preserved city inputs locally, start with the synthetic
[first-run guide](guides/first-run.md).

## The targets graph

`_targets.R` combines plain `tar_target()` modules from `config/targets/`, tracks files
and directory membership, and never downloads inputs or installs packages.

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

City stages can also be called manually through the city registry:

```r
source(here::here("src", "general_utilities", "base_utils.R"))
source(here::here("src", "city_specific", "registry.R"))
load_city_modules()
processed <- city_process("bogota")
geography <- city_process("santiago", steps = "geography")
```

Common stages are `geography`, `stations_filter`, `pollution_parquet`, and `census`
(prerequisites run automatically; inspect `city_processing_inputs("bogota",
city_cfg("bogota"))` for the stage input contract). Bogotá's main pipeline builds its 2018
geography and census; the 2005 inputs for legacy validation come from
`scripts/process_data/not_in_paper/legacy_validation/prepare_bogota_2005_inputs.R`.
Outlier datasets retain all years, and each IDW city/vintage target writes exposure and
census adults for its declared buffers.

## Development and acquisition

### Local R setup

Restore the locked R package library before running locally:

```r
renv::restore()
```

Use an R binary matching the restored library. On macOS arm64, this project's library uses
Framework R 4.6.1 (`/Library/Frameworks/R.framework/Versions/4.6/Resources/bin/Rscript`);
check `R.home()`, `Sys.which("Rscript")`, `.libPaths()`, and `sessionInfo()` in both
terminal and RStudio rather than upgrading packages to mask a binary mismatch.

### Interactive Docker Compose

```sh
docker compose up --build                               # live-code RStudio for development
docker compose --profile acquisition up --build         # development + Selenium for scraping
docker compose -f docker-compose.release.yml up --build # image-baked RStudio, read-only inputs
```

Pass `--build` whenever the code or Dockerfile changes (without it, Compose reuses its
last cached image). Copy `.env.example` to `.env` only for interactive RStudio settings;
keep NASA Earthdata and provider credentials outside the repository.

### Online acquisition

Online downloading is separate from analysis. Run the city download recipes in
`scripts/download_data/inputs/` with network access to save authorized provider files
under `data/downloads/`. Preserve `data/raw/`, `data/downloads/`, `data/_legacy/`, and
`renv.lock` as read-only inputs of record. File hashes record what local file was used;
they do not confer redistribution rights or certify equivalence to an unavailable earlier
provider version.

## Input preparation

City processing prepares geographic layers from preserved local archives with
`allow_download = FALSE` — missing sources fail with an actionable error instead of
contacting a provider or reusing stale derived layers.

For a clean rebuild:

1. Acquire authorized sources online into `data/downloads/`.
2. Preserve the downloaded files and their `.source.json` metadata/hashes.
3. Start from empty `data/interim/`, `data/processed/`, and `results/` directories (or use
   `verify.R --full`, which isolates them automatically).
4. Run city processing (or `scripts/run_pipeline.R`) offline.

Santiago's `censo2017` database and São Paulo's `censobr` population file are declared
local sources; never rely on an unmanaged package cache during processing.

### Acquire missing package/provider sources only

To preserve geographic and package-managed census sources without re-running station
downloads:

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

Declared additional sources under `data/downloads/`:

| Source | Preserved location under `data/downloads/` |
|---|---|
| Santiago 2017 ArcGIS responses | `santiago/metro_area/2017/GRAN_SANTIAGO_13_metro.geojson`, `GRAN_SANTIAGO_13_zonas.geojson`, `GRAN_SANTIAGO_13_count.json` |
| São Paulo 2010 weighting areas (unfiltered) | `sao_paulo/metro_area/sp_weighting_areas_2010.rds` |
| Santiago 2017 census database | `santiago/census/2017/censo2017.duckdb` |
| São Paulo 2010 population Parquet | `sao_paulo/census/2010_population.parquet` |

New acquisitions write `.source.json` sidecars recording provider, requested version,
acquisition timestamp, and SHA-256 (preserved cache copies record preservation time
separately; older archives without sidecars keep retrieval dates unknown). The verifier's
`preparation-inputs.csv` reports these geographic and census prerequisites.

## Dependency snapshots

`renv/settings.json` uses explicit snapshots with `snapshot.dev = TRUE`, so `DESCRIPTION`
`Suggests` (including `testthat`) enter `renv.lock`. Runtime dependencies remain in
`Imports`, `Depends`, and `LinkingTo`. Update `renv.lock` only via `renv`, reviewing
analytical package changes separately from test-only additions.

## Supporting analyses

These optional workflows stay outside the manuscript graph (every script's prerequisites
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

## Optional three-city specification sensitivity

The specification-sensitivity analysis for Bogotá, Santiago, and São Paulo reads frozen
derived inputs and never modifies or exports manuscript outputs:

```sh
# Freeze inputs, then run Designs A/B/C for all declared variants
Rscript scripts/process_data/specification_sensitivity/prepare_resolution_inputs.R
Rscript scripts/process_data/specification_sensitivity/estimate_resolution_sensitivity.R
Rscript scripts/tables_images/specification_sensitivity/figure_resolution_sensitivity.R

# Or run one declared variant via the separate specification targets graph
Rscript scripts/run_targets.R resolution_quintile_20km

# Primary Design A: IDW buffer x exponent grid, panel, variance decomposition, figures and descriptive tables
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
