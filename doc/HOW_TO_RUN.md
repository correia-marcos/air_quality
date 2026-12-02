# Run, verify and export

Navigation: [documentation index](README.md) · [first run](guides/first-run.md) ·
[data dictionary](reference/data_dictionary.md) · [resolution sensitivity](RESOLUTION_SENSITIVITY.md).

This is the operational guide for the repository. Infrastructure changes preserve methods;
the separately approved particulate quality holds change observed analytical eligibility.
See [particulate screening](reference/particulate_quality.md) for settings and review records.
Passing tests, a completed pipeline, reviewed numerical parity, and
independent researcher reproduction are different forms of evidence. Complete scientific
reproduction is not yet claimed.

## Development and acquisition

Restore the recorded R environment before running locally:

```r
renv::restore()
```

Use an R executable matching the restored library. The local audit used Framework R
4.6.1 with the existing R-4.6 aarch64 project library; a Homebrew R attempt failed loading
data.table. Its root cause is unresolved. Record `R.home()`, `Sys.which("Rscript")`,
`.libPaths()` and `sessionInfo()` in both terminal and RStudio. A deliberate diagnostic
using `Rscript --vanilla` and `R_LIBS_USER` is recorded separately from normal renv startup;
do not upgrade dependencies to hide a binary mismatch.

Use `docker compose up --build` for interactive RStudio server with live code. Run
`docker compose --profile acquisition up --build` when a download script needs Selenium.
The release Compose file starts interactive RStudio from code baked into the image:

```sh
docker compose -f docker-compose.release.yml up --build
```

`--build` brings the image up to date with the current folder; unchanged steps come from
Docker's cache. Without it, Compose reuses the image it built last, however old. Both
containers keep their own targets store in `_targets_docker/` (see
[The targets graph](#the-targets-graph)).

Copy `.env.example` to `.env` only for interactive RStudio configuration. Keep Earthdata
and other source credentials outside the repository. The batch verifier needs neither
credentials nor Selenium.

Acquisition is a deliberate, online first step. Use the relevant script in
`scripts/download_data/`, retain the authorized source files in `data/downloads/`, and record
provider, requested year/version, retrieval date and checksum. Preserve `data/raw/`,
`data/downloads/`, `data/_legacy/`, and `renv.lock`; do not regenerate or overwrite them as
a routine processing step.

Some inputs have restricted access, laboratory-only availability, or non-redistributable
licenses. File hashes identify the local input used; they do not establish public access,
provider provenance, or scientific equivalence to an unavailable historical version.

## Input preparation

Each city processing script first prepares the geographic layers it consumes from declared
local sources. Processing passes `allow_download = FALSE`: it must report a missing source and
the acquisition route instead of contacting a provider or accepting an old generated layer.
The geographic definitions remain the city modules' responsibility, including their current
years, identifiers, clipping, CRS transformations, and membership rules.

For a clean run:

1. Acquire all authorized sources online through the existing acquisition functions.
2. Preserve the downloaded files and record their metadata and hashes.
3. Start with empty `data/interim/`, `data/processed/`, and `results/` directories.
4. Run the city processors; they regenerate geography and the downstream products from local
   sources.

Santiago's package-managed census database and São Paulo's package-managed census data are
also declared inputs. Their source copies must be available locally; any writable database
working copy belongs in `data/interim/`. Do not rely on an installed package cache or runtime
download during processing or verification.

If an historical provider version is unavailable, do not treat a newly retrieved version as
equivalent without scientific review. Existing geographic intermediates may aid comparison but
do not replace the source-based preparation step.

### Acquire the missing package/provider sources only

After loading the download configuration and the relevant city module, the calls below
preserve sources without running the station-download workflow. For example:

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

These calls contact providers when sources are absent. For historical replication, supply the
reviewed `version` to `santiago_acquire_census_2017(version = ...)`; the default uses the
package provider default and does not establish equivalence to an old run. Existing source
copies are reused. Refreshing them requires explicit `overwrite_source` (geography) or
`overwrite` (census). Bogotá, CDMX and the other geographic archives are acquired by the
geography sections of their existing download scripts, using each city's configured paths.

An existing unfiltered package-cache file can instead be preserved explicitly, without any
download. Identify its release and retain its provenance before treating it as a replication
input:

```r
santiago_acquire_census_2017(local_source = "/path/to/censo2017_duckdb_v155.sql")
sao_paulo_acquire_census_2010(local_source = "/path/to/2010_population_v0.5.0.parquet")
```

These helpers verify the original and copied SHA-256 hashes. Their sidecars distinguish the
local preservation date from the unknown original provider retrieval date. They do not certify
that a cached file produced a historical manuscript result.

The declared additional sources are:

| Source | Preserved location under `data/downloads/` |
|---|---|
| Santiago 2017 ArcGIS responses | `santiago/metro_area/2017/GRAN_SANTIAGO_13_metro.geojson`, `GRAN_SANTIAGO_13_zonas.geojson`, `GRAN_SANTIAGO_13_count.json` |
| São Paulo 2010 weighting areas before metro filtering | `sao_paulo/metro_area/sp_weighting_areas_2010.rds` |
| Santiago census before project filtering | `santiago/census/2017/censo2017.duckdb` |
| São Paulo population before project filtering | `sao_paulo/census/2010_population.parquet` |

New acquisitions write `.source.json` sidecars with provider, requested version, acquisition
time and SHA-256. Preserved cache copies record preservation time separately. Older archives
without sidecars retain their original files; their retrieval
dates are not invented. The verifier's `preparation-inputs.csv` reports these geographic and
package-managed census prerequisites; it is not an exhaustive analytical-input certification.
Use the isolated verifier to create fresh derived directories without deleting existing work.

## Inspect the analysis in RStudio

The [run order](guides/run-order.md) lists every manuscript recipe in the order to run
them one at a time. To start with one recipe, open `Coding.Rproj`, then
`scripts/process_data/inputs/generate_distance_matrices.R`.
Section I shows the source functions, shared settings and eight geographic input files.
Run those lines to create the station and geographic `sf` objects. Section II makes four
calls to `compute_distance_matrices()`; each result has `station_matrix` and
`geo_station_matrix` tables. Section III saves those results in the same order.

For Bogotá, inspect `bogota_stations_2018_sf`, `bogota_metro_2018_sf`, and then
`bogota_distances$geo_station_matrix`. The calculation is defined in
`src/general_utilities/process/distances.R`; the method choices are named in
`config/analysis_settings.R`. No targets cache or registry lookup is needed.

The saved station matrix feeds outlier detection; the geographic matrix feeds IDW.
Both are written under `data/processed/distances_matrices/bogota_2018/`, with the same
structure for the other contexts. See the [small first-run example](guides/first-run.md)
if you do not have the prepared city inputs. The
[complete workflow inventory](planning/remaining-work.md) is a maintainer reference.

The four city-processing scripts follow the same three-section layout. For example,
`process_bogota_data.R` exposes `station_locations`, `metro_2018`, and `stations_2018`.
Section III saves the spatial objects. Pollution and census functions write during
processing; their returned `pollution` and `census_2018` objects remain available.
The 20 km station radius and UTC processing timezone are named in each city's configuration.
All declared sources must be present; processing never downloads missing files.

For Bogotá, `download_bogota_data.R` acquires the geographic source files.
`process_bogota_data.R` lists their paths in Section I, calls
`bogota_prepare_metro_area()` in Section II, and saves the three layers in Section III.
The download recipe prepares one temporary footprint for its source-region diagnostic;
it does not write the processing workflow's geographic products.
The other cities follow the same acquisition/preparation split. Geographic preparation
reads explicit local sources and returns spatial objects; saving is a separate call.
For the optional administrative-commune Santiago boundary, run
`Rscript scripts/process_data/not_in_paper/supporting/prepare_santiago_alternative_geography.R`.
This does not rebuild manuscript inputs or start acquisition.

Other inspection routes still awaiting simplification:

- Analysis: inspect missingness and station-count objects in `compute_descriptive_tables.R`,
  and `estimates_by_buffer` in `estimate_exposure.R`.
- Figures: inspect input tables and the named plot collections in `figure_station_scatter.R`.
- Optional specification sensitivity: the robustness recipe keeps every declared variant's
  city tables in `robustness[[id]][[city]]`; the Design A grid recipe exposes
  `sample_ids`, `contrasts`, `decomposition` and `checks`. Input checks never refresh
  manuscript inputs.
- Validation: `compare_bogota.R` exposes comparison objects; `bogota_report.qmd` reads named
  artifacts in narrative chunks. Missing comparison files remain pending evidence.

After running Bogotá's pollution function, `pollution` is already an Arrow Dataset.
To inspect a few rows without loading the whole dataset:

```r
preview <- pollution |>
  dplyr::filter(year == 2023L) |>
  utils::head(10L) |>
  dplyr::collect()
```

Likewise, read a saved census summary using its returned path when you need it:

```r
census_2018_summary <- arrow::read_parquet(census_2018[["collapsed"]])
```

Functions that write while processing say so in their contract. Do not rerun a whole recipe
merely to inspect an existing file. Use the visible reading calls with existing products.
Actual RStudio walkthroughs and full scientific parity remain acceptance requirements.

## Manuscript pipeline

From the repository root, after inputs are available:

```sh
Rscript scripts/run_pipeline.R
```

In RStudio, `source(here::here("scripts", "run_pipeline.R"))` does the same. It builds the
targets graph declared in `_targets.R`, whose modules are in `config/targets/`: city
processing, the core station/census analysis, station-only hourly preparation, manuscript
figures and tables, the reported robustness checks (the 5 km buffer, the individual-level
regression and the three education groups, in `scripts/*/robustness/`) and `verification_records` (each
city's particulate screening, the imputation counts and the IT2 episodes, which the
verification registry compares but no figure or table reads). Station counts,
missingness, census summaries, exposure tables and figure inputs have named data targets.

Targets reruns only the targets whose code, settings or input files changed since the last
build. It compares file contents, so a newer timestamp alone reruns nothing. Each recipe in
`scripts/` still runs on its own and calls the same functions as its targets, so a reader
can follow one analysis line by line. Run one stage, or list what would rerun:

```sh
Rscript scripts/run_targets.R robustness
Rscript scripts/run_targets.R all --outdated
```

Distance targets separate input reading, calculation and file writing. For example,
`bogota_2018_distance_matrices` stores the computed tables and `bogota_2018_distances`
owns the two Parquet files. The `distances` selection still requests all four contexts.
The graph retains upstream city preparation: an existing derived file alone
does not bypass missing preserved sources in a fresh targets run.

The temporal appendix uses the cleaned observed station partitions, filtered by
`analysis_year`. `prepare_station_hourly.R` exposes four city-hour summaries, reporting-station
counts and small Parquet checkpoints. `figure_station_temporal.R` produces the four ridgelines,
the IT2 episode figure and its underlying episode CSV. Missing hours break episodes; equality
at 50 is included. No imputation or satellite input is required. The stored UTC-labelled
convention is retained; source-timezone methodology remains a separate review.

## Supporting analyses

These workflows stay outside the manuscript graph. The inventory records each one's direct
command and prerequisites, including resolution, manual diagnostics and legacy validation.

Satellite comparisons need their additional MERRA-2/NASA inputs and the station-hourly
checkpoints of the manuscript build. Run, in order:

```sh
Rscript scripts/process_data/not_in_paper/satellite/generate_panel_air_quality_merra2.R
Rscript scripts/process_data/not_in_paper/satellite/prepare_station_temporal.R
Rscript scripts/process_data/not_in_paper/satellite/process_merra2_panels.R
Rscript scripts/tables_images/not_in_paper/satellite/figure_merra2_vs_stations.R
Rscript scripts/tables_images/not_in_paper/satellite/figure_aerosol_composition.R
```

This prepares optional aerosol panels with current generated city geography and joins them
to the station-hourly checkpoints. It adds country/NASA comparisons, satellite
correlations, aerosol figures, thermal-inversion comparisons, and grid illustrations. It is
supporting analysis, not part of the manuscript.

Context maps are also optional: after the manuscript build, run
`Rscript scripts/tables_images/not_in_paper/supporting/figure_study_area_maps.R`. Its Stadia
basemap may require online access and credentials; these unselected figures are outside
offline manuscript verification. Legacy comparison runs `prepare_bogota_2005_inputs.R`, then
`compare_bogota.R`, both in `scripts/process_data/not_in_paper/legacy_validation/`, with
their separate authorized legacy inputs.

Santiago with the 2024 census communes is not in the paper. After the manuscript build, run
`process_santiago_2024_data.R` and `estimate_santiago_2024_exposure.R` (in
`scripts/process_data/not_in_paper/santiago_2024/`), then `figure_santiago_2024_exposure.R`
(in `scripts/tables_images/not_in_paper/santiago_2024/`). They build the 2024 communes and
census, their distances, IDW and exposure tables
(`data/processed/idw_regressions/santiago_2024/`) and six figures. They need the preserved
2024 census cartography and census archive, and the main Santiago products.

## Checks

```sh
Rscript tests/testthat.R --mode=synthetic
Rscript tests/testthat.R --mode=release
Rscript tools/reproduction/verify.R
```

Synthetic mode runs portable checks. Release test mode treats missing full-data requirements as
incomplete. `verify.R` records local code and input inventories, checks, export status, and
known limitations; it is not a clean-room reproduction claim.

## Isolated batch verification

```sh
Rscript tools/reproduction/verify.R --full
```

`--full` builds the image and invokes `docker-compose.verify.yml`. The verifier mounts
`data/raw/`, `data/downloads/`, and `data/_legacy/` read-only; starts generated directories
and the targets store empty; uses image-baked code; and disables runtime networking. It
builds the manuscript graph with `Rscript scripts/run_targets.R all`, recreating geography
and derived products from the declared source copies.

The verifier prints its exit status, reproduction status, failed stages and log paths.
It also reports failures from the nested container report. Read the outer `report.json`
and `report/report.json`: a successful Docker connection or image build does not establish
that rebuilding, release tests or manuscript export completed. Detailed output remains in
the stage logs. The [14 October verification record](planning/migration-verification-20261014.md)
describes the current CDMX census repair and pending acceptance work.

The verifier reports missing prerequisites before expensive stages where possible. It records
the supplied code revision and patch separately from the container's code inventory; it only
queries Git when repository metadata is present. A failed stage, missing source, skipped
required check, incomplete manuscript inspection, or missing reviewed baseline remains a
failure or limitation in the report.

If a container R worker crashes, its stage record includes `memory_events_before` and
`memory_events_after` when Linux cgroup counters are available. An increase in `oom_kill`
supports a container memory-limit kill; the generic callr crash message alone does not.
These counters describe the container rather than an individual R process. The summary
says when a stage was killed for memory, and prints the container's peak memory
(`memory_peak_gb` in the rebuild stage of `report/report.json`). For the current
human-run Docker command and pending acceptance work, see
[the continuation handoff](planning/migration-continuation-20261008.md).

### Machine memory

The largest manuscript step, Bogotá's 20 km IDW, joins about 57,000 census units with 48
stations for every hour of a month in DuckDB. Two settings decide whether it fits:

- **Docker's memory.** On macOS and Windows, Docker Desktop gives containers a fixed share
  of the computer's memory (Settings → Resources → Memory). Give it as much as the
  computer can spare, leaving about 8 GB for the operating system: 48 GB on a 64 GB machine.
  On Linux, containers use the machine's memory directly. The repository cannot change
  this setting.
- **DuckDB's limit.** `idw_duckdb_mem_gb` in `config/analysis_settings.R` is `"auto"`:
  every IDW run takes the memory of the machine or container minus 8 GB left for R, and
  DuckDB spills to disk above it. The log prints the limit used (`DuckDB memory limit:
  40 GB`). Set a number to override it; the same setting applies to runs outside Docker.

`verify.R --full` prints Docker's memory before building the image and records it as
`docker_memory_gb` in `report.json`. It stops before the build if Docker has less than
`required_docker_memory_gb` in `tools/reproduction/verify.R`, which is 23: Docker reports
memory as the virtual machine's total, so Docker Desktop set to 24 GB reports 23.4 GB.
A run's recorded peak is not the minimum, because DuckDB fills whatever "auto" limit it is
given; only a run with less memory can lower the requirement.

Docker Desktop at 24 GB is the smallest setting tested that works. The run of 1 December
2026 (DuckDB at 15 GB) rebuilt the graph in 2 h 0 min and peaked at 22.75 GB, with no
out-of-memory events; at 32 GB (DuckDB at 23 GB) the rebuild took 1 h 54 min to 2 h 4 min.
16 GB is not enough. R and the rest use at least 5.9 GB beside DuckDB (measured at 47 GB
on 15 November 2026), hence the 8 GB reserve. The DuckDB steps can run under a small limit
by spilling to disk, more slowly, but several R steps hold large tables in memory
(Bogotá's census has 9 million person records). The runs at other settings are in the
[implementation record](planning/implementation-record.md).

Keep a tested image by identity rather than mutable tag:

```sh
docker image inspect air-monitoring-verification:local --format '{{.Id}}'
docker save -o air-monitoring-tested-image.tar air-monitoring-verification:local
shasum -a 256 air-monitoring-tested-image.tar
```

Record the image identifier and checksum with the code revision/patch, lockfile hash,
installed package/system-library versions, declared input inventory, run report, numerical
comparisons, and rendering review.

## Results and manuscript export

`config/paper_artifacts.csv` maps each selected product to its unchanged manuscript path and
producer script. Export only to an authorized local manuscript copy. The paper's figures
and tables come from a verified isolated run, whose folder holds the `results/` tree built
in the image; `--source` names that folder. Without it, the exporter copies the local
`results/`, which is for development:

```sh
RUN=data/verification/20261124T173721   # a run that matched the reviewed baseline
Rscript tools/reproduction/export_paper.R --source "$RUN" --destination /your/local/paper --dry-run
Rscript tools/reproduction/export_paper.R --source "$RUN" --destination /your/local/paper --overwrite
Rscript tools/reproduction/check_manuscript.R doc/paper/paper_draft_part1.tex
```

Producer scripts are checked in the repository, since a run folder holds outputs only.

The exporter validates the manifest, checks copied-file hashes, and never edits TeX or deletes
unrelated manuscript files. The scanner reports absent includes and dynamic constructs; it is
not a TeX interpreter. Complete compilation and rendering of the manuscript, including
`data_appendix.tex`, require recorded review.

## Acceptance limits

An accepted scientific reproduction still needs a fresh isolated run, declared and unchanged
inputs, revision-matched numerical baselines (which include the data each figure draws),
a rendering review, and a recorded independent researcher run. Do not fill comparison or review evidence on another person's
behalf, manufacture a baseline, raise a row's `rounding_steps` without recording the reason
(see [Numerical comparison rule](#numerical-comparison-rule)), or substitute newer inputs
silently.

## Dependency snapshots

`renv/settings.json` keeps explicit snapshots and enables `snapshot.dev`, so the project's
`Suggests` (including testthat) enter the lockfile. Required dependency fields remain
`Imports`, `Depends`, and `LinkingTo`; adding `Suggests` globally would also pull optional
packages from downstream dependencies. Dependency changes use renv, with analytical versions
reviewed separately from the testing additions.

## The targets graph

The graph uses the same reusable transformations as the recipes, tracks files and directory
membership, and never downloads inputs or installs packages. Restore the full project
environment before execution; installing `targets` alone is insufficient. Changing one
function, one setting or one input file reruns only the targets that depend on it. Its
acceptance against the earlier Make route is in the
[implementation record](planning/implementation-record.md).

```sh
Rscript scripts/run_targets.R bogota_geography   # one target and its prerequisites
Rscript scripts/run_targets.R all                # the same build as run_pipeline.R
Rscript scripts/run_targets.R all --outdated     # list what would rerun, without running
```

Each place that runs the graph keeps its own store. On your computer it is `_targets/`.
The development and release containers share `_targets_docker/`, which they see as
`_targets/`. The verification service starts a fresh store in each run folder. targets
records full file paths, and inside a container the project sits at `/air_monitoring`, so a
store built in one place would look entirely out of date in the other. The data and
results folders are shared, though: after a build in a container, the next build on your
computer reruns the targets whose files the container rewrote (Linux and macOS write
slightly different bytes for the same results), and the other way round.
`AIR_TARGETS_STORE` overrides the store location, not the data/output roots. Selecting a
different store does **not** isolate data writes; use verification Compose for comparison
runs.
The complete graph requires canonical data roots because downstream analytical readers use
that layout. A noncanonical city output root is rejected; manual city wrappers can use separate
configured roots for city-level comparisons.

The four manual interfaces are complete:

```r
source(here::here("src", "general_utilities", "base_utils.R"))
source(here::here("src", "city_specific", "registry.R"))
load_city_modules()
processed <- city_process("bogota")
geography <- city_process("santiago", steps = "geography")
```

Common stages are `geography`, `stations_filter`, `pollution_parquet`, and `census`; prerequisites
run first. `inputs = NULL` resolves configured local sources. An explicit input list overrides
whole named stages; inspect `city_processing_inputs("bogota", city_cfg("bogota"))` for the shape.
Bogotá builds only its 2018 geography and census here; the 2005 inputs of the legacy validation
come from `scripts/process_data/not_in_paper/legacy_validation/prepare_bogota_2005_inputs.R`.
Missing inputs fail preflight,
and required stage failures stop processing. Results contain named path vectors for every stage.
Reusable transformation functions retain manageable data returns and named local inspection
points. Writers return paths; large partitioned datasets are reopened by their consumers.

The graph keeps pollution years together and serializes each city/vintage's IDW buffers and
income reuse. It includes imputation, descriptions, scatter inputs and observed station-hourly inputs.
Optional resolution, acquisition, context maps, satellite comparison and validation retain their
existing entry points. Frozen resolution inputs are not regenerated by this graph.

The public development record in `doc/planning/targets-migration.md` lists acceptance gaps and
model responsibility; that planning file is deliberately excluded from runtime images.

## Optional three-city specification sensitivity

The specification-sensitivity analysis for Bogotá, Santiago and São Paulo runs from frozen
derived inputs and never invokes or exports the manuscript workflow:

```sh
# Freeze the inputs, then designs A/B/C for every declared variant
Rscript scripts/process_data/specification_sensitivity/prepare_resolution_inputs.R
Rscript scripts/process_data/specification_sensitivity/estimate_resolution_sensitivity.R
Rscript scripts/tables_images/specification_sensitivity/figure_resolution_sensitivity.R
# One declared variant, with its prerequisites
Rscript scripts/run_targets.R resolution_quintile_20km
# Primary Design A: IDW buffer x exponent grid
Rscript scripts/process_data/specification_sensitivity/estimate_idw_specification_grid.R
Rscript scripts/process_data/specification_sensitivity/estimate_design_a_grid.R
# Panel, variance decomposition and grid figures
Rscript scripts/process_data/specification_sensitivity/build_specification_panel.R
Rscript scripts/process_data/specification_sensitivity/estimate_specification_variance_decomposition.R
Rscript scripts/tables_images/specification_sensitivity/figure_design_a_grid.R
```

The recipes read no options; the variants (IDW buffer × education grouping) are declared
in `config/analysis_settings.R` as `resolution_specifications`. The panel's parity check
reads the 3 and 20 km variants. Undeclared values run with
`Rscript tools/explore/run_resolution_sensitivity.R --run-id=<id> --buffer-km=<km>
--grouping=<g>`, which writes only to `data/exploration/<id>/`. Scripts,
functions and outputs are mapped in
[the folder README](../scripts/process_data/specification_sensitivity/README.md);
definitions, outputs and limitations are in [RESOLUTION_SENSITIVITY.md](RESOLUTION_SENSITIVITY.md).

## Prepare a comparison candidate

The comparison registry (`config/verification_comparisons.csv`) has one row for every
product the verifier scans. `verification_product_paths()` scans every Parquet and CSV file
under `data/processed/`, the GeoPackages under `data/interim/geospatial_data/`, the station
CSVs under `data/interim/monitoring_stations/` and every table under `results/tables/`.
Two kinds of file are left out because they cannot match a baseline by design. The input
fingerprints (`_audit/input_partitions.csv`) record file bytes. The export inventory
(`data/processed/paper/`) records absolute paths and the PDFs' checksums. Every run reports
any other product without a row as "Uncompared analytical products", including a run
without a baseline.

Results are compared at three levels:

| Level | What is compared | Rule |
|---|---|---|
| Tables and TeX | Counts, identifiers and literal manuscript tables | Exact |
| Data and plot layers | Every double, including the data each figure draws | The bound below |
| Rendering | PDF pixels of two runs of the same image | Human review |

The plot layers are written inside the run by `plot_layer_records`
(`write_plot_layers()`, one file per plot target in `data/processed/plot_layers/`). The
target builds each stored plot with `ggplot2::ggplot_build()` under the paper theme, as the
writers do before `ggsave()`. ggplot2 takes default sizes and colours from the active
theme, so the records hold the numbers on the page: densities, fitted lines, positions and
colours. Each map geometry becomes a SHA-256 hash and a bounding box per feature, the
geometry rule of the GeoPackage comparisons. The one panel grid,
`results/figures/temporal/exceedance_shares.pdf` (not in the paper), keeps its panels as
images, so only their positions are recorded.

Rows without keys are compared as wholes. A TeX row compares literal lines. A table without
a unique key, such as the person-level census records where two people can share every
recorded attribute, is sorted on all its columns and must be identical. Baseline filenames
are relative to `AIR_BASELINE_ROOT` (default `data/verification/baseline`), mounted
read-only as `/baseline` in the verifier.

### Numerical comparison rule

Reruns can differ in the last bits of a double. DuckDB adds numbers in a different order on
each multithreaded run, and another machine may use wider accumulators or another math
library.

The verification container removes most of these sources. Its image fixes the operating
system (Linux), the system libraries that handle geography (GDAL, GEOS, PROJ), R itself and
every R package (`renv.lock`), so a rerun on another computer uses the same software. Two
sources remain outside its control:

- **The processor.** Docker builds the image for the computer's own architecture (arm64 on
  Apple-silicon Macs, x86-64 on most other machines). Additions and multiplications round
  the same way on both, but math functions such as `exp()` or `^` may differ in the last
  bit.
- **DuckDB's summation order.** DuckDB splits a sum across threads and adds their partial
  results in the order the threads finish, which the operating system decides while the
  query runs. This is not random-number generation, so no seed controls it, and two runs
  in the same container can differ in the last bits. A single thread would fix the order
  but ran about 1.3 times slower in a benchmark, so the rule below tolerates it instead.

A registered double column passes when

```text
|new - baseline| <= 2 * gamma_m * S,   gamma_m = m * u / (1 - m * u),   u = 2^-53
```

where `m` (`rounding_steps` in the registry) counts the rounding steps on the longest chain
from the declared inputs to the column. A sum of k terms, added in any order, lies within
`gamma_(k-1)` of its exact value relative to the sum of the magnitudes, and relative errors
along a chain add (Higham 2002, *Accuracy and Stability of Numerical Algorithms*, sec. 3.1
and ch. 4). Two runs therefore differ by at most twice that. The scale `S` is set by the
registry's `bound_scale`:

- `value`: `S` is the baseline value itself. For chains of nonnegative terms the sum of
  the magnitudes equals the value, so the bound is proven. Pollutant values are
  nonnegative because the quality screen excludes negative readings.
- `column`: `S` is the column's largest baseline magnitude. Signed or model-based outputs
  (regressions, imputation predictions) can come close to zero through cancellation, where
  a bound relative to the value would fail on correct code.

Integers, counts, dates, identifiers and missingness compare exactly; `rounding_steps = 0`
requires equality. Hours above a WHO target are counts too. The IDW counts an hour when its
value is at or above the target minus that value's rounding bound (`gamma_(2k+1)` for k
stations), so an hour exactly at a target counts on every run and machine
(`aggregate_idw_exposure()`, threshold ties).

Counting: a sum of k terms counts k - 1, and each product, division, square root, decimal
parse or unit conversion counts 1. Each projected distance counts 10, which holds only
when both runs use the same projection and geometry libraries. On 17 November 2026,
distances from the image (PROJ 9.4.0, GEOS 3.12.1) and from macOS (PROJ 9.5.1, GEOS
3.13.0) differed by up to 1.1e-11 relative, and Bogotá's IDW exposure then exceeded its
bound by up to four times. Compare a baseline only with runs that use the same spatial
libraries, such as runs from the same image. Each row's
`rounding_steps_basis` gives its formula and counts:

| Product | m | Scale | Status |
|---|---|---|---|
| Observed station values | 2: parse and one conversion; Bogotá 35, whose hours average up to 2 exports and 30 intervals, and every chain from them adds 33 | value | Proven |
| City hourly PM2.5, mean over k stations | k + 2 | value | Proven |
| Ratios and means of integer counts | 1 or 2 | value | Proven |
| IDW exposure, k stations | 2k + 779: weights, 744 hours a month, 12 months | value | Proven |
| Station context, N persons in one unit, G units | 4N + 2G + 6 | value | Proven |
| Imputation predictions | 18514 + 4k: 8,760 fitted hours, 2k + 496 coefficients | column | Screen |
| Exposure regressions | Outcome chain twice, person sums and cells | column | Screen |
| Group means and coverage, N persons | Outcome chain + 2N; population shares N | value | Proven |
| Projected distances | 10 | value | Same spatial libraries |
| Map layers and GeoPackages | 0: geometry hash and copied coordinates | value | Exact |
| Plot layers of a density, n values | Input chain + 2n + 7 (bandwidth) + n (binning) + 33 | column | Screen |
| Plot layers of a fitted line, n points | Input chain twice + 2n + 15 | column | Screen |

For regressions and imputation predictions the count covers only their sums, while an
estimator can magnify input differences by its condition number (Higham 2002, ch. 20);
there the bound is a strict screen.
A failure calls for investigation. Two legitimate causes are such magnification and an
hour count that flips because an hourly value sits exactly on a threshold. If the cause is
legitimate, raise that row's `rounding_steps` and record the reason and the observed
difference in `rounding_steps_basis`. The verifier writes each column's largest absolute
difference, largest scaled difference and bound to `report.json`.

The worst-case bound is used because it needs no assumption about the rounding errors.
Higham and Mary (2019, *SIAM J. Sci. Comput.* 41(5), A2815–A2835) give a tighter
probabilistic bound, proportional to the square root of n times u, but it assumes
independent, mean-zero rounding errors, and they show it can fail for large nonnegative
sums such as the IDW averages. Observed differences sit far below the worst case: refreshing
the specification-sensitivity tables on 29 October 2026 moved Bogotá values by at most
1.24e-14 of each column's scale, about 112u.

A baseline comes from an isolated run, so later runs of the same image compare against
the same software. The verifier accepts a reviewed baseline only for runs of the same
revision and code identity (`candidate_revision` and `candidate_code_sha256` in
`baseline-review.json`). A commit between the candidate run and the confirming run, even
one to documentation, breaks the match, and so does a run with uncommitted changes.
Commit everything first, including registry rows and bounds, and commit nothing until the
confirming run has finished:

1. **Candidate run.** Run `verify.R --full` on the committed revision. While the previous
   baseline is installed it exits with status 1: products differ where the analysis
   changed, and that baseline's review names another revision. Its findings must not list
   "Uncompared analytical products"; if they do, register those products in
   `config/verification_comparisons.csv`, commit, and run again.
2. **Snapshot.** Copy the run's registered products, code inventory and hashes; every
   approval flag is written as false. The tool refuses an occupied destination, a run that
   lacks a registered product and a run that lists unregistered products.

   ```sh
   RUN=data/verification/<candidate run>
   Rscript tools/reproduction/prepare_baseline.R --source "$RUN" \
     --destination data/verification/baseline-candidate-<date>
   ```

3. **Review.** A human reviews input identifiers and station membership, numerical
   criteria, missingness, plot layers and scientific claims, then fills `human_reviewed`,
   `reviewer` and `baseline_revision` (the candidate's revision) in the candidate's
   `baseline-review.json`. Do not relabel an unreviewed snapshot as an accepted baseline.
4. **Install.** Keep the previous baseline beside the new one:

   ```sh
   mv data/verification/baseline data/verification/baseline-<previous date>
   mv data/verification/baseline-candidate-<date> data/verification/baseline
   ```

5. **Confirming run.** Run `verify.R --full` again on the same revision. Every registered
   comparison must pass; the only finding left is "Rendering review is incomplete".
6. **Rendering review**, between the candidate run and the confirming run (below). Then
   export the paper from the confirming run (see the export commands above).

Rendering is reviewed between two runs of the same image (the baseline's and a later one).
Rasterise each run's `results/figures/` PDFs with the same Poppler `pdftoppm` version and
resolution. Record the version, the resolution and the share of differing pixels per page,
then set `rendering_reviewed`. Pixels are a check on drawing, not numerical evidence; the
numbers are in the plot layers.
