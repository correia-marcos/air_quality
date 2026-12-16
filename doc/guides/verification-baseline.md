# Comparison baseline

Navigation:

- Looking for the main operational commands to run, verify, or export? Go to [run, verify, and export](../HOW_TO_RUN.md)
- Unsure about a repository term (*baseline*, *isolated run*, *plot layers*)? Check the [glossary](../reference/glossary.md)
- Need the history of past baselines and verification runs? Read the [implementation record](../planning/implementation-record.md)
- Feeling lost? Go back to the [documentation index](../README.md)

A baseline is a human-reviewed snapshot of every registered table, dataset, and figure's
plotted data from one isolated run. Once checks and manuscript revisions conclude, the
installed baseline represents the vetted results reported in the paper — `verify.R --full`
compares every rebuild against it
([isolated batch verification](../HOW_TO_RUN.md#isolated-batch-verification)), and
`tools/reproduction/export_paper.R` requires a passing verified run before delivering
files to the manuscript.

This maintainer guide explains **what** is compared, **why** the rounding rule is derived
from floating-point arithmetic, and **how** to review, install, and archive a release
baseline. The baseline itself lives in `data/verification/baseline/`, which Git does not
track.

## What the verifier compares

The comparison registry (`config/verification_comparisons.csv`) has one row for every
product the verifier scans. `verification_product_paths()` scans every Parquet and CSV file
under `data/processed/`, the GeoPackages under `data/interim/geospatial_data/`, the station
CSVs under `data/interim/monitoring_stations/` and every table under `results/tables/`.
Two bookkeeping artifacts under `data/processed/` are deliberately excluded because they
cannot match across runs by design, even when every scientific number is identical:

- **Input byte fingerprints (`_audit/input_partitions.csv`):** Written during outlier
  cleaning (`pollution_input_identities()`), this file stores a SHA-256 hash of the raw
  bytes of each city-year interim Parquet file. Because multithreaded DuckDB/Arrow queries
  can write Parquet rows in a different order across runs, those raw-byte hashes change
  even when the logical rows and values are identical. The verifier skips this byte log
  and compares the actual analytical data values instead.
- **Staged manuscript export copies (`data/processed/paper/`):** At the end of `_targets.R`,
  `prepare_paper_export()` stages copies of the 128 manuscript files here alongside
  `export-manifest.csv`. That manifest records machine-specific absolute paths (for
  example `/air_monitoring/...` inside Docker vs your local path) and raw byte checksums
  of rendered PDFs (whose metadata bytes can vary across runs). Every underlying `.tex`
  table (`results/tables/`) and every figure's plotted data (`data/processed/plot_layers/`)
  is still compared in the 330 registered checks.

Every run reports any other product without a row as "Uncompared analytical products",
including a run without a baseline.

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

## Numerical comparison rule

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

## Making a new baseline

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

3. **Review**, as in [Reviewing a candidate](#reviewing-a-candidate). Do not relabel an
   unreviewed snapshot as an accepted baseline.
4. **Install.** Keep the previous baseline beside the new one:

   ```sh
   mv data/verification/baseline data/verification/baseline-<previous date>
   mv data/verification/baseline-candidate-<date> data/verification/baseline
   ```

5. **Confirming run.** Run `verify.R --full` again on the same revision. Every registered
   comparison must pass; the only finding left is "Rendering review is incomplete".
6. **Rendering review**, between the candidate run and the confirming run (below). Then
   export the paper from the confirming run
   ([export commands](../HOW_TO_RUN.md#results-and-manuscript-export)).

## Reviewing a candidate

The reviewer checks the candidate run against the previous baseline and the paper. Every
difference from the previous baseline must trace to a recorded change of code or input.

| Check | Where | Pass |
|---|---|---|
| The run finished | `report/report.json`: `stages`; `report/tests.log` | Every stage exits 0; no test fails |
| Clean code | `working-tree.patch` in the run folder; `candidate_revision` | The patch is empty; the revision is the intended commit |
| Same inputs | `report/inputs.csv` of this run and of the previous baseline's run | Same files and hashes, or each change recorded |
| Same stations | The `geography_*` comparisons in `report/report.json` | Pass, or each change recorded |
| Differences explained | The failing comparisons in `report/report.json` | Each belongs to a change in the [implementation record](../planning/implementation-record.md); the others pass |
| Results make sense | Group shares, regression tables, missingness tables | Shares match the [data dictionary](../reference/data_dictionary.md); gaps have plausible signs and sizes |
| Figures | The run's `results/figures/` | Each figure draws what its caption says |
| Manuscript | `Rscript tools/reproduction/check_manuscript.R doc/paper/paper_draft_part1.tex` | No missing artifact; numbers quoted in the text match the tables |

Then edit the candidate's `baseline-review.json`. Leave the fields that
`prepare_baseline.R` wrote (`candidate_revision`, `candidate_code_sha256`, `source_run`,
`image`, `baseline_sha256`, `created_utc`, `independent_reproduction`).

| Field | Value |
|---|---|
| `human_reviewed` | `true` |
| `reviewer` | The reviewer's name |
| `baseline_revision` | The commit accepted, the same as `candidate_revision` |
| `note` | The date and what was checked, with the run that was reviewed |
| `rendering_reviewed` | `true`, only after the rendering review below |

## Rendering review

Rendering is reviewed between two runs of the same image (the baseline's and a later one).
Rasterise each run's `results/figures/` PDFs with the same Poppler `pdftoppm` version and
resolution. Record the version, the resolution and the share of differing pixels per page,
then set `rendering_reviewed`. Pixels are a check on drawing, not numerical evidence; the
numbers are in the plot layers.

## Archiving a verified Docker image

To archive a verified Docker image by its immutable content digest rather than a mutable
tag (for release preservation or handoff to an independent replicator):

```sh
docker image inspect air-monitoring-verification:local --format '{{.Id}}'
docker save -o air-monitoring-tested-image.tar air-monitoring-verification:local
shasum -a 256 air-monitoring-tested-image.tar
```

## Maintaining the dependency lockfile

`renv/settings.json` uses explicit snapshots with `snapshot.dev = TRUE`, so `DESCRIPTION`
`Suggests` (including `testthat`) enter `renv.lock`. Runtime dependencies remain in
`Imports`, `Depends`, and `LinkingTo`. Update `renv.lock` only via `renv`, reviewing
analytical package changes separately from test-only additions.
