# Implementation and evidence record

Moved from `doc/ai/implementation.md` on 21 October 2026; it is history, not agent guidance.

Historical status snapshot: [migration continuation, 8 October 2026](migration-continuation-20261008.md);
current open work is tracked in [remaining work](remaining-work.md).
The [5 October station-only record](station-only-targets-implementation.md)
retains that implementation's checks and limits.
The dated records below retain earlier implementation and validation evidence; they are
not the current execution specification.

## Reviewed baseline of revision 94bb08b and export — 2–4 December 2026

Both runs are revision `94bb08b` (code identity `5c53ce33`), Docker Desktop at 24 GB
(23.4 GB reported), GEOS 3.12.1, GDAL 3.8.4 and PROJ 9.4.0. The two builds have the same
image content (manifest `8af2478f`, configuration `991c9fca`). Their image identifiers
(`ebb56141`, `872c54c9`) differ only in the build attestation, which records the build
time.

| Run | Result |
|---|---|
| `data/verification/20261202T203757` | Rebuild 2 h 4 min, peak 22.79 GB; 1,399 release tests and the export passed. Inputs identical to those of `20261119T020500` (7,172 files). 119 of 330 comparisons differ from the 19 November baseline, traced by Marcos to the education update, the Bogotá hour-interval fix and 15 new products. Prepared with `prepare_baseline.R`, reviewed and installed on 4 December (`data/verification/baseline/baseline-review.json`, 330 products hashed); the previous baseline is kept as `data/verification/baseline-20261119/` |
| `data/verification/20261204T143130` | Rebuild 1 h 59 min, peak 22.95 GB; 1,399 release tests and the export passed. All 330 registered comparisons passed: 2,035 of 2,183 compared columns without any difference, the largest at 9.1% of its bound (an NO₂ value of Bogotá's 2016 observed panel). Its only finding, "Rendering review is incomplete", predates the review |

Rendering review, 4 December: the 176 figure PDFs of both runs, rasterized with Poppler
`pdftoppm` 26.10.0 at 150 dpi, are pixel-identical on every page; the files differ only in
`/CreationDate`. Per-page record: `data/verification/20261204T143130/rendering-review.csv`.

The paper's 128 artifacts were exported from `20261204T143130` on 4 December.
`check_manuscript.R` found no unmapped reference and no unused destination; it flags
`part1_methods_appendix.tex`, whose macros and path directives it cannot resolve, for
review by hand. The tracked `results/` was built locally on 29 November, before the
hour-interval fix: 8 of the 24 tables the verified run builds differ from it.

## Archived historical notes moved from current documentation — 4 December 2026

Moved once from present-tense documents during the December 2026 documentation cleanup
(each item retains its original date, path and measurements):

- **Three-group robustness results on the pre-recode census (19 November 2026; 71 lines
  moved from `scripts/process_data/robustness/README.md`).** Built on the 19 November
  census (before the completed-level recode; Bogotá PM10 sample 4,255,038 adults; group
  shares from least to most educated: Bogotá 29.5 / 41.3 / 29.2%, Mexico City 42.6 /
  44.0 / 13.4%, Santiago 36.6 / 49.4 / 14.0%, São Paulo 50.2 / 28.0 / 21.8%). Annual
  mean 3 km gaps relative to Bachelor's or more (with 95% intervals) vs the earlier
  six-level None-vs-Graduate main run:
  - Bogotá PM10: Below secondary 0.197 [0.189, 0.205], Secondary–some tertiary 0.171
    [0.164, 0.177] (old main None vs Graduate: 0.223 [0.215, 0.232]).
  - Bogotá PM2.5: 0.138 [0.131, 0.145], 0.125 [0.119, 0.130] (old main: 0.152 [0.145, 0.159]).
  - Mexico City PM10: 0.108 [0.014, 0.202], 0.045 [−0.010, 0.101] (old main: 0.131 [0.049, 0.212]);
    IT1 hours fell to 1.318 [−0.179, 2.815] vs 1.746 [0.189, 3.303] (10 clusters).
  - Mexico City PM2.5: −0.004 [−0.080, 0.072], −0.005 [−0.034, 0.023] (old main: 0.010,
    no interval on 6 clusters for 6 coefficients).
  - Santiago PM10: 0.033 [0.017, 0.049], 0.027 [0.013, 0.041] (old main: 0.071 [0.044, 0.098]).
  - Santiago PM2.5: 0.062 [0.049, 0.075], 0.044 [0.033, 0.054] (old main: 0.101 [0.080, 0.121]).
  - São Paulo PM10: 0.030 [0.012, 0.048], 0.023 [0.008, 0.038] (old main: 0.041 [0.017, 0.065]).
  - São Paulo PM2.5: −0.007 [−0.039, 0.025], −0.004 [−0.030, 0.022] (old main: −0.001
    [−0.040, 0.038]); IT1 hours: 0.208 [−0.004, 0.419] vs 0.354 [0.066, 0.642] (middle
    group 0.183 [0.022, 0.343]).
- **VS Code Claude Auto-mode probe gaps closed (21 October 2026; 9 lines moved from
  `doc/ai/harnesses.md`).** Live probes in VS Code Auto mode showed Auto's classifier
  approved, without prompting, an edit to `.claude/settings.json`, an edit to the legacy
  `Replication_Package`, and a web fetch from an unlisted domain. Project deny rules were
  added for `.claude/settings.json`, `.claude/settings.local.json` and `.claude/hooks/`,
  and a local deny rule for the legacy package path; local record at
  `doc/audits/repository/2026-10-21-agent-harness-verification.md` (local, untracked).
- **Particulate screening bounds check and compact schema (8 October 2026; 14 lines moved
  from `doc/reference/particulate_quality.md` and 3 lines from
  `doc/reference/data_dictionary.md`).** Initial 500/1,000 µg/m³ bounds were superseded
  on 8 October 2026 by 2,000 (PM2.5) and 6,000 µg/m³ (PM10). The bounded check at
  `data/verification/particulate-bounds-20261008/` (local, untracked) withheld 44 CDMX
  PM2.5 readings and 0 PM10 readings (CDMX: 7 IT2 episodes, 28 hours); the three
  Primaria Revolución peaks (1,013, 899, 578 µg/m³; monthly p99 489.84) passed the
  temporal band (differences 103, −114, 124 within (−126.26, 127.59)) and stayed
  eligible; the two São Paulo PM10 extremes remained statistical removals (reason 3).
  The compact five-column panel schema approved the same day removed earlier repeated
  diagnostic columns, the duplicate statistical flag and separate QA state/eligibility/use
  columns.
- **Initial IDW golden-value verification (8–10 August 2026; 25 lines moved from
  `doc/reference/idw_golden_test.md`).** On 2026-08-08 the golden toy numbers were
  independently re-derived by simulating the DuckDB SQL CTEs (`h` → `hr_geo` → annual
  sums) in `data.table` and testing all five `assign_socio_group()` scenarios. On
  2026-08-10 the first local run passed all 22 expectations (7 grouping + 15 integration,
  0 failures).
- **Registry slots and stale-figure freshness check (August–September 2026; moved from
  `doc/ai/architecture.md` and `tests/testthat/test-results-freshness.R`).** Unused
  `read_raw` and `normalize` city-registry slots were removed during the September targets
  migration (`doc/planning/targets-migration.md`); `test-results-freshness.R` was
  introduced in August 2026 after stale June exposure figures outlived a script edit.

## Baseline documentation in its own guide — 2 December 2026

The 169 lines of `doc/HOW_TO_RUN.md` on what the verifier compares, the numerical
comparison rule and the making of a baseline moved to
`doc/guides/verification-baseline.md`, which gained a review checklist and the fields of
`baseline-review.json`. `HOW_TO_RUN.md` keeps a short explanation for reviewers of what
`verify.R --full` checks and what a match does not show. Links and three code comments
point to the guide.

## Run-to-run check before the new baseline — 2 December 2026

Run `data/verification/20261202T012932` (revision `1f3e175` with the uncommitted registry
row and documents, later committed as `4cd83f7` and `4b9fee8`; peak 22.61 GB) lists no
unregistered product. Its candidate `data/verification/baseline-candidate-20261202` cannot
be installed: the verifier accepts a reviewed baseline only for runs of its revision and
code identity, and later runs report another revision. The run is still evidence: its
analytical code equals that of the run of 1 December, so comparing the two through the
registry is a run-to-run test of every bound. 326 of 330 comparisons passed (largest use
of a bound 1.1%); four failed:

| Comparison | Difference | Cause and change |
|---|---|---|
| `observed_panel_bogota_2016`–`2018` | NO₂ and SO₂ up to 7.5e-16 relative, bound 4.4e-16 (2 steps) | The hour-interval fix averages up to 2 exports per interval and up to 30 intervals per hour (NO₂; SO₂ 12, particulates 2), measured by tracing the reader on 2 December (`data/exploration/bogota-hour-averages-20261202/`). A Bogotá observed value counts 35 steps; 62 registry rows whose chains start from it gained 7 to 33 steps (32 for the source discrepancy, which has no pivot mean), including the all-city education rows, since Bogotá's IDW chain (908) now exceeds the CDMX one (901) |
| `plot_layers_bogota_exposure_density_plots` | Two whisker rows swapped at 3 km, PM10 | Two groups' 5th percentiles tie to the last digit (19.817863046044863) and DuckDB's drift ordered them differently; the box layers of `plot_exposure_raincloud()` now map the group, so the record keys them by group (test in `test-station-figure-checkpoints.R`) |

## Isolated run after the education update, at 24 GB — 1 December 2026

Run `data/verification/20261201T225346`, revision `37b2015`, Docker Desktop at 24 GB
(23.4 GB reported), DuckDB at 15 GB, GEOS 3.12.1, GDAL 3.8.4 and PROJ 9.4.0 as in the
baseline's runs. The rebuild took 2 h 0 min and peaked at 22.75 GB with no out-of-memory
events; 1,398 release tests passed and the export passed. `required_docker_memory_gb`
became 23 (it was 31, for 32 GB).

The run cannot become a baseline: 118 of 329 comparisons differ from the 19 November
baseline, and it wrote one unregistered product. By product and cause (not checked value
by value):

| Comparisons | Cause |
|---|---|
| 63 | Education update of 26–29 November: regressions, coverage, group summaries, adults files (`person_groups_*`), Tables A/B and paper tables, station context and its plots, education maps, raincloud layers. Several also carry the Bogotá change |
| 41 | Bogotá hour-interval fix of 30 November: observed panels 2010–2023, station hours, quality summary, imputation, Bogotá IDW, missingness, WHO exceedances, source discrepancy |
| 14 | Products added by the education update, with no reviewed checksum: six levels, three groups, the bachelor's tables, missingness by group and their plot layers |

The unregistered product, the monthly RMCAB–SISAIRE comparison
`discrepancy_monthly.csv`, comes from the hour-interval fix; it was registered on 1 December
(`bogota_rmcab_sisaire_discrepancy_monthly`, 747 rounding steps, the basis of the summary
row with at most 744 hours in a month). Both rows count two observed values per hour,
although an hour may now average several exports or intervals; the extra steps are few
beside n. The same day, `doc/planning/remaining-work.md` dropped two items done on
29 November–1 December: the census processing and pipeline rebuild, and the re-freeze and
rerun of the specification exercise (archive `_frozen_20261014/`).

<a id="bogota-hour-ending-labels"></a>

## Bogotá hourly reporting intervals — 30 November 2026

The national archive supplies interval endpoints. The parser previously discarded the
end and joined the start hour to a district hour-ending label. It now assigns each
documented interval to its ending hour before selecting the year. Intervals with
ambiguous endpoints retain the printed start hour and are counted separately.
The source comparison now uses one valid reading per source, station, pollutant and
hour. A series supplied by the district still retains gaps in the district record.

In a local 2023 replay, 48 paired hours at Usme still differed for each particulate
measure, all in June. At the 3 km observed-hour benchmark the two annual education
gaps changed by less than 0.002 µg/m³ each. Independent comparisons with the
original São Paulo and Santiago exports matched every observed particulate value
and its printed hour across 341,269 and 167,549 measurements, respectively. Full
historical and wider-radius outputs await regeneration. The local procedure report
is `doc/audits/procedures/bogota-hour-labels/2026-11-30-alignment-and-city-checks.md`.

## Current documents describe the present — 30 November 2026

Marcos asked that current documents, function docs, comments and tests describe only the
present, and that what was different before live here, dated and with its size (rule in
`AGENTS.md`, `doc/README.md` and `doc/ai/rules/r-style.md`). Moved here: the run records of
the specification exercise (16 September – 22 October entry), the resolved deletion
proposals (23 September entry), the census schema, Bogotá bands and São Paulo missing
schooling (14 August entry) and the shares before the completed-level recode (26 November
entry). Smaller notes removed from code comments:

- `write_station_count_latex()`: its two header rows ended in a single backslash, so rows
  did not terminate, and a `\begin{center}` + `\tiny` wrapper and a `\multicolumn{2}` banner
  over two of three columns made the header invalid (fixed in August 2026).
- Bogotá station sources: the hourly `sources` label came from DuckDB's `FIRST()`, so it
  depended on row order, until November 2026.
- The species limits of `figure_aerosol_composition.R` were repeated across six blocks.
- Santiago's administrative-commune boundary was built by the download recipe.
- `methods-tests.md` still described `assign_education_level()` and the graduate
  comparison, and the specification document the old shares and the anchor; both now
  describe the current code.

## Bogotá reference check of the specification exercise retired — 30 November 2026

The 3 km quintile variant had to reproduce the 150 Design A coefficients of the archived
Bogotá-only analysis within 1e-8. The October run did (largest difference 1.2e-12). The
first run after the completed-level census stopped at the check (largest difference 0.67,
median 0.022), and Marcos retired it. Its inputs had changed on purpose:

| Change | Effect on the 3 km quintile run in Bogotá |
|---|---|
| Completed-level census (26 November): years of 1,845,099 adults change | 318,260 of 5,575,652 adults (5.7%) sit in another unit and quintile cell. The old coding, rebuilt from `raw_P_NIVEL_ANOSR` of the new adults file and ranked by `assign_socio_group()`, gives exactly the October cells (0 adults moved), so the freeze code is unchanged |
| Threshold-tie rule of `aggregate_idw_exposure()` (November) | Mean hours above the targets over all adults move by up to 0.14% (PM2.5 IT2); mean concentrations are unchanged (1e-15) |

The gaps in threshold hours move most (up to 0.67 for IT1), then those of mean
concentrations (up to 0.025). Removed: the call in `estimate_resolution_sensitivity.R`,
the explore launcher and the `resolution_quintile_3km` target; the target
`resolution_archived_reference`; the `reference_anchor` field of
`resolution_specification()` and its test. `resolution_reference_anchor()` is a deletion
candidate. Every later error of that run (missing `STATUS.txt`, contrasts, panel)
followed from the stop.

## Design C population check uses the rounding bound — 30 November 2026

`resolution_verify_city()` required Design C's population to be equal at every support
after rounding to 6 decimals. The second run of 30 November stopped there for the split
quintiles at 20 km in Bogotá: the totals of 5.55 million adults differed by 6.4e-7
(1.15e-13 relative) and straddled a rounding boundary. Split quintiles make the weights
fractional, so totals summed under different area labels differ in the last digits; the
October runs passed by chance. The check now uses the project's rounding bound, 2
gamma_(k-1) of the total for k cells (5.39e-11 for Bogotá's 242,774 cells). Every city run
saved on 30 November passes it; the largest spread is 470 times below the bound. Every
later error of that run followed from the stop.

## The IDW stage writes exposure and adults only — 29 November 2026

The IDW stage no longer assigns groups (evidence E16). `run_idw_city()` writes two files per
city and buffer, the exposure of each unit and the census adults in census order, and lost
`geo_census`, `socio_var`, `n_groups`, `group_name`, `out_suffix` and `reuse_exposure`. The
paper's groups are mapped from `edu_level` and income is ranked where each result is
estimated, so a reader sees every grouping in the recipe that uses it.

| Change | Where |
|---|---|
| No education quintile, no income calls, no unit-level file `*_geo_idw_exposure.parquet` | `run_idw_city()`; `estimate_idw.R`, `estimate_idw_5km.R`, `estimate_exposure_imputed.R`, `estimate_santiago_2024_exposure.R`; IDW targets in `config/targets/{exposure,robustness,imputation}.R` |
| Groups only on request in `aggregate_idw_exposure()` (`group_name = NULL` by default); the reuse branch for a second grouping removed | `src/general_utilities/process/idw_exposure.R` |
| Income ranked in the exposure recipes with `assign_socio_group()` before any reordering | `estimate_exposure.R`, `estimate_exposure_5km.R`; targets `*_income_estimates*`, which read the renamed file targets `<city>_adults` |
| Schooling quintile `edu_quintile` (the name before 26 November) cut by its readers | `resolution_population_cells()`, `figure_resolution_review.R`, legacy Step 4 of `progression.R`; `compare_results.R` back to its committed state |
| `suffix` argument dropped from `idw_artifact_path()` and `read_idw_artifact()`; 24 registry rows for the dropped files removed | `exposure_regressions.R`; `config/verification_comparisons.csv` |
| Groups cut from the written adults equal the cut the IDW stage made, including a tie at a cut | `test-idw-exposure-golden.R`; the tables on a toy city in `doc/reference/idw_golden_test.md` §7 |

This file also carried the markers of an unresolved stash merge (committed before
26 November); both sides were separate entries and both are kept.

## Completed-level education, five groups and raincloud figures — 26 November 2026

After the coauthors' review of the six-level update, education is harmonized by completed
level and the paper's groups are five (evidence E16). One function,
`assign_education_levels()` in `src/general_utilities/process/education_levels.R`, cuts the
completed years into the six levels with the same cut points for every city; each census
function calls it, so `edu_level` and its bands sit in every census file and travel with the
adults into the IDW files and the frozen specification inputs. The function that read the
level from the bands, `assign_education_level()`, and its calls in about twenty recipes and
targets are gone; the recipes map `edu_level` in one line per city.

| Change | Where |
|---|---|
| City recodes by completed level, checked against the DANE, INEGI, INE and IBGE codebooks | `map_education_2018()` (Bogotá, with `PA_ASISTENCIA`), `harmonize_education_mx()`, `santiago_process_census_2017()` (`p15a`), `santiago_process_census_2024()` (`cine11`), `sp_process_census_2010()`; tests `test-{bogota,cdmx,santiago,sao-paulo}-census-education.R` |
| Five groups in every exposure regression (Bachelor's or more the reference) and a below-bachelor's test with group shares in the tables | `education_group5_of_level`, `education_bachelor_of_level`; `exposure_ci_estimates_bachelor_*`; `latex_exposure_means_by_group(share_rows =)` |
| Availability and cleaning-removal tables by the five groups | `education_group_shares(group_of_level =)`; `missing_by_education_group_2023`, `cleaning_removals_by_education_group_2023` |
| Six levels at 3 km as a robustness check, not exported | `scripts/{process_data,tables_images}/robustness/education_level6/`, targets `estimate_exposure_level6`, `figure_exposure_level6` |
| Specification baseline `edu_bachelor`, five-group variant, graduate variants dropped; design letters paired with their names | `resolution_specifications`, `education_group_maps`, `resolution_group_cells()`; captions and titles of the specification figures, `doc/RESOLUTION_SENSITIVITY.md` |
| Raincloud exposure figures of the five groups, no unit points; 20 km files renamed `distribution_20km_*` | `plot_exposure_raincloud()`, `compute_exposure_group_weights()`, `weighted_quantile()`, `exposure_group_colours`; target `figure_exposure_distributions`; `config/paper_artifacts.csv` |
| Santiago 2024 stations from the 2024 communes (the same 14 stations) | `process_santiago_2024_data.R`, `gran_santiago_stations_buffer_2024.gpkg` |
| Stale `group_col = "edu_quintile"` defaults removed | four signatures in `exposure_regressions.R` |

The unused `education_bands` argument of the specification city runs was removed, which also
fixes `tools/explore/run_resolution_sensitivity.R`: it passed one three-group vector where a
named list of maps was expected. No production output was rebuilt.

**Before.** Shares of adults 25+ who report schooling, weighted, whole metro area,
simulated from the sources on 26 November 2026 (the rebuilt census files replace them):

| Level | CDMX before | CDMX after | Santiago 2017 before | Santiago 2017 after |
|---|---|---|---|---|
| None | 3.2% | 3.2% | 1.8% | 1.8% |
| Below secondary | 47.8% | 47.8% | 30.9% | 30.9% |
| Secondary | 20.8% | 21.0% | 30.4% | 30.3% |
| Some tertiary | 18.5% | 7.3% | 18.3% | 14.5% |
| Bachelor's | 6.8% | 17.3% | 15.1% | 19.2% |
| Graduate | 3.0% | 3.4% | 3.5% | 3.3% |

- **Mexico City:** four approved grades of licenciatura were 16 (Some tertiary) and only
  five or more reached 17; especialidad was 17; one grade of maestría was 18; partial
  doctorates were 20–22; and a later rule overwrote the cap at 12 for technical and normal
  studies after secundaria (4–5 grades were 13, against `tab1_mexico`).
- **Santiago 2017:** the years were INE's `escolaridad`, with `p14`/`p15` overrides above
  19. INE caps profesional at 17 years, so a completed four-year degree was 16 and an
  unfinished degree of five years was 17; no first degree reached 18–19.
- **Santiago 2024:** the years were INE's `escolaridad` as shipped, so long first degrees
  (18–19 years) fell in Graduate.
- **Bogotá:** media was 11, so the Secondary band was 11–12, and current students were
  coded as completing the level (149,000 adults in Bogotá D.C. at universitario still
  attend). Levels move only for current students.
- **Every city:** each module wrote its own cut points for the six bands, and unfinished
  postgraduate studies were coded differently across cities.

## Reviewed baseline, 32 GB runs and export from a run — 19–24 November 2026

Both runs below are revision `0c8c1e2`, with Docker Desktop at 32 GB (31.3 GB reported),
DuckDB at 23 GB, and GEOS 3.12.1, GDAL 3.8.4 and PROJ 9.4.0. `verify.R` builds a fresh
image each time, so their image identifiers differ.

| Run | Result |
|---|---|
| `data/verification/20261119T020500` | Rebuild 1 h 54 min, peak 30.4 GB; release tests and export passed. Source of the baseline, prepared on 20 November and reviewed on 24 November (`data/verification/baseline/baseline-review.json`, 341 products hashed, rendering reviewed) |
| `data/verification/20261124T173721` | Rebuild 2 h 4 min, peak 30.4 GB; tests and export passed. All 341 registered comparisons passed: 282 without any difference, the largest at half its bound (an SO₂ value of Bogotá's observed panel). Its only finding, "Rendering review is incomplete", predates the review: the run finished at 17:02 and the review was recorded at 17:39 |

`required_docker_memory_gb` in `verify.R` is now 31, the memory Docker reports when Docker
Desktop is set to 32 GB; 16 GB failed on 17 November and 24 GB is untested.
`export_paper.R` gained `--source`, which exports the paper's artifacts from a verified run
folder instead of the local `results/` (`export_paper_artifacts(code_root =)` checks the
producer scripts in the repository).
## Education levels as the paper's groups, with robustness and station sets — 19 November 2026

On the coauthor's recommendation, every education result moved from education quintiles to
the six harmonized education levels (None, Below secondary, Secondary, Some tertiary,
Bachelor's, Graduate), with Graduate as the regression reference and a non-graduate
against graduate test in the tables (evidence E14). `run_city_exposure()` takes
`group_values` and `group_type` instead of `n_groups`; the scripts assign levels with
`assign_education_level()` after reading the adults. São Paulo's census now reads
attendance and the current course, which removes the 15.8% weighted adult non-response and
fills Some tertiary. The availability table groups adults by level with the person-level
IDW method. Manuscript-facing file names were kept.

That code was written on 12 November against `bed38ff` and kept uncommitted; it was moved
onto the current code (`0c8c1e2`) by a three-way merge. Main's later changes were kept:
the IDW memory setting, CDMX imputation by station name, São Paulo codes as text, the
density-trim tie bound and the reporting-stations heatmaps. The verification registry,
added after 12 November, now names the level availability table (keys by `group`, bound
for an IDW mean over adults) and the graduate-test coefficients; the regression bounds
count the level cells (Bogotá 3 km: 195,153 instead of 161,767 quintile cells).

Added on 19 November (evidence E15):

| Change | Where |
|---|---|
| Tables A/B: the six levels as shares of the adults (25+) reporting schooling; no shares of women, employed, indigenous, household-head women, whites or blacks | `compute_distance_band_summary(adult_share_vars =)`, `band_education_shares`, `latex_distance_band_table(education_rows =)` |
| Three attainment groups at 3 km as a robustness check, not exported | `scripts/{process_data,tables_images}/robustness/education_group3/`, targets `estimate_exposure_group3`, `figure_exposure_group3` |
| Station sets of 6, 9 and 12 months in the specification exercise; a sixth Design A colour (validated palette slot 6, green) | `resolution_station_sets`, `figure_station_sets.R`, `design_a_grid.R` |

| Check | Result |
|---|---|
| 12 November, on `bed38ff` | Synthetic 1,183 passed; São Paulo recode: weighted adult non-response 0%, levels 10.2/44.4/23.0/5.3/14.2/3.0%, agrees with `V6400` except 0.67% undetermined; main-path None − Graduate PM10 gap equal to the earlier Design A six-level values (Bogotá 6.03, Santiago 4.53) |
| Synthetic tests, 19 November | 1,266 passed, 0 failed (`Rscript tests/testthat.R --mode=synthetic`) |
| Harness tests and links | 15 harness tests OK; 487 local links, 0 errors |
| Targets | 150 contract assertions passed; both graphs validate (371 and 21 targets) |
| Tables A/B on current inputs (in memory, nothing written) | The six shares sum to 1 in every band; São Paulo's Some tertiary is 0 until its census is rebuilt with the recode |
| Not run | `tar_make()` of the manuscript graph; the specification steps (São Paulo inputs must be re-frozen); the verification run and baselines |

## Every product registered, and the data each figure draws — 18 November 2026

The verifier scans every Parquet, CSV, GeoPackage and table that a run writes, but the
registry held 87 rows. In the isolated run `20261117T200558`, 217 of 304 scanned products
had none, so every run would have reported them as uncompared. Figures were compared only
as PDFs. Changes:

| Change | Where |
|---|---|
| `plot_layer_records` builds all 37 plot targets with `ggplot_build()` under the paper theme and writes one Parquet file per target to `data/processed/plot_layers/` | `write_plot_layers()`, `config/targets/export.R` |
| 254 registry rows: 37 plot layers and 217 products, each with keys and a rounding basis | `config/verification_comparisons.csv` (341 rows) |
| A table without a unique key compares as an exact sorted multiset (person-level census records: CDMX has 536,653 rows but 472,614 distinct) | `compare_registered_artifact()` |
| The export inventory (`data/processed/paper/`) leaves the scan: it holds absolute paths and PDF checksums | `verification_product_paths()` |
| Every run reports unregistered products, also without a baseline; the review flag for figures is `rendering_reviewed` only | `tools/reproduction/verify.R` |
| A baseline is prepared from an isolated run (`--source`), with the run's revision, image and code inventory | `tools/reproduction/prepare_baseline.R` |

Read-only probes of the run's targets store shaped the plot layers (scratchpad scripts,
not kept):

- The figure writers save the stored plot objects unchanged.
- ggplot2 4.0.3 takes default sizes and colours from the active theme. A point is size 1.5
  under `theme_grey()` and 1.91 under the paper theme, so the records are built after
  `set_paper_theme()`, as the writers build them in `ggsave()`.
- The plot code has no jitter, sampling or loess. Every probed plot rebuilt `identical()`
  in 0.02–0.32 s.
- The ridge plots build only with ggplot2 attached, which the graph provides.
- Without geometry, 1,650 of Santiago's 1,655 map rows were duplicates. A SHA-256 hash and
  a bounding box per feature make them unique. ggplot's own `xmin`–`ymax` in sf layers
  hold the layer's box, not each feature's.
- Colours stay as hex text. Dropping continuous ones would lose a heatmap-style value that
  the built data keep nowhere else. A ridge fill changes on a rerun only if its value lies
  within about 1e-11 of an 8-bit channel boundary.

The 4.8e-15 geometry gap seen earlier in `bogota_area_metro_2018.gpkg` came from
comparing the image with the Mac build, which have different spatial libraries. Exact
geometry within one image is expected but untested. So is exact equality of the person
files, which also requires that quintile assignment not depend on row order at ties.

## CDMX station columns and São Paulo codes — 18 November 2026

CDMX's SINAICA files hold one column per station of a state's networks, and station codes
repeat across networks. A column now enters only when its file's state, its code and its
name match a station of the buffer catalogue (`.cdmx_station_columns()`); before, the code
alone decided. Four stations of other networks leave the panel: Corregidora (Querétaro),
Palacio de Gobierno (Tlaxcala), Tecnológico (Puebla) and Tecnológico de Zacatepec
(Morelos), 403,224 station-hours from 2000–2022 and none in 2023. São Paulo's IBGE codes
(`code_weighting`, `code_muni`, `code_state`, `code_region`) are now text in the
weighting-area geography.

A local rebuild was compared with a copy of the outputs taken before it (ignored scripts in
`tests/_cache/cdmx-stations/`, outputs in `data/exploration/cdmx-stations-20261118/`):

| Output | Result |
|---|---|
| CDMX interim and cleaned panels | Equal to the earlier panels without the four stations' rows |
| `cdmx_metro_station_columns.csv` (new) | 60 columns accepted, 47 rejected; the only rejected column with a catalogue code is PGO, Palacio de Gobierno (Tlaxcala) |
| Source manifest and coverage | Changes only in the Puebla, Querétaro, Tlaxcala and Zacatepec files; 242 coverage rows, all of the four stations, removed |
| São Paulo geography | Same 633 areas and geometry; codes now text |
| 2023 data and every TeX table but one | Same data, or numeric gaps of at most 10⁻¹² relative from DuckDB's summation order |
| `who_exceedances_all_cities.tex` (not exported) | CDMX rows for 2000–2022 changed; 2023 unchanged |
| Figures | 133 of 136 rewritten PDFs pixel-identical; the CDMX curves of `all_2022`, `all_pm25_2019` and `all_pm25_2022` changed (paper figures) |

## The targets graph replaces Make — 13–17 November 2026

The manuscript targets graph was accepted and is now the only manuscript runner.
`scripts/run_pipeline.R` launches it (`paper_export`, `robustness`,
`verification_records`); `scripts/run_targets.R` runs one stage or lists what would rerun.
Removed: the Makefile, its `data/.make` stamps, the RStudio Make build setting,
`tools/reproduction/run_stage.R` (the verifier's Make wrapper) and `test-pipeline-paths.R`
(Make and sequential-runner paths). `verify.R` has no engine choice (`--targets` is gone).
`test-results-freshness.R` asks the store which manuscript targets would rerun instead of
comparing folder timestamps. Optional analyses are documented `Rscript` sequences.

Acceptance runs, from fresh stores with read-only sources and no network:

| Check | Result |
|---|---|
| First complete isolated build (`data/verification/20261115T181338`) | 323 targets in 3 h 26; container peak memory 45.9 of 47 GB with DuckDB at 40 GB |
| Same commit (`c876448`) built by targets and by Make | Every data file equal to within 10⁻¹³; hours above thresholds and quintiles identical; 148 of 152 PDFs pixel-identical, the other 4 fixed below |
| Local build into a fresh store, 17 November | 0 errors. 2 hours-above tables and 34 PDFs changed through the fixes below; 118 PDFs pixel-identical; all 60 maps match. Committed as `61b64ab`, with 4 orphan bar plots removed |
| Invalidation (`tests/_cache/d-accept/invalidation_check.R`) | A changed function, setting or input file marked exactly its graph descendants outdated (4, 11, 2 targets); a comment-only edit and a touched timestamp marked none. Real builds after the change and after its revert ran only `census_table_tex`; downstream targets were skipped because its value did not change |
| RStudio walkthrough | `compute_distance_band_descriptives.R` run by hand: `all.equal(distance_bands, tar_read(distance_band_summary))` is `TRUE` |
| Release container | Raw inputs read-only; a recipe ran from image-baked code. The Mac store showed 339 of 356 targets outdated there (below) |
| Isolated run of the final revision `3563c88` (`data/verification/20261117T200558`) | Rebuild 2 h 05 min; release tests 1,243 passed, 0 failed; export passed; container peak 45.8 of 47 GB, no memory events |
| `e2bcdd5` (the same code; only a harness setting changed) with 15.4 GB for Docker (`data/verification/20261117T222721`) | Stopped after 1 h 6 min, 115 targets built: DuckDB, limited to 7 GB, ran out of memory in Bogotá's 20 km IDW (July, PM10). No container memory events |
| `20261117T200558` against the local macOS build | 35 TeX tables byte-identical. Data: 254 of 354 differing files are the same data or the same rows in another order, 100 differ in numbers by at most 1.8 × 10⁻¹⁰ relative (predictions near zero: at most 8.1 × 10⁻¹³ of the column's scale). 263 of 269 PDFs pixel-identical (below) |

Fixes made during acceptance, each approved by Marcos:

- **Memory.** `idw_duckdb_mem_gb <- "auto"` gives DuckDB the machine's or container's
  memory minus 8 GB for R, after a 16.5 GB container was killed at Bogotá's 20 km IDW. The
  verifier prints Docker's memory and the run's peak.
- **Exceedance ties.** Integer readings sit exactly on the 25 and 50 µg/m³ targets
  thousands of times, so rounding in the IDW sums flipped up to 209 hours per unit between
  machines. Hours count as above a target when
  `idw >= target * (1 - gamma_(2k+1))` (see `doc/HOW_TO_RUN.md`).
  The density figures' trim keeps values up to the cut-off times `1 + 2 * gamma_979`.
- **CDMX imputation key.** The code ATI belongs to two stations (Atizapán and Centro de
  Salud, Atitalaquia); imputation now keys stations by name. This also repaired the CDMX
  ratio figure, where no station had matched its education data.
- **Smaller ones.** The Bogotá station record lists every source in a fixed order instead
  of an unordered first value; the São Paulo and Santiago writers create their folders
  before DuckDB writes; the targets map calls received the recipes' legend positions; a
  `verification_records` target builds the files the registry compares that no figure
  reads; the four `quality_inputs_*` registry rows, which hashed interim bytes, were
  removed.

Each environment keeps its own store. targets records full file paths, and the project is
at `/air_monitoring` inside a container, so the Mac store looked out of date there. Both
Compose files now mount `_targets_docker/` as the containers' `_targets/`; shared data and
results folders still make each environment rerun what the other rewrote (Linux and macOS
write slightly different bytes). The Compose commands in the documentation gained
`--build`, after the release check first ran a pre-refactor image.

Known and left as is: the 5 km targets rewrite each city's `*_indiv_groups.parquet`,
which the main IDW target owns. The bytes are identical, so targets only refreshes the
recorded time.

The final run was compared with the macOS build by ignored scripts in
`tests/_cache/d-final/` (outputs in `data/exploration/d-final-20261117/`). This was the
first comparison across machines, so it also tested the tolerance rule's allowance for
projected distances, as `doc/HOW_TO_RUN.md` asked. The image has PROJ 9.4.0 and GEOS
3.12.1, the Mac PROJ 9.5.1 and GEOS 3.13.0. Distances differ by up to 1.1 × 10⁻¹¹
relative, far beyond the 10 rounding steps the rule allows, and Bogotá's annual IDW
exposure exceeds its bound by up to four times (8.0 × 10⁻¹³ of the value against
1.9 × 10⁻¹³); every other registered file passes. The rule therefore applies to runs with
the same spatial libraries. The same libraries draw the station buffers on the 3 km maps
of Bogotá, Santiago and São Paulo, which differ in 0.002–0.13 % of pixels, at scattered
edges; Mexico City's map matches. The 12 station scatter PNGs, not in the paper, differ in
6–8 % of pixels because the macOS and Linux PNG devices rasterize differently. The other
differing files are the export manifest, which records each machine's paths and hashes,
and the four `_audit/input_partitions.csv`, which the verifier excludes.

| Check for the cutover | Result |
|---|---|
| Synthetic suite | 1,168 passed, 0 failed, after the removals |
| Targets contracts; reader workflows; links; harness | 150 and 760 assertions passed; 482 links, 0 errors; 15 tests OK |
| `Rscript scripts/run_pipeline.R` on the built store | Nothing outdated; 339 targets skipped |

## Results grouped by analysis — 10 November 2026

100 result files moved into the analysis folder of the recipe that writes them:
`results/tables/` lost its flat layout (`inputs/`, `descriptives/`, `exposure/`,
`not_in_paper/supporting/`), `results/figures/maps/` dissolved into `monitoring/` and
`not_in_paper/`, the 5 km figures moved to `robustness/buffer_5km/`, and the satellite,
diagnostic and Santiago 2024 figures moved under `not_in_paper/`. Every move is listed in
[the move manifest](layout-move-manifest-20261110.csv). Manuscript destinations did not
change; 19 rows of `config/paper_artifacts.csv` and 11 of
`config/verification_comparisons.csv` now name the new sources.
`save_exposure_plot_family()` writes into the folder its caller names instead of adding
`exposure/` or `imputation/` itself. `test-layout.R` now checks that each result folder
has a recipe folder of the same name and that each manuscript file sits in its producer's
analysis. The 36 tracked leaflet support files were removed: both HTML maps are
self-contained and never read them.

| Check | Result |
|---|---|
| Moved files | 100 of 100 byte-identical to the snapshot `data/exploration/b2-20261110/` |
| Manuscript sources | 128 `paper_path` → source SHA-256 pairs identical |
| Table recipes rerun | 25 `.tex` files byte-identical at the new paths |
| Exposure figure recipes | Saving stubbed: 18, 18, 6 and 12 paths, all existing files in the four folders |
| Portable checks | Synthetic suite 1,159 passed; 480 links, 0 errors; targets contracts 150 and reader workflows 798 assertions passed |

## Screening records without the row-level input identity — 10 November 2026

The cleaned panels and `_audit/source_contributions/` no longer carry `input_id`, which
changed between reruns because interim row order varies; each year's identity stays in
`_audit/input_partitions.csv`. The screening records (`<city>_screening_records.csv`,
formerly `*_review_records.csv`) name the CDMX source files through the source manifest
instead of hash ids. Records built from the existing panels matched the saved ones on
every shared column; the 44 CDMX records come from two raw 2023 `.xls` files.

## Each recipe builds only its own analysis — 1–9 November 2026

Each recipe now builds the products of one analysis only. The Bogotá 2005 inputs moved to
`not_in_paper/legacy_validation/prepare_bogota_2005_inputs.R`; unused layers, the basic 2005
census and the raw missingness tables stopped (all missingness tables now use the cleaned
panels); Santiago 2024 moved to `not_in_paper/santiago_2024/`, with its own tables in
`data/processed/idw_regressions/santiago_2024/` and only the 3 and 5 km buffers; the 5 km
buffer and the individual-level regression moved to `robustness/`; the imputed exposure
figures got their own recipe in `tables_images/imputation/`. Marcos reran the pipeline in
RStudio from 4 November and the outputs were compared with the snapshot
`data/exploration/c-accept-20261104/manifest.csv` (682 files).

| Check | Result |
|---|---|
| Byte-identical | 135 files |
| Same content, different bytes | 12 GeoPackages (GDAL stamps), 12 Parquet; 79 tables with the same rows in another order |
| Registered numerical bound | IDW, hourly station series, station context and income CIs; largest relative difference 7.5e-16 |
| Declared split | Santiago 2024 rows of the old shared tables equal the new standalone tables; population columns integer instead of double, same values |
| PDFs | 126 pixel-identical; 34 changed |
| Expected changes | Outputs in the snapshot predated the 8 October particulate screen: CDMX PM2.5 (WHO and threshold tables, IT2 episodes 20 → 7, imputation, imputed exposure, clean missingness) and a few Bogotá 2010–2017 hours. `missing_by_education_quintile` follows `fbde0c4`; the Stadia map changed only through its tiles |
| Missing | 89 files: not rerun (Bogotá 2005 inputs, Santiago 2024 geography, some optional figures), retired by this change, or without a producer |
| Portable checks | Synthetic suite 1,125 passed; 480 links, 0 errors |

No difference traces to the split. The specification-sensitivity frozen-input check fails on
MD5 for 4–5 inputs per city while their contents match (GDAL stamps, DuckDB summation drift,
row order, the row-level `input_id`); the frozen vintage stays and the check becomes
content-based when the manuscript targets graph is accepted. Two optional recipes that
predated the split were repaired during the rerun: the legacy-validation loader no longer
attaches the uninstalled `quarto` package, and the Santiago hourly-station figure no longer
joins a deleted station lookup.

## Recipes and targets modules grouped by analysis — 1 November 2026

The 49 recipes moved into one folder per analysis in each stage (`inputs/`,
`descriptives/`, `monitoring/`, `exposure/`, `imputation/`, `temporal/`), with satellite,
supporting and legacy-validation work under `not_in_paper/`; the legacy-validation recipes
left `scripts/validation_old_version/`. The targets modules follow the same analyses:
`config/targets/inputs/` holds the four city modules, `all_cities.R`, `distances.R` and
`outliers.R`; `descriptives.R`, `monitoring.R`, `exposure.R`, `imputation.R`,
`temporal.R` and `export.R` hold the rest. Whole `tar_target()` blocks moved unchanged;
target names did not change. Every move is listed in
[the move manifest](layout-move-manifest-20261101.csv). Nothing was rerun and no result
moved.

| Check | Result |
|---|---|
| Manuscript graph | 352 targets: names, commands and 726 dependency edges identical before and after |
| Specification graph | 18 targets and 34 edges identical |
| `make -n -B all` | Same 27 recipe calls in the same order once new paths are mapped to old |
| Manuscript sources | 128 `paper_path` → source SHA-256 pairs identical; 128 producer paths updated and present |
| Portable checks | Synthetic suite 1,089 passed; harness tests 15 passed; 385 links, 0 errors; targets contracts 152 and reader workflows 685 assertions passed |

## Options-free specification-sensitivity recipes — 28 October 2026

The three specification-sensitivity recipes read no command-line options. The eight
variants are named in `resolution_specifications` (`config/analysis_settings.R`) and
validated by `resolution_specification()`; recipes loop over them, and each is a target of
the separate graph `_targets_specification.R`. Undeclared values run through
`tools/explore/run_resolution_sensitivity.R`, which writes only under `data/exploration/`.
The Bogotá reference run was retired; its archived tables remain the 3 km anchor's input.
`resolution_duckdb_mem_gb` is 32 because Bogotá at 20 km ran out of memory at 4 GB, as in
the September run. After acceptance, `make resolution` (29 October) replaced the saved
outputs; the seven retired reference figures were removed.

| Check | Result |
|---|---|
| Full rebuild (`a-accept-20261028`, `--declared --prepare`) | 134 frozen inputs and 32 prepared matrices identical. Santiago and São Paulo identical. 16 Bogotá files differ by at most 1.78e-15 (relative 7e-16) in Design B exposure and what depends on it. Stopped out of memory at Bogotá 20 km (4 GB). |
| B rebuild determinism (Bogotá municipio) | Two rebuilds here are identical to each other and both differ from the 14 October run by 1.78e-15. Time zone and memory limit have no effect; one DuckDB thread differs by 1.07e-14. The drift is DuckDB's parallel summation order, not the refactor. |
| Seeded run (`a-seeded2-20261028`, `--declared --reuse-b --figures`, the 60 saved quintile B files copied in) | All 8 variants and 4 figure packets. 1,938 estimate files and 124 result tables byte-identical. 60 `exposure_source.csv`: MD5 column equal, path column names the run root. 16 code manifests and session files differ by construction. 68 PDFs identical in drawn content; only dates and offsets differ. |
| Refresh (`make resolution`, 29 October) against the committed tables | 53 tables (code manifests aside) keep their rows, columns, text and missing values. Only Bogotá rows change, by at most 1.03e-13 (a percentage column); relative to each column's largest value, at most 1.24e-14. All 68 PDFs are identical in drawn content. |
| Portable checks | Synthetic suite 1,076 passed; harness tests 15 passed; 383 links, 0 errors. |

Comparison scripts and run outputs are ignored (`tests/_cache/a-resolution/`,
`data/exploration/`). The drift is judged by the numerical comparison rule below.

## Derived numerical comparison rule — 29 October 2026

The registry's fixed tolerances (`atol` 1e-10, `rtol` 1e-8, a convention near R's
`all.equal` default) were replaced by one derived rule: a double passes when its difference
is at most `2 gamma_m S`, with `m` rounding steps declared per row and explained in
`rounding_steps_basis` (Higham 2002, ch. 4). `S` is the baseline value for chains of
nonnegative terms (proven) and the column's largest magnitude for the regression and
imputation screens. The rule and its counting are in
[the comparison-baseline guide](../guides/verification-baseline.md#numerical-comparison-rule). The 54 exact rows stay exact.

Against the old rule, on the current outputs as baseline: the 29 value-scaled rows with
rounding steps are tighter for every value (their relative bounds run from 2.2e-16 to
2e-11). The ten screens are tighter near each column's largest value (at most 0.44 of the
old bound) but looser for 53–93% of their values, the small estimates and predictions,
because cancellation is bounded on the column scale. The CDMX imputation file mixes PM10
and PM2.5 in one column, so its column scale follows the larger pollutant.

A forced summation order in DuckDB (`ORDER BY` inside `SUM`) was about 16 times slower in
a synthetic benchmark of the IDW query; one thread was about 1.3 times slower there and
repeated exactly. Neither was adopted.

| Check | Result |
|---|---|
| `tests/testthat/test-artifact-comparisons.R` | 21 passed |
| Portable checks | Synthetic suite 1,089 passed; harness tests 15 passed; 385 links, 0 errors. |

## Specification-sensitivity runs — 16 September to 22 October 2026

(Moved from `doc/RESOLUTION_SENSITIVITY.md` on 30 November 2026.)

In October 2026 the exercise grew beyond geographic resolution into the
specification-sensitivity analysis, with Design A on the buffer and exponent grid as the
primary design; its scripts, functions and outputs moved to `specification_sensitivity/`
subfolders, the pilot of the subfolder layout. Inputs were re-frozen on 14 October 2026
from the 13 October manuscript products; the previous outputs are archived in
`data/{interim,processed}/resolution_sensitivity/_frozen_20261001/`. The migration review
of 5 October 2026 kept the four education definitions and the quintile default; portable
numerical checks passed, but the structural migration did not accept the saved optional
results as scientifically reproduced, and frozen inputs and saved outputs were not
regenerated or relabelled. The run of 14–15 October took Bogotá's exponent-2 grid to six
buffers for runtime. The six-, nine- and twelve-month station sets were added in November
2026. Until 30 November 2026 the 3 km quintile run had to reproduce the archived Bogotá
ladder (see that day's entry); until 26 November the census bands were not coded
identically across cities (shares in the 26 November entry).

### Verified execution, 16 September 2026

- All three cities completed A, native/common B, classification-only C, and matrix
  diagnostics for their retained supports. Thirty-six paired intervals used all 999
  valid draws each. São Paulo's cross-resolution estimates remain descriptive.
- All five historical Bogotá products matched the isolated reference rerun exactly,
  including the 150 bootstrap summaries from 500 draws. The reference's 30 finest-level
  coefficients also matched the maintained paper table within `1.5e-12`. The new A
  implementation matched all 150 normalized group coefficients across the Bogotá ladder
  within `1.2e-12`.
- Fresh finest distance matrices matched saved distances exactly in all cities.
  Fresh finest IDW outcomes passed their saved-exposure comparisons; A cell membership
  and weights, B frozen groups, and weighted-mean/regression anchors passed.
- All 60 matrix/outcome reconciliation checks passed, with a numerical qualification:
  eight Santiago level/outcome checks required floating-point threshold-boundary
  envelopes. Each affected unit differed by at most one hour between independent R
  reconstruction and core DuckDB arithmetic. The core outputs and `>=` thresholds were
  retained. The diagnostic envelope is `64 * machine epsilon * threshold`; it is never
  used to round exposure, adjust thresholds, or replace analytical outcomes. Bogotá
  and São Paulo reconciled without this qualification.
- The synthetic suite passed **279 checks, zero failures, errors, skips, or warnings**.
  Scripts parsed and the Makefile dry run confirmed the three optional stages. Analysis
  used Framework R 4.6.1 and the project's installed library; no package or lockfile
  changes were made. Session information and code/input hashes accompany the outputs.
- The 16-page figure packet was rendered and visually inspected, including the separate
  locality branch, missing C groups, matrix panels, and conditional interval labels.
- Raw/download/legacy data and the manuscript pipeline were not modified. Full isolated
  release reproduction and independent researcher review were not performed.

The primary Design A annual-mean gaps are city-specific:

| City | Pollutant | Finest gap | Municipio/comuna gap |
|---|---|---:|---:|
| Bogotá | PM10 | 7.264 | 1.118 |
| Bogotá | PM2.5 | 2.956 | 0.349 |
| Santiago | PM10 | 2.111 | 2.115 |
| Santiago | PM2.5 | 1.610 | 1.633 |
| São Paulo | PM10 | 0.750 | 0.206 |
| São Paulo | PM2.5 | 0.084 | 0.188 |

These are weighted Q1–Q5 differences in the repository's concentration units, conditional
on the retained inputs. Preserve each city's reporting/reference-volume conventions;
no new cross-city conversions were introduced. Fine support does not uniformly produce
a larger gap. The pattern table records non-monotonic paths without imposing them.

Coarse B coverage agrees with the pilot: Bogotá municipio has 4 covered units and
224,520 education-reporting adults for each pollutant; Santiago comuna has 12 units and
1,449,393 adults; São Paulo município has 6 PM10 units (about 1,134,538 adults) and 4 PM2.5
units (about 848,105 adults). Coverage and populations differ from A. The municipal C
classification populates only two groups in Bogotá and three in São Paulo.

The geographic audit now distinguishes 49 Bogotá adult-populated IDs without finest
polygons from the separate locality-crosswalk exclusions. The population-denominator
output separately reports retained residents, adults, education-reporting adults, and
Santiago's read-only source-census counts. Source counts for Bogotá/São Paulo were not
independently rebuilt from raw during this extension and remain explicitly unavailable
in that field. The area audit records child-area minus dissolved-union area, including
small overlaps/repair differences; it is not proof of coverage against an independent
metropolitan boundary.

Matrix summaries distinguish catalog eligibility from active-pollutant eligibility.
Per-unit `eligible_stations` and static effective-station counts use stations with at
least one observed 2023 reading of that pollutant. Eligible-edge files also retain
catalog stations without such readings. Under the current positive-weight rules, an
active eligible station contributes in at least one observed hour; these last two
station counts consequently coincide. Observed-hour distributions remain explicit.

Current optional products occupy approximately 0.5 GB, mostly inspectable geometry and
long Parquet matrices; the combined vector figure packet is approximately 6 MB. No hourly
weight tensor was retained. Rejected geographic candidates remain documented above.

### Education groupings, 1 October 2026

- `edu_quintile_split`, `edu_group3` and `edu_level` each ran at 3 km and 20 km from the
  same code revision. Every verification table matches the quintile run at that buffer:
  all checks passed, with the same eight Santiago threshold-boundary qualifications at
  3 km and descriptive-only São Paulo inference. All paired intervals (36 per run) used
  999 valid draws. Regression anchors agreed within 4e-11.
- Unit education totals matched the quintile cells (exactly, or within 4e-15 relative
  for split quintiles and São Paulo's non-integer weights). Split quintiles hold 20.0% of
  the weight each. Variances, matrices, reconciliations, point movement and populations
  by design, support and outcome were identical to the quintile run; exposure changes
  differed by at most 4e-14 relative.
- With default arguments, the generalized code reproduced all 24 saved quintile tables of
  the three cities at zero tolerance. The rerun six-band gaps equal the first run's.
- Independent data.table recomputations of the finest and coarsest Design A gaps agreed
  within 1.3e-9 (3 km) and 6.4e-9 (20 km) absolute, from summation order over up to
  9.9 million weighted adults.
- Figure packets, the 3 km versus 20 km figures and the definition comparison were
  rendered and their main pages inspected. The review script's quintile tables were
  byte-identical and its quintile figures rendered identically after the additions.

Design A annual-mean PM10 gaps, lowest minus highest group, 3 km:

| City | Support | Quintiles, geo-order ties | Quintiles, split ties | Three groups | Six levels |
|---|---|---:|---:|---:|---:|
| Bogotá | Finest | 7.264 | 5.982 | 5.725 | 6.026 |
| Bogotá | Municipio | 1.118 | 1.217 | 1.215 | 1.204 |
| Santiago | Finest | 2.111 | 2.131 | 2.168 | 4.533 |
| Santiago | Comuna | 2.116 | 2.136 | 2.168 | 4.542 |
| São Paulo | Finest | 0.750 | 0.808 | 0.818 | 1.094 |
| São Paulo | Municipio | 0.206 | 0.164 | 0.185 | 0.261 |

The geographic-order tie split changes Bogotá's headline materially. With ties split
proportionally, the finest annual-mean gap falls from 7.26 to 5.98 (PM10) and from 2.96 to
2.07 µg/m³ (PM2.5), while the PM10 IT1 gap rises from 16.5 to 21.1 hours; at 20 km the
PM10 annual-mean gap falls from 4.06 to 2.99. Santiago changes little in annual means and
by 7–8% in threshold hours; São Paulo's PM2.5 annual-mean gap changes sign (0.084 to −0.096).
The finest Design A gap reproduces the maintained regression, so the same sensitivity
applies to the paper's quintile estimates.

Split quintiles and the three groups agree closely in every city and buffer, although the
three groups compare different population shares (Bogotá 30% and 29%, Santiago 37% and
14%, São Paulo 48% and 23% at the endpoints). Six levels compare 2–9% endpoints; Santiago's
gap doubles because of its small graduate group. Within each definition, the resolution
pattern is unchanged, and Design B changes at coarse supports remain mostly selection at
3 km (Santiago comuna PM10 IT1: +96 h, of which +98 h selection) and vanish at 20 km.
With three groups, C is defined at every support except Bogotá and São Paulo municipio;
Bogotá's localidad C gap is −6.3 µg/m³ and rests on few endpoint-median areas.

#### Six levels in detail

- `--grouping=edu_level` at 3 km completed all three cities in about four minutes. The
  verification table matches the quintile run's: all checks passed, with the same eight
  Santiago threshold-boundary qualifications and descriptive-only São Paulo inference.
  All 36 paired intervals used 999 valid draws.
- Every reporting adult fell in exactly one band. Unit education totals matched the
  quintile cells exactly in Bogotá and Santiago and within 6e-15 relative in São Paulo,
  whose weights are non-integer. The regression anchor agreed within 4e-11.
- Variances, matrices, reconciliations and point movement were identical to the quintile
  run, as were populations by design, support and outcome. São Paulo's exposure changes
  differed at most 5e-16 relatively, again through summation order.
- With default arguments, the generalized code reproduced all 24 saved quintile
  profile, contrast, interval, replicate, transition, composition, variance and
  exposure-change tables of the three cities at zero tolerance (scratch recomputation).
- An independent data.table recomputation of 24 finest and coarsest Design A gaps agreed
  within 5.7e-10 absolute (Bogotá municipio, IT2 hours) and 1.5e-10 relative. These are
  summation-order differences over 3.6 million weighted adults.
- The figure packet was rendered and its main pages were inspected.

Design A annual-mean gaps, none − graduate versus the quintile Q1 − Q5:

| City | Pollutant | Finest, levels | Finest, quintiles | Coarsest, levels | Coarsest, quintiles |
|---|---|---:|---:|---:|---:|
| Bogotá | PM10 | 6.026 | 7.264 | 1.204 | 1.118 |
| Bogotá | PM2.5 | 2.078 | 2.956 | 0.208 | 0.349 |
| Santiago | PM10 | 4.533 | 2.111 | 4.542 | 2.116 |
| Santiago | PM2.5 | 2.237 | 1.610 | 2.267 | 1.633 |
| São Paulo | PM10 | 1.094 | 0.750 | 0.261 | 0.206 |
| São Paulo | PM2.5 | 0.030 | 0.084 | 0.176 | 0.188 |

The resolution pattern is unchanged: Bogotá is stable through sector and attenuates at
localidad and municipio, Santiago does not move, and São Paulo PM10 shrinks at municipality.
Endpoints differ from quintiles, so magnitudes are not comparable one-to-one. In Bogotá the
"None" level is less exposed than "Below secondary", so the none − graduate gap is smaller
than the gradient from levels 2–4. Full profiles should accompany the headline contrast.

The 20 km level run (`--grouping=edu_level --buffer-km=20`) took about 14 minutes. It
reused the 20 km quintile B exposures, whose inputs were unchanged, and wrote
`education_level/buffer_20km/` and `results/tables/resolution_multicity_education_level_20km_*`.
All verification checks passed; no Santiago boundary envelopes were needed, as in the
20 km quintile run. All 36 paired intervals used 999 valid draws. The regression anchor
agreed within 1.4e-11. Grouping-independent tables were identical to the 20 km quintile
run, except São Paulo's exposure changes (at most 5e-14 relative). The independent
recomputation agreed within 9.9e-10 absolute.

| City | Pollutant | Finest, 3 km | Finest, 20 km | Coarsest, 3 km | Coarsest, 20 km | Finest, 20 km quintiles |
|---|---|---:|---:|---:|---:|---:|
| Bogotá | PM10 | 6.026 | 3.120 | 1.204 | 0.195 | 4.059 |
| Bogotá | PM2.5 | 2.078 | 0.936 | 0.208 | -0.044 | 1.390 |
| Santiago | PM10 | 4.533 | 2.612 | 4.542 | 2.581 | 1.663 |
| Santiago | PM2.5 | 2.237 | 0.807 | 2.267 | 0.802 | 0.607 |
| São Paulo | PM10 | 1.094 | 0.746 | 0.261 | 0.220 | 0.509 |
| São Paulo | PM2.5 | 0.030 | -0.110 | 0.176 | -0.011 | -0.063 |

These are Design A annual-mean none − graduate gaps. The 20 km sample is larger (Bogotá
5.55 million reporting adults rather than 4.26 million; Santiago 3.93 rather than 1.43;
São Paulo 9.87 rather than 3.21), and wide buffers smooth exposure, so the 3 and 20 km
gaps differ in both population and exposure construction. The resolution pattern within
each buffer is the same as at 3 km. As with quintiles, Design B selection nearly vanishes
at 20 km: Santiago's comuna selection component falls from 5.79 to 0 µg/m³ (PM10).
Bogotá's B municipio level still covers only 1.08 million adults because the Bogotá D.C.
representative point lies 22.2 km from the nearest station. Wide buffers smooth hourly
peaks: Bogotá's finest IT1 gaps fall to 0.42 h (PM10) and 0.10 h (PM2.5), against 20.9 h
and 10.8 h at 3 km. `scripts/tables_images/figure_resolution_review.R` draws the 3 km
versus 20 km native-B comparison for both groupings; the level versions are
`resolution_review_education_level_buffer_{pm10,pm25}.pdf` and
`resolution_review_education_level_buffer_gaps.csv`. Its quintile outputs were unchanged by
this addition. Isolated release verification and researcher review were not done.

### Specification grid and full rerun, 14–15 October 2026

- **Snapshot.** The 1 October outputs were archived under
  `data/interim/resolution_sensitivity/_frozen_20261001/` and
  `data/processed/resolution_sensitivity/_frozen_20261001/` (including the former flat
  `results/` tables and figures). Inputs were re-frozen from the 13 October derived files
  (about 3 minutes). Every later step ran from this one snapshot. The grid script stops if
  an input manifest or `snapshot.csv` differs.
- **Robustness designs.** A/B/C ran at 3 and 20 km for all four groupings, exponent 1
  (17:32–23:05, 14 October, including one run stopped for memory contention and rerun).
  All eight verification tables pass, with the usual Santiago 3 km threshold-boundary
  qualifications and descriptive São Paulo intervals.
  - Two changes were needed:
    - the B rebuild reads the panel's `year=2023` folder, because the new `_audit/`
      Parquet broke hive-partition reading;
    - DuckDB spills to a fixed temporary folder.
  - Bogotá's 20 km B fine exposure was copied from the grid's identical exponent-1 file.
    `exposure_source.csv` records this; the copy matched the manuscript file within
    2.8e-14.
- **IDW grid.** Ten buffers ran at exponent 1 and six at exponent 2 (1, 2, 3, 5, 10,
  20 km). The exponent-2 subset was a runtime reduction: Bogotá at 20 km took 80 minutes.
  Bogotá exponent-2 times were 34 s (1 km), 162 s (3 km) and 632 s (10 km).
  - Two crashes forced a lower configuration: a bus error (external disk or swap) and a
    DuckDB out-of-memory error at 4 threads. The grid then ran with 2 threads, 16 GB, a
    spill on the internal disk, and a resumable loop (17:34, 14 October – 00:32,
    15 October).
  - Santiago and São Paulo exponent-2 files at 8, 12, 15 and 17 km remain from the first
    attempt. They are unused.
  - Grid exposures at exponent 1 equal the manuscript IDW files at 3, 5 and 20 km: 72 of
    72 comparisons, max 6.8e-14. The md5 hashes of the 43 manuscript files in
    `data/processed/idw_estimates/` were identical before and after; a Finder `.DS_Store`
    file appeared in that folder.
- **Design A grid** (27 minutes) and **panel.** All nine grid checks and all panel checks
  pass:
  - 3,840 rows;
  - decomposition identity within 1.4e-14;
  - variance identity within 7.3e-10;
  - parity with the robustness Design A rows at 3 and 20 km: 480 of 480. This uses a
    relative population tolerance of 1e-10, because exact equality of floating sums
    failed on 156 rows;
  - manuscript regression anchor: 18 of 18, within 1.3e-12.

  The variance decomposition drops 8, 12, 15 and 17 km (no exponent 2) and records the
  drop.
- **Threshold ties.**
  - Between 0.001% and 0.53% of station-hours equal a threshold exactly
    (`design_a_grid_threshold_ties.csv`).
  - For single-station units, annual means agree across exponents within 3.6e-14.
    Threshold hours differ by up to 56 hours (Santiago PM2.5), because the hourly
    $vw/w$ can round one unit in the last place below an integer threshold
    (`design_a_grid_single_station.csv`).
  - The estimator was not changed. The same arithmetic applies to the manuscript's
    threshold outcomes.
- **Tests and figures.**
  - The synthetic suite passed **1,043 checks, zero failures, errors, skips or warnings**.
  - The grid, review and variance figures were rendered and inspected. The exponent-change
    figure was corrected to connect only buffers run at both exponents.
  - Isolated release verification and researcher review were not done.

### Station sets, 21–22 October 2026

- **Run.** `make specification-station-sets` from the 14 October snapshot, at exponent 1
  on 1–20 km. Santiago and São Paulo took about two minutes per set. Bogotá's
  `both_pollutants` run overlapped a period when the machine slowed or slept (about six
  hours of wall time). Its `three_months` run took 50 minutes (20 km: 38 minutes). A
  rerun of Bogotá at 1 km took 28 s and reproduced the overnight file exactly.
- **Resume fix.** The first resume stopped because the snapshot stored the rules as
  deparsed R code, which `fread()` did not read back unchanged. The snapshot now has one
  plain row per city and set. The old file was rewritten after its input checksums were
  confirmed to match.
- **Checks.**
  - Set exposures equal the default grid wherever a set keeps a pollutant's whole
    network: 144 of 144, max 8.5e-14. That covers Santiago in both sets, Bogotá PM2.5 in
    `both_pollutants` and São Paulo PM10 in `three_months`.
  - The recomputed default Design A equals the saved grid (360 rows, zero difference).
  - Set samples nest in the default and in the buffer.
  - Both decompositions add up within 1.4e-14.
  - The São Paulo and Santiago tables equal an earlier scratch run exactly.
  - The md5 of all 5,501 existing derived and result files are unchanged.
  - The synthetic suite passed 1,062 checks, with zero failures or warnings.
- **Networks.** Bogotá keeps 47/47 stations under `both_pollutants` and 45/44 under
  `three_months`; Santiago keeps 10/10 under both. São Paulo keeps 18/18 under
  `both_pollutants` and 28/18 under `three_months`, which drops the five December-only
  PM2.5 records and Pinheiros (November–December).
- **Results.** Bogotá and Santiago gaps keep their signs and barely move. In São Paulo:
  - `both_pollutants` keeps 71% of the 3 km PM10 sample and raises its mean gap from 0.75
    to 1.25;
  - `three_months` removes 0.91 of 2.86 million adults from the 3 km PM2.5 sample and
    doubles its IT2 gap (19.4 to 39.4 hours);
  - the município PM2.5 gap stays above the finest gap at 3 and 20 km under both sets.

  The interpretation is in the coauthor review note.

## Harness client reviews — 21 September to 21 October 2026

Moved from `harnesses.md` on 21 October 2026 when that page was rewritten around a
control matrix; the text is unchanged.

Shell parsing does not prove that arbitrary shell/Python/R commands cannot write a protected
input. Read-only mounts and filesystem permissions are the stronger boundary. Adapter tests
do not demonstrate client trust. On 21 September 2026, installed Codex CLI 0.154.0-alpha.6.2
reported this project hook enabled/trusted, and the live shell tool denied a harmless invalid
Git option before execution. No trust setting was changed. See [measured scope and remaining
deployment checks](#machine-enforcement-record). Claude live operation remains unverified.

### Client review — 5 October 2026 (updated 20 October)

Updated 20 October 2026: the VS Code extension and the terminal CLI both run Claude Code
2.1.304; Codex CLI is 0.155.1. (The 2.1.267 recorded on 5 October was the terminal CLI;
the extension bundles its own binary.) Direct `AGENTS.md` loading needs 2.1.277+, an enabled
built-in plugin and a user-level setting, and stops when a `CLAUDE.local.md` exists
([official memory documentation](https://code.claude.com/docs/en/memory)). `CLAUDE.md`
therefore contains only `@AGENTS.md`, which loads it in every version without duplication.
`AGENTS.md` itself uses no `@` imports, because Codex would read them as plain text.
Loading was verified on 20 October with an `InstructionsLoaded` hook passed through
`--settings` to a headless session: each rule's import appears with load reason `include`.
The imports expand at session start, so the four shared rules (about 6,800 tokens together
with `AGENTS.md`) are in context from the first turn; `paths:` now scopes only the wrapper.
A one-turn probe without tools confirmed that a command's `@` reference attaches the
workflow file. Claude Code applies a project's `permissions.allow` rules only after
the workspace trust dialog is accepted; this repository had not been trusted, so those
rules were ignored.

Written project rules are instructions, not enforced controls. Claude's native `Edit` deny
rules now include downloads as well as raw, legacy and lockfile paths. `Read` and `Edit`
path rules cover built-in file reading/editing; native `Write(path)` rules are unsupported.
[Official permission documentation](https://code.claude.com/docs/en/permissions) explains
these distinctions. Bash and external tools require separate controls. Shared hook tests
exercise policy parsing, not live Claude dispatch. Rules under `.claude/rules/` retain
supported native discovery metadata and links to canonical shared requirements.

Codex discovers hierarchical AGENTS instructions under its [official loading rules](https://developers.openai.com/codex/guides/agents-md).
Its [configuration precedence](https://developers.openai.com/codex/config-basic) means the
project's `on-request` setting does not override a managed `never` policy. This implementation
session uses managed no-escalation permissions and read-only Git metadata; project settings
remain a fallback declaration. Native command-rule evaluation and shared guard tests are
bounded evidence. No other harness-specific wrapper was found in the repository inventory;
adding a new harness still requires native loading and enforcement verification.

### Machine enforcement record

Moved from `doc/ai/host-enforcement.md` on 21 October 2026; the text is unchanged
except for heading levels. The current policy description is in
[Codex machine policy](../ai/harnesses.md#codex-machine-policy).


Current observation, 5 October 2026: Codex CLI 0.155.1 and Claude Code 2.1.267 are installed.
`/etc/codex/requirements.toml` and its managed hook exist and are root-owned, with a managed
`research_no_publish` profile and allowed approval policy `never`. This session declares
Git metadata read-only and forbids escalation. Native Codex rule evaluation forbids add,
commit and push, and leaves status unmatched; evaluation executes none of those commands.
Shared adapter tests pass. These observations do not prove every client/tool boundary or
live Claude hook dispatch. The deployment and fixture account below is historical evidence
from 21 September; its “not installed” and “Claude absent” statements describe that date.

Status recorded on 21 September 2026 for Codex CLI `0.154.0-alpha.6.2` on macOS.
The user selected **every Codex project on this Mac** as the deployment scope.

#### What is active

The installed app server's `hooks/list` returned the project's `preToolUse` hook as
enabled and trusted, matching `^(Bash|apply_patch)$`. Its current trust hash was
`sha256:3c1ff62b2892b99bcb1b4c1c08431bb5678c1c5c5e1212e8aaaef1e2990cb697`.
No hook trust or activation setting was changed.

A live shell-tool request containing `git --idb-hook-probe` was denied by PreToolUse
before execution with the inspection-only policy reason. This is a harmless invalid Git
option even if a client misses the hook. Ordinary Git inspection succeeded. No commit,
push, or staging command was executed. This verifies this tool path and client state;
it does not establish every tool's behavior or protection after an upgrade/config change.

The current session declares `.git`, `.codex`, and `.agents` read-only. This checkout's
actual and common Git directories both resolve to `.git`. Claude Code is absent from
PATH, so live Claude dispatch remains unverified.

#### Prepared machine policy

[Managed requirements](../../tools/harness/managed-requirements.toml) define a single
permitted profile, `research_no_publish`, with workspace editing, read-only root Git
metadata, no sandbox escalation, and no command network access. Credential paths are
denied. A host-owned Git hook reuses the repository's command policy; native rules
explicitly forbid `git commit` and `git push` as well as staging/history mutations.
Project hooks remain enabled alongside the managed hook.

MCP servers, apps/connectors, plugins, and browser/computer-use capabilities are disabled
because they can publish without the Git executable. Web search is left available.
This intentionally restricts package downloads, online acquisition, Docker socket use,
and external integrations in Codex sessions. Researchers can perform those activities
outside the agent session. Existing analysis code and environment declarations are unchanged.

The profile retains broad filesystem read access for existing research tools and external
legacy inputs, with explicit credential exclusions. It is not a complete secret-discovery
policy: credentials may exist elsewhere or in inherited environment variables. Offline
command execution and disabled publishing capabilities are separate protections.

#### Fixture results and topology limits

Run `python3 -B tools/harness/verify_host_profile.py` in a normal macOS Terminal with
Python 3.11+ and this installed Codex version. Running a sandbox inside an existing agent
sandbox may require host execution; the fixture invokes no model, Git mutation, or remote
service. It creates and removes only disposable files.

Ten checks passed: workspace write; metadata read; denial of writes to root metadata,
explicitly registered nested metadata, an explicitly registered common-directory fixture,
an explicitly protected policy directory, and a metadata symlink; denial of metadata
rename; denial of a dummy credential read; and denial of loopback networking. Protected
fixture contents remained unchanged. This tests the candidate profile with fixture paths;
it is not evidence that system requirements or feature restrictions have been deployed.

An earlier fixture showed that unregistered nested `.git` directories remained writable.
The client also rejected read-access glob paths. Therefore, before using a parent directory,
linked worktree, submodule, or bare repository as a workspace, register the actual Git and
common directories as **exact read paths** in the administrator-owned profile and repeat
the check. The installer registers this checkout's actual/common directories automatically.
It does not discover every nested or future repository on the Mac. Opening each ordinary
checkout at its own root uses the standard `.git` protection.

Arbitrary programs can construct Git objects in unrelated writable paths; literal-command
hooks cannot interpret all program semantics. Do not describe this policy as a proof that
every possible Git-equivalent computation is impossible. It protects registered metadata
and removes the tested publishing channels in supported clients.

#### Install and verify

**Not installed in this session.** `/etc/codex/requirements.toml` was absent, and
`sudo -n /usr/bin/true` reported that a password is required. No system policy was changed.
The researcher must enter the administrator password locally; never send it to an agent.

From the repository root in your own Terminal:

```sh
sudo sh tools/harness/install_managed_policy.sh
```

The [installer](../../tools/harness/install_managed_policy.sh) creates root-owned files
under `/etc/codex/`, refuses to overwrite an existing policy/hooks directory, and performs
Git inspection only. Review this bundle before running it. Installer shell syntax was
checked; privileged installation itself has not been executed.

After installation, restart the affected Codex clients. Inspect effective requirements
and hook metadata through `configRequirements/read`, `config/read`, and `hooks/list` in
the installed app-server API. Confirm the managed profile, approval policy, feature pins,
empty MCP allowlist, root-owned hook files, and all actual/common directory restrictions.
Higher-precedence cloud/MDM policy may alter the result. Verify that a client cannot select
full access or override the managed restrictions; do this through configuration inspection,
not a real commit or push. Recheck the harmless invalid-option probe and allowed inspection.

Check a normal workspace edit, Git inspection, and the synthetic suite in a new session.
Never test forbidden Git commands against real history or a remote. Record each client
version and actual result. Until these deployment checks pass, machine-wide enforcement
remains pending. An administrator can roll back by removing only these installed files
after reviewing their ownership and contents, then restarting the client; agents must
not remove or weaken the policy themselves.

The official [permission-profile documentation](https://learn.chatgpt.com/docs/permissions)
defines filesystem and network boundaries. [Managed configuration](https://learn.chatgpt.com/docs/enterprise/managed-configuration)
documents enforceable requirements and their client/version limits. These support the
deployment design; the measured fixture and live-hook results above are local evidence.

## Station summaries and manuscript figures — 30 September 2026

`compute_station_scatter_inputs.R` exposes four pollution summaries, four socioeconomic
context tables and their joins. Section III saves the existing four station Parquets.
Bogotá retains its 3 km context; CDMX, Santiago and São Paulo retain their containing-area
definitions. All seven remaining manuscript figure recipes now keep named plots before
saving: monitoring, station scatter, population maps, education/pollution maps, concentration
densities, exposure densities and temporal figures. Comments follow the distance-band recipe.

The new `join_station_scatter_inputs()` preserves the existing left join and integer match
indicator. The convenience builder still works. Exposure densities now consume explicit
exposure tables and small weight tables from `compute_exposure_quintile_weights()`; they no
longer discover inputs from a root folder. Maps copy census tables before data.table changes.
Station plots save only when asked; hourly bar/ridge functions no longer print or change the
global theme. Scientific calculations, thresholds, membership and output names are preserved.

The graph contains 333 declarations, with city station/context/coverage/weight/plot checkpoints
and separate writers. Public stage names remain available. Removed eight transitional
adapters; `generate_panel_air_quality` and `prepare_station_temporal` are the two remaining
ones. Optional analyses, validation, operational relocation and cutover are still pending.

Evidence: `data/verification/reader-figures-20260930/` (local, ignored).

- Preserved the incoming code before editing. Each revised recipe ran in a fresh R process
  without a targets cache or orchestration loader; only output roots were redirected.
- Both manual and targets routes agree with the preserved implementation's station tables
  at `1e-10`, including schemas, ordering and identifiers: Bogotá 48 stations / 45 matched;
  CDMX 39 / 30; Santiago 10 / 9; São Paulo 34 / 27. All four saved Parquets agree as well.
- Both routes reproduce the same 105 figure filenames: 36 monitoring, 28 scatter, four
  population maps, four education/pollution maps, seven concentration, 16 exposure-density
  and ten temporal figures. All rendered pixels agree: PDFs rasterized at a 1,000-pixel
  maximum dimension; PNGs compared at their original dimensions. This is not PDF byte or
  vector-object equivalence. Visually inspected representative scatter, population-map and
  episode-duration panels; caption/estimand review remains separate.
- Executed an isolated 128-target subset using the actual manuscript commands and existing
  upstream file checkpoints. A no-op run retained all timestamps. Deleting a generated PDF
  and station Parquet regenerated them while reusing the plots, station calculation and
  another city's outputs. No production analytical outputs were replaced.
- All 286 recorded input-file SHA-256 hashes remain unchanged. These are prepared-input
  comparisons, not validation of provider provenance, source freshness or a release baseline.
- All 75 manifest-selected figures produced by these recipes exist in both isolated output
  trees. The manuscript-reference check finds no unmapped or unused destinations, but still
  exits with an error because `doc/paper/data_appendix.tex` is absent. No export or manuscript
  compilation was performed.
- Portable fixtures check active/unmatched stations, partial socioeconomic missingness,
  non-mutation, positive population weights, year selection and weighted tail trimming.
  Actual station/figure target commands also exercise alternate inputs, missing-file recovery,
  changed inputs/settings/functions, no-op reuse and unaffected-city caching.

Used Framework R with `--vanilla` and the restored R 4.6 project library. Initial verification
harness errors concerned plot capture and ancestor selection; both were corrected without
changing the scientific functions. Two initial fixture failures expected the wrong name/type
for the existing match indicator; corrected the expectations to `matched_socio_context`.
The final synthetic suite passed **646 assertions**, with zero failures, errors, skips or
test warnings. All **561 reader/inventory assertions** passed; 103 active documentation
links resolve, 150 R files parse, changed R lines fit 92 characters, and the Git whitespace
check passes. Final recipe formatting retains the expressions that were executed above.
Sandbox CPU probes and temporary-directory cleanup emit messages outside the test results.

Marcos reports rerunning all recipes revised before this batch. The inventory records that
as author-reported execution, including imputation and its diagnostics; it is distinct from
the isolated comparisons above. GUI RStudio review of this batch, temporal input regeneration,
full-year imputation validation, manuscript compilation and isolated release reproduction
remain unverified. This batch does not change the default scheduler.

## Descriptive summaries — 30 September 2026

`compute_descriptive_tables.R` now follows the distance-band recipe's step comments.
Section I shows the sources, shared settings and paths. Section II retains city tables
for six families: missingness, station counts, annual WHO comparisons, hourly threshold
exceedances, education-quintile availability and census population. Section III saves
them in the same order. The large panels and individual census records remain on disk.

The scientific functions already existed in subject modules. Removed the broad descriptive
adapter and added `write_missing_proportions()` for the four dimension tables. Existing
callers may still request saving through `compute_missing_proportions(out_dir = ...)`;
its default returns tables without writing. Census column selection now explicitly uses
`all_of()` to avoid a pre-existing tidyselect warning, with the same selected columns.

Targets calls the scientific functions for each city and caches manageable tables.
Separate file writers report all **41 files**, and rendering consumes the required file
families by filename. The public `compute_descriptive_tables` stage remains available.
The shared settings preserve PM10/PM2.5, four missingness dimensions, the availability
measure and the existing analysis year. WHO comparisons still include all available years.

Evidence: `data/verification/reader-descriptives-20260930/` (local, ignored).

- Preserved the incoming code and recorded **200 input-file SHA-256 hashes**. The previous
  adapter, direct recipe and actual target execution agree on every intermediate table
  and all 41 saved files' contents at `1e-10`, including schemas and row membership.
  Unspecified DuckDB group order is normalized for comparison; this is not a byte-equality
  claim. All 200 input hashes remain unchanged.
- The recipe ran in a fresh R process without targets or the pipeline loader. Outputs
  were redirected to the isolated evidence folder. The actual targets also ran with a
  separate store and output root; all **18 affected LaTeX tables** match formatting from
  the preserved summaries. The two distance-band panels were rendered from an existing
  checkpoint and are outside this batch's numerical comparison.
- Synthetic checks cover stored-row missingness, no computation writes, writer round trips
  and failures, alternate input roots, all 41 output paths, no-op caching, deleted Parquet
  and CSV recovery, added/removed source files, unchanged-city caching, and changed
  year/function settings. They check station counts and annual mean-of-station-means
  against small hand-computed examples.
- Final synthetic suite: **622 passed; zero failures, errors, skips or test warnings**.
  Used Framework R with `--vanilla` and the restored R 4.6 project library. Sandbox CPU
  probes and temporary-directory cleanup emitted messages outside the test results.
- All **561 reader/inventory assertions** passed. Changed R lines fit 92 characters;
  active documentation links and the Git whitespace check passed.
- Initial fixtures omitted the panel's year field and placed UTC observations at a year
  boundary; corrected those fixtures without changing production timestamp handling.
  Also corrected test assumptions about Arrow classes and target-manifest ordering.

Comments now state that missingness uses stored station-hour rows, rather than a complete
calendar. No denominator, threshold or timestamp definition was changed. The existing
timezone review must cover DuckDB calendar extraction as well as partition-year selection.
Source preparation, input freshness/provenance, GUI RStudio review, full manuscript
compilation, containers and isolated release reproduction remain unverified in this batch.
Production analytical outputs were not replaced. Station summaries and remaining figures
are next; optional/validation cleanup and operational cutover remain pending.

Suggested review/commit groups (recommendations only; no staging, git commit or git push):

1. `refactor: expose descriptive summaries before saving`:
   `scripts/process_data/compute_descriptive_tables.R`, `_targets.R`,
   `config/analysis_settings.R`, `src/general_utilities/process/diagnostics.R`,
   `src/pipeline/stage_names.R`, `tests/check-targets-contracts.R`,
   `tests/testthat/test-descriptive-workflow.R`,
   `tests/testthat/test-rendering-checkpoints.R`. The removed adapter was untracked.
2. `docs: record descriptive parity and clarify coverage comments`:
   `scripts/tables_images/render_missing_tables.R` (comment only),
   `doc/ai/rules/r-style.md`, `doc/ai/architecture.md`, `doc/ai/implementation.md`,
   `doc/planning/remaining-work.md`, `doc/planning/targets-migration.md`.

Review shared-file hunks alongside their pre-existing migration changes.

## Distance-band summaries — 30 September 2026

Polished Marcos's step comments in `render_census_tables.R` and
`generate_exposure_plots.R`. Both retain identical parsed expressions. The wording now
identifies LaTeX character vectors, mean-concentration plots and the observed-plus-imputed
panels behind the robustness figures. Keep this concrete comment style in subsequent recipes.

`compute_distance_band_descriptives.R` now shows geographic reads, four area tables,
four city summaries and a combined table. Section III saves the existing Parquet and CSV.
Unchanged radii and city indicators are named in `config/analysis_settings.R`; the
scientific function implementations are unchanged. Their comments now distinguish weighted
population statistics from unit counts, schooling ranges and unweighted mean unit density.
Targets reuses the geographic objects read for distance matrices and computes summaries
separately by city. Its file writer returns both actual paths. Census rendering selects
the Parquet explicitly; the former distance-band stage adapter is removed.

Evidence: `data/verification/reader-distance-bands-20260930/` (local, ignored).

- Snapshotted the incoming code and recorded hashes for the 12 prepared input files.
  The preserved adapter, standalone recipe and actual target commands agree on four area
  tables, four city summaries and the **342-row combined table**, at `1e-12`.
  All 12 prepared inputs retain their SHA-256 hashes after verification.
- Both saved formats are byte-identical across all three routes; both downstream LaTeX
  panels are identical. The new census-table target reads the writer's explicit file list.
  The recipe executed in a fresh R process before loading targets definitions.
- Hand-computed fixtures check weights, missing education, inclusive distance boundaries,
  unmatched units in the metropolitan total, the two density definitions and no computation
  writes. Actual target commands on isolated four-city fixtures verify alternate input
  roots, no-op caching, recovery of either deleted output without recomputing summaries,
  changed census contents, unaffected-city caching and changed radius settings.
- Final synthetic suite: **587 passed; zero failures, errors, skips or test warnings**,
  using Framework R with `--vanilla` and the restored R 4.6 project library. Sandbox CPU
  probes and temporary-directory cleanup emitted messages outside the test results.
- All **561 reader/inventory assertions** passed. Changed R lines fit 92 characters;
  active documentation links and the scoped Git whitespace check passed.
- Initial verification needed an explicit project-root path for manifest inspection under
  testthat and a common data-frame representation when comparing Arrow reads with cached
  data.tables. Corrected these test assumptions and reran the checks successfully.

No production analytical outputs or source inputs were changed. Existing prepared inputs
were consumed; source preparation, provenance, full release reproduction and GUI readability
review were not repeated. Bogotá's identifier-reconciliation message occurs in all three
routes; numerical parity does not establish the scientific validity of those matches.
The broader descriptive script, station summaries and remaining figures are still pending.

Suggested next commit groups (recommendations only; no staging, git commit or git push):

1. `refactor: expose city distance-band summaries before saving`:
   `scripts/process_data/compute_distance_band_descriptives.R`, `_targets.R`,
   `config/analysis_settings.R`, `src/pipeline/stage_names.R`,
   `src/general_utilities/process/diagnostics.R`, `src/general_utilities/process/geo_ids.R`,
   `tests/testthat/test-distance-band-workflow.R`. The removed adapter was untracked.
2. `docs: record distance-band parity and rendering review`:
   `doc/ai/implementation.md`, `doc/ai/architecture.md`,
   `doc/planning/remaining-work.md`, `doc/planning/targets-migration.md`.

Review shared-file hunks alongside their pre-existing migration changes.

## Tables and exposure figures — 30 September 2026

The four table recipes and `generate_exposure_plots.R` now source their scientific modules
directly, read saved summaries, retain named LaTeX or plot objects, and save in Section III.
Shared rendering choices moved to `config/analysis_settings.R` without changing values.
Formatting and file-writing targets are separate; public stage names and artifact paths
remain unchanged. Removed the five corresponding adapters. Manuscript export rejects a
required file that current targets did not report, even when an older file exists on disk.

Evidence: `data/verification/reader-rendering-20260930/` (local, ignored).

- Preserved the incoming functions, recipes, adapters and graph before editing. Compared
  their execution with the revised recipes and actual target commands using the existing
  saved summaries. No upstream estimation or production output was rebuilt.
- All **24 LaTeX files are byte-identical**. Plot layers and labels agree for **54 figures**
  at `1e-10`; all 54 PDF rasterizations are identical at a maximum dimension of 1050 pixels.
  The output filenames agree and all **37 manuscript-selected artifacts** exist. Three PDF
  previews were visually inspected, covering education, income and imputed exposure.
- Each of the five recipes also completed in its own fresh R process without a loader or
  targets cache. Their tables and PDF rasterizations match the comparison above.
- A synthetic graph using the actual station-table target commands tests alternate input
  directories, first execution, no-op caching, deleted-output recovery without reformatting,
  and changed input contents. Other checks cover LaTeX values, input preservation, writer
  errors, observed/imputed filename selection and rejection of stale export artifacts.
- Final synthetic suite: **567 passed; zero failures, errors, skips or test warnings**.
  Used Framework R with `--vanilla` and the restored R 4.6 project library. Sandbox CPU
  probes and temporary-directory cleanup emitted messages outside the test results.
- All **561 reader/inventory assertions** passed. Changed R lines fit 92 characters;
  active documentation links and the scoped Git whitespace check passed.
- Initial checks exposed a missing direct source of formatting helpers, a fixture that
  treated upstream directory outputs as files, and an expected writer-error warning.
  Corrected the source, readers/fixtures and negative test, then reran the checks above.

These results establish rendering parity on saved inputs. They do not establish input
freshness, scientific validity, a GUI RStudio walkthrough, LaTeX/manuscript compilation,
container execution or complete release reproduction. Broader descriptive computation and
the remaining figures are next; optional/validation cleanup and operational cutover remain.

Suggested review/commit groups (recommendations only; no staging, git commit or git push):

1. `refactor: expose table and exposure plot objects before saving`:
   the five recipes above; `src/general_utilities/plot/latex_tables.R`,
   `src/general_utilities/plot/exposure_figures.R`, `config/analysis_settings.R`,
   `_targets.R`, `src/pipeline/stage_names.R`, `src/pipeline/contracts.R`,
   `tests/testthat/test-rendering-checkpoints.R`, `tests/check-reader-workflows.R`,
   `tests/check-targets-engine.R`; the obsolete adapters were untracked. Documentation-only
   header corrections also touch `src/general_utilities/base_utils.R` and
   `src/general_utilities/theme_paper.R`.
2. `docs: record table and exposure rendering verification`:
   `doc/planning/remaining-work.md`, `doc/planning/targets-migration.md`,
   `doc/ai/architecture.md`, `doc/ai/implementation.md`.

Review this batch's hunks separately from pre-existing changes in shared files.

## Imputation recipes and author review — 24 September 2026

Polished comments and layout in the four city recipes, distance matrices, outliers, IDW
and observed exposure. Seven retain identical parsed expressions to the incoming working
tree. Observed exposure retains every city/group call and the buffer loop; a first-buffer
initializer makes its body executable line by line in RStudio. Results remain named by
buffer and saving follows computation order. All changed R files fit 92 characters.

The next batch covers hourly imputation, imputed exposure, imputation count summaries and
imputation diagnostic figures. Their scripts now source scientific modules directly and
show the input/output paths, city calls, returned objects and saves. Removed their three
transitional stage adapters. The graph calls the same scientific functions explicitly:

- Each city owns one imputed panel, its prediction file and a new small pollutant-count
  checkpoint. The combined count table is saved separately. The OLS formula, minimum
  sample requirements, year, station identifiers and pollutant selection are unchanged.
- Imputed IDW retains the four main vintages, 2023, 3 km and education quintiles. Each
  city's estimates are cached separately; the combined tables use their original schemas.
- Diagnostic functions return plots without writing. `summarize_imputation_ratios()`
  exposes station means, missing-hour counts, ratios and education ranks. Script Section
  III saves the same sixteen PDFs. Targets caches those plots separately from their files.

Evidence: `data/verification/reader-imputation-20260924/` (local, ignored):

- `before/` preserves the incoming author-edited recipes and definitions. `compare.R`
  runs preserved implementations, new recipes and actual graph commands on isolated
  four-city fixtures. **57 Parquet comparisons** and **32 plot-layer comparisons** passed
  at `1e-12`. Comparisons include the observed-exposure formatting change. The new count
  sidecars are additional outputs; pre-existing panel and regression contents agree.
- Manual and target commands each rendered all sixteen diagnostic PDFs. Two fixture PDF
  previews were visually inspected. Real-data figures and manuscript captions were not.
- The observed-regression toy produces the same 42 warnings in both versions: 28
  essentially-perfect-fit warnings and 14 NaN warnings. `check-observed-warnings.R` records
  and compares them in `warnings.txt`; these fixtures do not validate real-data inference.
  The first comparison also reported a fixture-global name collision with the census
  target during manifest inspection; no production graph command was changed for it.
- `test-imputation-workflow.R` checks hand-computed station ratios, observed-data
  preservation (alongside the existing model test), city-specific dependencies, no-op
  caching, deleted count/prediction/partition recovery, settings invalidation, and PDF
  regeneration without rebuilding cached plots. The first new cache assertion compared
  unsorted metadata rows; sorting by target name fixed that test assumption.
- Final synthetic suite: **452 passed; zero failures, errors, skips or test warnings**,
  using Framework R with `--vanilla` and the existing R 4.6 project library. Sandbox CPU
  probes and temporary-directory cleanup emitted messages outside the test results.
  All 555 reader/inventory assertions passed; changed-document local links resolve and
  the scoped Git whitespace check passed.
- Marcos reports successful local runs of the eight reviewed scripts. The inventory
  attributes that evidence explicitly and leaves scientific inquiry/release acceptance
  pending. The previously missing São Paulo weighting-area source now exists; contents
  and provenance were not re-audited in this batch.

No production analytical outputs, protected sources, frozen inputs, package versions or
lockfile were changed. No GUI RStudio walkthrough, container build, full-data imputation
or isolated release reproduction was run. Broader descriptive summaries and other
rendering recipes remain next; scientific cutover and Santiago 2024 alignment stay pending.

Suggested review/commit groups (recommendations only; no staging, git commit or git push):

1. `style: polish the reviewed processing recipes`:
   `scripts/process_data/process_bogota_data.R`,
   `scripts/process_data/process_cdmx_data.R`,
   `scripts/process_data/process_santiago_data.R`,
   `scripts/process_data/process_sao_paulo_data.R`,
   `scripts/process_data/generate_distance_matrices.R`,
   `scripts/process_data/detect_outliers.R`,
   `scripts/process_data/estimate_idw.R`,
   `scripts/process_data/estimate_exposure.R`.
2. `refactor: expose imputation estimates and diagnostic plots`:
   `config/analysis_settings.R`, `_targets.R`, `src/pipeline/stage_names.R`,
   `src/general_utilities/process/imputation.R`,
   `src/general_utilities/plot/imputation_diagnostics.R`,
   `scripts/process_data/impute_missing_hourly.R`,
   `scripts/process_data/estimate_exposure_imputed.R`,
   `scripts/tables_images/figure_imputation_diagnostics.R`,
   `tests/testthat/test-imputation-workflow.R`; retire the three former adapter files
   `src/pipeline/stages/impute_missing_hourly.R`,
   `src/pipeline/stages/estimate_exposure_imputed.R`,
   `src/pipeline/stages/figure_imputation_diagnostics.R` (they were untracked).
3. `docs: record reported runs and imputation migration evidence`:
   `doc/planning/remaining-work.md`, `doc/planning/targets-migration.md`,
   `doc/ai/architecture.md`, `doc/ai/implementation.md`.

These groups cover this batch. Review pre-existing diffs in shared files separately.

## Outliers, IDW and observed-exposure recipes — 24 September 2026

Three recipes now use direct scientific calls and explicit input/output paths. Outlier
and IDW functions retain their existing streaming writes; their returned paths remain
named objects. Observed-exposure computation returns inspectable city/buffer tables and
Section III saves them. The writer creates its own output directory. Shared settings
retain the existing values: 2023, IDW buffers 3/5/20 km, power 1, regression buffers 3/5 km,
and the existing temporal/spatial missingness behavior.

Targets calls the same functions and separates exposure computations from writers.
Individual census/group files remain file-backed. Each IDW target owns a complete
city/vintage family and serializes buffer/grouping writes. Removed the unused core
specification/path helpers and observed-exposure adapter; other adapters remain pending.

Evidence: `data/verification/analytical-recipes-20260924/` (local, ignored):

- `before/` preserves the incoming implementations and recipes. `compare.R` redirects
  input/output folders into isolated fixtures and executes old adapters, new recipes and
  actual graph commands. All 124 Parquet comparisons passed at tolerance `1e-12`, including
  schemas, row order and contents. Fixtures cover five contexts, all buffers, income reuse,
  missing education and station data on both sides of a year boundary. This does not
  reproduce the production datasets or validate the deferred Santiago 2024 specification.
- Small fixture outcomes produced covariance-square-root warnings in all three routes;
  the resulting missing standard errors agreed. Finite regression/golden-value checks
  remain in the synthetic suite. The comparison is not evidence about real-data inference.
- The comparison initially exposed a missing output-directory creation after extracting
  the writer. This was fixed in `save_table_parquet_csv()`; the complete comparison rerun
  passed. An initial checkpoint test lacked required label columns; its fixture was fixed.
- `test-exposure-targets.R` executes production writer commands in an isolated targets
  store. It checks no-op reruns, regeneration of deleted Parquet and CSV outputs without
  re-estimating tables, input invalidation, file-backed population targets and city-specific
  dependencies. Existing distance/target tests retain the wider invalidation checks.
- Final synthetic suite: **418 passed, zero failed/errors/skipped/test warnings**, using
  the Framework R executable with `--vanilla` and the existing R 4.6 project library.
  Sandbox CPU-probe and temporary-file-cleanup messages occurred outside test results.
  The changed recipes, settings, graph and new tests satisfy the 92-character limit.

No production census, IDW, exposure or manuscript outputs were regenerated. No protected
inputs, frozen resolution inputs, package versions or lockfile were changed. The legal
metro alternative is not substituted for Gran Santiago. Marcos deferred 2024 geographic
population alignment in [remaining work](remaining-work.md); 2017 remains main.
Imputation, summaries/rendering and tooling migration remain next; cutover remains pending.

## City geography separation and recipe style — 24 September 2026

The author-edited Bogotá download/processing recipes are the layout references. Shared
guidance now requires **92 characters**, grouped paths in Section I, concrete step comments,
named results and ordered saving. English corrections preserve that layout. Removed an
empty trailing argument from the Bogotá station-catalog call. Early source checks remain:
the 2018 census extractor otherwise skips a missing department archive. Availability checks
do not verify provenance, schemas or scientific completeness.

CDMX, Santiago and São Paulo now have separate geographic acquisition and preparation APIs.
Acquisition returns preserved sources; preparation consumes explicit local paths and returns
spatial objects; writers save derived GeoPackages. The recipes, `city_process()` convenience
interface and seven target commands use these functions. Removed the unused helper that
required geographic sources to share a folder. Santiago's optional administrative boundary
has its own preparation recipe; it remains outside the manuscript graph. The inventory now
covers **58 entry points**. These changes supersede the pending-separation status below.

Evidence under `data/verification/city-geography-20260924-183629/`:

- `before/` preserves the incoming working-tree definitions and callers, including the
  author's Bogotá edits. `compare.R` checks 111 unchanged shared function definitions and
  all four city configurations; only seven of 144 target declarations changed.
- Ten fixture comparisons are identical to the preserved implementation. Cases include
  Santiago 2017 representative-point membership and keys, both Santiago 2024 boundary
  definitions at commune/block levels, São Paulo tract-key derivation and weighting codes.
- `compare-real.R` compares old computations, current recipe calls and target commands on
  existing sources: CDMX municipalities (63) and AGEBs (5,913), Santiago 2024 communes (39),
  São Paulo municipalities (39) and census tracts (30,815). Attributes, order, geometry and
  CRS agree exactly. Separate old/new GeoPackage round trips agree; source hashes are
  unchanged. Only isolated comparison outputs were written.
- Final synthetic suite: **402 passed; zero failures, errors, skips or test warnings**,
  using the framework R executable and existing project library with `--vanilla`.
  An initial run caught a misplaced São Paulo script section (fixed) and a fixture that
  compared pre-serialization rings with Shapefile rings (fixed to read the preserved
  source). The isolated comparison harness also required a namespaced-call parsing fix.
- Target tests exercise no-op reruns, deleted outputs, changed inputs/configuration and
  writer changes. Fixture tests cover missing local inputs, source immutability, truncated
  Santiago responses and separate preparation/saving. Cached acquisition-source reuse was
  exercised; live downloads were not.
- Final static checks preserve 37 station/pollution/census/writer assignments, confirm
  that all nine city recipes and the graph parse within 92 characters, and pass all
  555 inventory/reader assertions. Checked local documentation links resolve. Whitespace
  checks pass for this batch; protected-source and lockfile Git paths have no changes.

Real comparisons execute geography calls, not whole city pipelines. Section I availability
checks for unrelated census/pollution branches were skipped only in that comparison harness.
No full census/pollution reproduction, GUI RStudio review, live acquisition, container build
or release verification was run. Three Santiago 2017 sources, the São Paulo weighting source,
a reviewed comparison baseline and the manuscript appendix remain unavailable. The optional
Santiago boundary has fixture parity; its real-source comparison remains pending. Existing
download setup helpers can still install missing packages; removing that legacy behavior
remains part of the broader loader cleanup. They were not executed in this verification.
No packages, lockfile, protected inputs or production analytical outputs were changed.

Sandbox CPU probes and temporary-directory cleanup emitted diagnostics outside the passing
test report. The old Santiago builder also warned about its fixed temporary directory during
repeated fixture comparisons; the new preparation function uses a unique temporary directory.

Suggested review/commit groups (recommendations only; no staging, `git commit` or `git push`):

1. `style: adopt Bogota recipe layout and the 92-character limit`:
   `scripts/download_data/download_bogota_data.R`,
   `scripts/process_data/process_bogota_data.R`, `doc/ai/architecture.md`,
   `doc/ai/rules/r-style.md`, `doc/ai/workflows/new-process-script.md`,
   `doc/ai/workflows/review-r.md`, `doc/ai/roles/r-reproducibility-reviewer.md`.
2. `refactor: separate geographic acquisition and preparation across cities`:
   `src/city_specific/cdmx.R`, `src/city_specific/santiago.R`,
   `src/city_specific/sao_paulo.R`, `src/city_specific/preparation.R`,
   `src/city_specific/processing.R`, `_targets.R`,
   `scripts/download_data/download_cdmx_data.R`,
   `scripts/download_data/download_santiago_data.R`,
   `scripts/download_data/download_sao_paulo_data.R`,
   `scripts/process_data/process_cdmx_data.R`,
   `scripts/process_data/process_santiago_data.R`,
   `scripts/process_data/process_sao_paulo_data.R`,
   `scripts/process_data/prepare_santiago_alternative_geography.R`,
   `tests/check-targets-contracts.R`, `tests/testthat/test-offline-preparation.R`,
   `tests/testthat/test-geography-separation.R`, `doc/HOW_TO_RUN.md`,
   `doc/planning/remaining-work.md`, `doc/planning/targets-migration.md`,
   `doc/ai/implementation.md`.

These are review groups for this batch, not instructions to include every earlier diff in
those files. Keep the pre-existing migration changes with their corresponding review groups.

## Bogotá geography separation — 24 September 2026

`bogota_download_geography()` acquires preserved source files and returns paths.
`bogota_prepare_metro_area()` consumes explicit local archive/locality paths and returns
an `sf` object; it has no network or analytical-output arguments. `write_geopackage()`
owns saving. The recipe, targets and complete `city_process()` interface use that split.
The former combined `bogota_download_metro_area()` API and its repository callers were
replaced. Bogotá's module now declares its dplyr requirement rather than its recipe.

The download recipe no longer writes the five derived layers. It still prepares the 2018
footprint explicitly for its existing source-region diagnostic. Provider URLs and archive
choices are retained. Locality acquisition metadata no longer labels that source with a
DANE census year: its vintage is unknown, and its archived provider URL remains recorded.
Existing sources and metadata were not changed. The other cities' separation is pending.

Evidence under `data/verification/geography-separation-20260924-133511/`:

- Saved the pre-refactor definitions and callers. The geographic transformation block is
  unchanged apart from its heading; acquisition, extraction and saving were separated.
- `compare.R` reproduces all five products from small provider-shaped archives, comparing
  the preserved function, manual recipe calls, target commands and convenience wrapper.
  In-memory results agree in attributes, row order, binary geometry and CRS; saved old/new
  products also agree. GeoPackage serialization's existing polygon promotion/CRS text
  normalization is handled by comparing saved products separately from computed objects.
- `compare-real-2018.R` rebuilds the 2018 municipality/locality layer from existing DANE
  sources: all **40 units** are identical as `sf` objects; both input hashes are unchanged.
- Synthetic suite: **376 passed; zero failures, errors, skips or test warnings**. New
  fixtures check all five products, explicit alternate paths, missing inputs, source
  immutability and preparation with HTTP requests blocked. An initial fixture used the
  wrong rural identifier; corrected it to the existing `SECR_CCNCT` contract.
- Recipe/new-function lines fit 90 characters; no old combined-function callers remain
  in active code. All 545 reader/inventory assertions pass after the documentation update.
  The module loads dplyr in a clean session; 20 unrelated function definitions are unchanged.

The suite uses the framework R executable and existing project library with `--vanilla`.
Sandbox CPU-probe/temporary-directory cleanup diagnostics remain outside the test report.
Live acquisition, the remaining full geographic products, full city processing, RStudio GUI
and release reproduction were not run. No source inputs or lockfile were rewritten.

Suggested commit: `refactor: separate Bogota geographic acquisition and preparation`.
Exact code group: `src/city_specific/bogota.R`, `src/city_specific/preparation.R`,
`src/city_specific/registry.R`, `scripts/download_data/download_bogota_data.R`,
`scripts/process_data/process_bogota_data.R`, `_targets.R`,
`tests/check-targets-contracts.R`, `tests/check-targets-engine.R`,
`tests/testthat/test-offline-preparation.R`, `tests/testthat/test-bogota-geography.R`.
Documentation group: `doc/HOW_TO_RUN.md`, `doc/ai/architecture.md`,
`doc/ai/implementation.md`, `doc/planning/targets-migration.md`,
`doc/planning/remaining-work.md`. Staging, committing and pushing remain human actions.

## City recipe correction — 24 September 2026

All four city recipes now declare census extraction/output paths in Section I. Section III
only saves the spatial objects, in processing order. Removed automatic pollution previews,
reconstructed census inventories and summary reads. The guide's optional inspection uses
the returned Arrow Dataset and census paths. Following Marcos's correction, `bogota.R`
declares and attaches its dplyr requirement; the recipe has no `library(dplyr)` call.

Geographic acquisition/preparation remains coupled in the existing functions. Their
processing calls still pass `allow_download = FALSE`; scientific function bodies and the target
graph were not changed in this correction. Separating those responsibilities is pending.

Checks: all four recipes parse, their setup runs with the framework R executable, and their
processing/writer expressions and moved path expressions match the pre-edit versions.
Every recipe line is at most 90 characters. The synthetic suite reports **356 passed**, with
zero failures, errors, skips or test warnings. It used the existing project library with
`--vanilla`; sandbox temporary-directory cleanup messages remain outside the test report.
No full city processing, downloads, RStudio GUI or release reproduction was run.

Suggested review groups (human staging/committing only):

- `fix: keep city recipe saving sections focused`: the four files
  `scripts/process_data/process_bogota_data.R`, `process_cdmx_data.R`,
  `process_santiago_data.R`, and `process_sao_paulo_data.R` in that folder, plus
  `src/city_specific/bogota.R` for its package requirement.
- `docs: clarify saving and optional inspection`: `doc/ai/rules/r-style.md`,
  `doc/ai/architecture.md`, `doc/HOW_TO_RUN.md`, `doc/planning/targets-migration.md`,
  and `doc/ai/implementation.md`.

## Deletion review of August 2026 and its disposition — 23 September 2026

(Moved from `doc/planning/deletion-candidates.md` on 30 November 2026; the rows on the
Makefile and the sequential runner were resolved in November 2026.)

### Current disposition — 23 September 2026

The complete entry-point inventory is [remaining-work.md](remaining-work.md). A script's
absence from targets is not evidence for removal. No optional or validation analysis was
deleted in the reader-first revision. Readiness and scientific repair issues belong in
that inventory; this file records removal proposals only.

| Candidate | Current callers / consumers | Outputs and replacement | Consequence / disposition |
|---|---|---|---|
| Makefile manuscript scheduler | None | Derived manuscript files; scheduling by `scripts/run_pipeline.R` and `scripts/run_targets.R`, optional commands as documented CLI sequences | Removed in November 2026 after the targets graph was accepted, with its stamps, the RStudio Make build setting, `tools/reproduction/run_stage.R` and the Make path test. |
| Sequential body of `scripts/run_pipeline.R` | None | Same manuscript products through the targets graph | Done in November 2026: the file is now a launcher of the graph. |
| Historical `prepare_station_scatter_data()` | No definition or execution caller found in the current src/scripts tree | Maintained station inputs use `build_station_scatter_inputs()` | Already absent; the August proposal is stale, not a new deletion candidate. |
| `summarize_stations_by_pollutant()` / `table_stations_by_pollutant()` | No execution callers found in current src/scripts search | Long city/year/pollutant summary and corresponding table; manuscript uses the distinct compact station-count route | Remove as a pair only if that optional long-form product is retired. No deletion now. |

The August claims below are preserved as dated context, not current instructions.
In particular, `safe_read_parquet()` is used by manuscript input operations and the station
distance helper; `find_col()` still serves six column selections in `diagnostics.R`; and
`format_int_latex()` serves three fields in `latex_census_summary()`. Their old script
filenames/caller counts are superseded. Inlining them would change shared interfaces or
schema behavior and is not justified by the targets migration.

### Historical August 2026 review

Functions that moved from `scripts/` into `src/` during the Step 4 refactor but look removable.
**None of these has been deleted.** Each row says what it does, why it looks removable, and what
breaks if it goes, so the call is yours. Deleting any of them is a one-line change now that they
all live in `src/`.

Written August 2026. Re-check before acting — the "used by" column is a snapshot.

---

### Dead code

| Function | Now in | Why removable | What breaks |
|---|---|---|---|
| `prepare_station_scatter_data` | `plot/station_monitoring.R` | **No caller anywhere.** Verified with a repo-wide grep: the only occurrence is its own definition and doc block. | Nothing. It has never run. |

### Thin wrappers over functions that already error usefully

| Function | Now in | Why removable | What breaks |
|---|---|---|---|
| `safe_read_parquet` | `plot/station_monitoring.R` | Adds a `file.exists()` check in front of `arrow::read_parquet()`, which already errors with the path. The rules discourage defensive wrapping. | 8 call sites in `plot_station_monitoring_figures.R` would call `arrow::read_parquet()` directly; the error message loses the "File not found:" prefix but still names the file. |
| ~~`safe_read_csv`~~ | — | **Deleted in Step 5**, as predicted: its only inputs were the four collapsed census CSVs, and those are now Parquet. Its callers moved to `safe_read_parquet`. | Already gone; nothing referenced it. |

### Column-name fallback lists

| Function | Now in | Why removable | What breaks |
|---|---|---|---|
| `find_col` | `base_utils.R` | Takes a list of acceptable column names and returns the first present — a guardrail standing in for a test. The city spec table already names `geo_id_col` explicitly; the other four columns could be named the same way. | 6 call sites in `station_education_quintile()`. Removing it means adding 4 columns to the city spec table in `compute_missing_proportions.R`. Stricter, and a schema change would then fail at the spec rather than silently picking a different column. |

### Formatting one-liners

| Function | Now in | Why removable | What breaks |
|---|---|---|---|
| `format_int_latex` | `base_utils.R` | One `formatC`-style call: `format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)`. | 3 call sites in `generate_census_summary_table.R`. Inlining is trivial; keeping it means the `scientific = FALSE` decision is made once. |

### Not duplicates — findings that contradict the original plan

Two functions were listed for deletion on the assumption they duplicated something in `src/`.
**Both assumptions are wrong**, so both were moved rather than deleted:

| Function | Now in | Finding |
|---|---|---|
| `.escape_latex` → **not moved, replaced** | — | It escaped **3** characters (`&`, `%`, `_`); the canonical `latex_escape()` escapes **9** (adds `\`, `$`, `#`, `{`, `}`, `~`, `^`). Switching is a behaviour *improvement*, not a no-op. Safe here because the only values escaped are the census level labels — "Census tract", "Municipality", "Weighting area" — none of which contain any special character. Verify if that column ever gains a new value. |
| `write_station_count_latex` | `plot/latex_tables.R` | **Not** superseded by `table_stations_by_pollutant()`. That one renders city × year × pollutant from a coverage summary; this one renders the paper's compact three-column city / PM10 / PM2.5 table for a single year. Different outputs. **It also had a real bug**, fixed during the move: two header rows ended in a single `\` where LaTeX needs `\\`, so the rendered `.tex` had rows that did not terminate. Compare the regenerated table against `results/tables/station_counts/stations_by_pollutant_2023.tex` to see the fix. |

### Path and format closures — already gone

These were 2-5 line closures over script-level paths. They were replaced by named `src/`
functions with explicit arguments rather than moved verbatim, so there is nothing left to decide:

`read_idw` / `dist_pq` → `read_idw_artifact()`, `idw_artifact_path()` ·
`read_artifact` → four direct `arrow::read_parquet()` calls ·
`save_both` → `save_table_parquet_csv()` · `meta_first` → `set_meta_cols_first()` ·
`stack_runs` → `stack_city_tables()` · `save_pdf` → `save_plot_pdf()` ·
`group_axis_label` → `exposure_group_axis_label()` · `.read_table` → deleted (your call;
every census input is Parquet as of Step 5) · `normalize_station_id` → deleted (5th
byte-identical copy of `normalize_station()`).

### Orphaned by the Step 6 merges

The 7 merges left these with no caller. All still exist in `src/`; none was deleted.

| Function | In | Why it has no caller now | What breaks |
|---|---|---|---|
| `summarize_stations_by_pollutant` | `process/diagnostics.R` | **Already had no caller before Step 6** — found while resolving the duplicate `stations_by_pollutant_2023.tex` producer. It builds the long city × year × pollutant coverage summary. | Nothing today. It is the only producer of the input `table_stations_by_pollutant()` expects, so the two live or die together. |
| `table_stations_by_pollutant` | `plot/latex_tables.R` | Its only caller was `table_stations_by_pollutant.R`, which read a Parquet whose schema never matched: the producer writes wide `(city, pm10, pm25)`, this needs long `(city, year, pollutant, n_stations)`. It would have stopped with "missing required columns". | Nothing. `render_paper_tables.R` uses `write_station_count_latex()`, which matches the data that is actually produced. |

Deleting both is one edit each. Keeping them only makes sense if you want the city × year
version of the station table back, which would also need `summarize_stations_by_pollutant()`
wired into `compute_descriptive_tables.R`.

### Dead code removed during the Step 6 merges

Computed and never used in the scripts they came from, so they were dropped rather than
carried into the merged files. Each is a two-line restore if you want it back:

- `legacy_mexico_plot` (`figure_cities_data_collection.R`) — a `plot_metro_area_national_context()`
  call labelled "Mexico City (old version)" over `data/raw/cities_shapefiles(old)/`. Never
  saved. It is an old-vs-new metro comparison, which belongs to the validation track if
  anywhere.
- `bogota_episodes` / `santiago_episodes` / `ciudad_mexico_episodes` / `sao_paulo_episodes`
  (`figure_cities_interim_target_exposure.R`) — four `compute_time_spans_above_target()`
  calls, commented in the source as "just for visual check". Never plotted or saved.
- Two bare `plot_time_spans_it1` / `plot_time_spans_it2` statements in the same file, which
  printed to whatever device happened to be open.
- `santiago_raw_series` (`..._thermal_inversion.R`) — computed, then the "raw" `ggsave` passed
  `santiago_plot_series` instead. See the defect note below; the merged script now saves the
  raw series it computes.

### Unused non-function items

Not functions, listed here so they are not forgotten:

- `has_ggrepel` in `plot_station_monitoring_figures.R` — computed a package availability flag
  and never used it. **Removed** during the move; noted here for the record.
- `results/figures/maps/santiago_grid_merra.pdf` and `sao_paulo_grid_merra.pdf` — present in
  `results/` with **no producing script anywhere in the repo**. Either a script was deleted or
  these are stale outputs from an earlier run. Not touched.

## City preparation — 23 September 2026

Continued after Marcos accepted the distance pilot and confirmed the strict 90-character
limit. The four city recipes now source their scientific modules directly, declare local
inputs, retain named spatial objects, and save them in processing order. Large census
functions can return saved paths; scripts read the smaller geographic summaries.

The manuscript graph calls those same scientific functions directly. Spatial computations
and their GeoPackage writers are separate targets. Existing public stage names, output
paths and `city_process()` capabilities are retained. City configurations now name the
existing 20 km station-selection radius and UTC processing timezone.

Checks and evidence:

- Preserved 186 code/documentation files before editing under the ignored local directory
  `data/verification/readable-cities-20260923-215652/before/`.
- `compare-stations.R` compares the old preparation functions with the actual new recipe
  calls and target commands, using the same existing prepared geography and station sources.
  Attributes, ordering, geometries and CRS agree exactly for all five selections:
  Bogotá 2018 and 2005: 58 each; CDMX: 79; Santiago: 14; São Paulo: 43.
  Outputs were written only to isolated comparison directories.
- `check-algorithms.R` confirms unchanged bodies for the six census transformations after
  excluding the new path-return branch, and unchanged bodies/signatures for six pollution
  functions/engines. Existing city configuration entries also compare identically.
  This source comparison does not establish complete numerical census/pollution parity.
- Synthetic suite: **356 passed; zero failures, errors, skips or test warnings**.
  Geographic fixtures exercise in-memory returns, preserved-source checks and membership.
  A weighted census fixture compares data returns with reopened file returns.
  Production CDMX spatial target commands exercise no-write computation, no-op reruns,
  deleted-output regeneration, setting/input/writer changes, and overwrite refusal.
- The graph now sources definitions/settings with `local = TRUE`. This makes the writer
  and settings visible to dependency analysis in an isolated targets environment.
  The dependency check uses the official
  [tar_deps_raw() interface](https://docs.ropensci.org/targets/reference/tar_deps.html),
  so local assignments are not mistaken for upstream targets.
- All 19 recorded original geographic-product/lockfile hashes are unchanged. The four
  city recipes, new spatial writer, preparation module, new test and graph fit 90 characters.
- All 87 non-city target commands are unchanged; the graph has 144 declarations.
  Documentation links and working-tree whitespace checks pass.

The suite used the same framework R executable and inherited project library as the
distance pilot's successful command below. Arrow CPU probes and temporary-directory
cleanup still emit sandbox diagnostics outside the test reporter; the suite exits zero.

Limits: the comparison uses existing prepared geography. The complete city scripts,
full census/pollution rebuilds, full manuscript export, Docker release and RStudio UI were
not executed. Three Santiago 2017 responses and São Paulo's weighting-area source remain
absent; the comparison manifest has no reviewed baseline and the manuscript appendix is
unavailable. Full verification and default cutover remain pending. Other analytical
recipes, pipeline-adapter removal and operational-tool relocation remain to be implemented.

### City-preparation review groups

These groups describe this batch relative to its preserved working tree. Earlier pending
changes in these files must also be reviewed. Agents did not stage, commit or push.

Suggested subject: `refactor: expose city preparation objects and saved checkpoints`

```text
scripts/process_data/process_bogota_data.R
scripts/process_data/process_cdmx_data.R
scripts/process_data/process_santiago_data.R
scripts/process_data/process_sao_paulo_data.R
src/city_specific/bogota.R
src/city_specific/cdmx.R
src/city_specific/santiago.R
src/city_specific/sao_paulo.R
src/city_specific/preparation.R
src/general_utilities/process/spatial_files.R
_targets.R
tests/check-targets-contracts.R
tests/check-targets-engine.R
tests/testthat/test-city-preparation-targets.R
tests/testthat/test-offline-preparation.R
tests/testthat/test-numerical-contracts.R
```

Suggested subject: `docs: record readable city recipes and verification limits`

```text
doc/HOW_TO_RUN.md
doc/ai/architecture.md
doc/ai/implementation.md
doc/planning/targets-migration.md
doc/planning/remaining-work.md
```

## Distance pilot — 23 September 2026

Implemented the first reviewable batch of the approved readable-script revision.
`generate_distance_matrices.R` now exposes paths, reads, five named calculations and
five saves in matching order. The scientific function returns objects; its separate
writer returns paths and rejects existing destinations when overwrite is disabled.
INEGI and resolution callers use the new API. The latter retains returned points and
fixed-CRS behavior. No compatibility wrapper or dependency change was introduced.

`_targets.R` contains ordinary declarations, with separate distance reads, calculations
and writers. The former graph factory/parser and distance adapters were removed.
Other adapters/loaders and Make remain transitional, pending the remaining migration and
scientific acceptance. Guidance now uses the distance recipe and hand-worked examples;
the main migration record marks the previous architecture superseded.

Checks performed:

- Preserved the pre-edit working code and rebuilt old distance outputs in the ignored
  `data/verification/distance-pilot-20260923-192149/` directory before editing.
- Executed all three recipe sections in a clean R process, changing only its output root
  for isolation. All five contexts agree exactly with the preserved implementation:
  11,846 station pairs and 3,363,768 geographic pairs; maximum numerical difference zero.
  Identifier/order/schema, 0/3/5/20 km membership, points/CRS and Parquet round-trip checks pass.
- Executed the actual production distance target commands with existing prepared inputs
  and isolated outputs/store. Results agree with the recipe; no targets remain outdated.
  This replaces upstream preparation with declared prepared files and is not source reproduction.
- Portable tests exercise the 3–4–5 km triangle, all distance metrics, file contracts,
  no-op runs, deletion of either output, configuration/function/input changes,
  unaffected-city caching and failed writes. The synthetic suite passes **326 checks**,
  with zero failures, errors, skips or test warnings.
- All 29 recorded geographic/product/lock hashes are unchanged. Original source trees
  were not written. INEGI/resolution full analyses, manuscript rendering/export and
  isolated full release verification were not executed in this pilot.
- All 104 non-distance target commands and formats are unchanged by moving declarations.
  The launcher resolves `distances --outdated` against an empty isolated store. That CLI
  check used the inherited project library and disabled the renv sandbox for the process.
- The documentation check passes: 253 local links, zero errors; four declared local-only
  targets and three historical pages excluded. Working-tree whitespace checks pass.
  All three first-run R examples execute with their output redirected to the isolated
  directory and reproduce the expected station table.

Environment: the normal framework-R command stalled in renv sandbox-lock acquisition
and was interrupted. An initial vanilla run passed 325 checks but failed one subprocess
runner assertion because the child lacked the project library. Rerunning with the same
installed library inherited through `R_LIBS_USER` passed:

```sh
R_LIBS_USER="$PWD/renv/library/macos/R-4.6/aarch64-apple-darwin23" \
  /Library/Frameworks/R.framework/Resources/bin/Rscript --vanilla \
  tests/testthat.R --mode=synthetic
```

This is an environment-specific verification command, not a replacement dependency
setup. Arrow CPU probes and temporary-directory cleanup produced sandbox diagnostics
outside the test reporter; the successful suite exited zero. No packages or lockfiles
were altered to resolve them. The automated checks did not exercise the RStudio UI.
Marcos subsequently verified the pilot and accepted its readability, clearing that gate
for repository-wide rollout. His revised step comments and R layout are now the style
reference; shared guidance records that preference. Full source reproduction still
requires the four missing geographic sources, reviewed baseline and manuscript appendix.

The style follow-up changes comments and whitespace only in the distance recipe.
R parsing confirms identical executable expressions before and after those edits;
the documentation check passes 259 local links, with zero errors. The first-run guide
and lockfile are unchanged. The analytical tests and full reproduction were not rerun
for this presentation-only change.

## Redirect cleanup — 22 September 2026

Implemented from clean baseline `4c063cb`, after user authorization. Removed the seven
root redirect pages: `CLAUDE_CODE_SETUP.md`, `PROCEDURE_AUDIT_WORKFLOW.md`,
`REMAINING_WORK.md`, `TARGETS_MIGRATION_PLAN.md`, `data_dictionary.md`,
`deletion_candidates.md`, and `idw_golden_test.md`. Maintained navigation already used
their destinations. Corrected two dictionary references and one remaining-work reference
in R-test comments, and updated the documentation index and current review descriptions.
Historical reports, earlier implementation entries, and the migration ledger retain their
original paths. External bookmarks are unknown. `doc/RESOLUTION_SENSITIVITY.md` stays in place.

The link checker now excludes working-tree deletions from its source inventory without
requiring staging. Incoming links to deleted targets still fail. A regression fixture
covers both inventory modes and the incoming-link failure.

Checks actually performed:

- Both default and tracked-only link checks: **162 local links, zero errors**, four
  declared local-only targets, three historical pages excluded.
- Python documentation suite: nine tests attempted; ten cleanup errors (including two
  subtests) because the managed environment denied removal of temporary directories.
  The same restriction occurred with `/private/tmp`; a clean suite pass remains unverified.
- Standard R command stalled acquiring the renv sandbox lock and was interrupted.
  The existing framework R/library command recorded below completed with **279 passed**,
  zero test failures/errors/skips/warnings. Environment diagnostics included Arrow CPU
  queries and denied temporary-directory cleanup; process exit status was zero.
- Non-comment R lines match the baseline exactly. Git comparison confirms unchanged
  scientific/runtime files, maintained references/plans, historical records, and ledger.
  Whitespace checks passed; HEAD and index unchanged. No staging, commits, or pushes.

Recommended human-created commit: **Remove unused documentation redirects and update references**.
Group the seven deletions with `doc/README.md`, `doc/REPO_REVIEW.md`, this record,
`tests/testthat/test-canonical-schema.R`, `tests/testthat/test-pipeline-paths.R`,
`tools/docs/check_links.py`, and `tests/docs/test_links.py`.
Re-run the Python suite in an environment permitting fixture cleanup. These checks do
not constitute scientific reproduction.

## Documentation and host-policy continuation — 21 September 2026

Implemented as unstaged changes from `512e96ea571a24f7e40289e3a4060cbc1cabc230` after
the user reviewed P0. The user selected every Codex project on this Mac for machine policy.
No staging, commits, or pushes were performed. Earlier records below describe their dates;
their pending items are not overwritten retrospectively.

Completed: audience navigation, five content-preserving document relocations with redirects,
three exact historical copies, current repository review, audit taxonomy/template, local-only
storage READMEs, and an offline link checker with CI integration. `doc/ai/` remains canonical.
The scientific resolution-sensitivity guide and all analytical code/configuration are unchanged.

Live Codex activation needed no change: `hooks/list` reported the existing project hook
enabled/trusted; a harmless invalid Git option was denied before dispatch. A machine bundle
adds administrator-owned requirements and a Git-only hook, with explicit commit/push denials,
an offline workspace profile, credential restrictions, and external publishing tools disabled.
See [host enforcement](#machine-enforcement-record) for exact scope and limitations.

Checks actually performed:

- Harness suite: **13 tests passed**, including the existing 39 forbidden command strings
  and 13 inspection/documentation strings, plus the new managed adapter. No forbidden
  command was executed.
- Documentation checker fixtures: **8 tests passed**, including missing targets/anchors,
  repository escape, local-only evidence, redirect anchors, and untracked-file masking.
- Candidate macOS sandbox: **10 checks passed**, protected dummy files unchanged. Explicitly
  registered nested/common paths are protected; unregistered nested metadata was writable
  in an earlier diagnostic fixture. Read-access globs were rejected by the client.
- Installer shell syntax and TOML parsing checked. Privileged installation was not performed:
  `sudo -n /usr/bin/true` reported that an administrator password is required.
- Standard `Rscript tests/testthat.R --mode=synthetic` stalled in renv sandbox-lock acquisition
  and was interrupted before tests. The existing framework R/library route below passed
  **279 checks**, zero failures/errors/skips/testthat warnings. Arrow printed sandbox CPU
  query diagnostics; exit status was zero. No package install or lockfile change.

```sh
R_LIBS_USER="$PWD/renv/library/macos/R-4.6/aarch64-apple-darwin23" /Library/Frameworks/R.framework/Versions/4.6/Resources/bin/Rscript --vanilla tests/testthat.R --mode=synthetic
```

- Final navigation: **235 local links, zero errors**; four explicitly local-only targets
  reported and three exact historical pages excluded. A disposable public-documentation
  simulation copied candidate Markdown files and used placeholders for other distributed
  files, with ignored evidence absent: the same 235 links passed. This was not an actual
  fresh Git clone; the new files remain unstaged. CI uses the tracked-only inventory.
- Eight ledger rows matched original Git blobs and recorded target hashes; the five moved
  references/plans differed only by relative-link adjustments in two files. Three
  archives were byte-identical. Baseline hash comparison found no scientific/runtime file
  changes. `git diff --check` passed, HEAD remained at the baseline, and the index was unchanged.
- Native Codex rule evaluation classified commit/push as forbidden and inspection as
  unmatched. This evaluates command strings without executing them.

These checks do not establish container execution, full source-to-manuscript reproduction,
or independent review.
Remaining deployment: the researcher installs the bundle locally with administrator
authentication, restarts clients, and verifies effective requirements, managed hooks, tool
availability, and all actual/common Git-directory paths. Live Claude checks are pending
because that client was not found on PATH.

Recommended human-created commit groups, in this order (recommendations only):

1. **Prepare machine-wide Codex Git and publishing restrictions**:
   `tools/harness/managed-requirements.toml`, `tools/harness/managed_git_guard.py`,
   `tools/harness/install_managed_policy.sh`, `tools/harness/verify_host_profile.py`,
   `tests/harness/test_managed_guard.py`, `doc/ai/host-enforcement.md`, `doc/ai/harnesses.md`,
   `.claude/hooks/README.md`.
2. **Organize research documentation and preserve historical evidence**:
   `.gitignore`, `.dockerignore`, `README.md`, `doc/README.md`, `doc/HOW_TO_RUN.md`,
   `doc/REPO_REVIEW.md`, `doc/CLAUDE_CODE_SETUP.md`, `doc/PROCEDURE_AUDIT_WORKFLOW.md`,
   `doc/REMAINING_WORK.md`, `doc/TARGETS_MIGRATION_PLAN.md`, `doc/data_dictionary.md`,
   `doc/deletion_candidates.md`, `doc/idw_golden_test.md`, `doc/paper/README.md`,
   `doc/audits/README.md`, `doc/notes/README.md`, `doc/guides/first-run.md`,
   `doc/guides/contributing.md`, `doc/guides/procedure-audit.md`,
   `doc/reference/data_dictionary.md`, `doc/reference/idw_golden_test.md`,
   `doc/planning/remaining-work.md`, `doc/planning/deletion-candidates.md`,
   `doc/planning/targets-migration.md`, `doc/reviews/README.md`,
   `doc/reviews/procedure-template.md`, `doc/reviews/document-moves.csv`,
   `doc/reviews/repository/2026-08-08.md`,
   `doc/reviews/repository/claude-setup-before-2026-09-21.md`,
   `doc/reviews/repository/procedure-guide-before-2026-09-21.md`,
   `doc/ai/README.md`, `doc/ai/architecture.md`, `doc/ai/methods-tests.md`,
   `doc/ai/workflows/audit-procedure.md`, `doc/ai/evidence.md`, `doc/ai/implementation.md`,
   `tools/docs/check_links.py`, `tests/docs/test_links.py`, `.github/workflows/synthetic.yml`.

Do not include ignored audits, notes, manuscript sources, data, or temporary fixture files.
The second group includes the checker so new contributor links and CI become valid together.

## Git safety P0 — 16 September 2026

Repository-local implementation based on `4c80f71a8710e9bc913a622ab34b8aa310f97d39`.
The changes are unstaged. No commits or pushes were made; HEAD and the index are unchanged.
Analytical files, scientific specifications, source inputs, and dependencies were not edited.

Added the canonical [recommendation-only Git policy](../ai/rules/git-safety.md), required by
both root wrappers and the shared index. Removed standing historical authorization from
current collaboration guidance. Updated handoffs to recommend human-created commits only.
Native Codex rules and Claude denials now cover staging, commits, pushes, and common
history-producing commands. The shared guard rejects additional literal invocation forms,
unknown aliases/config overrides, and direct checkout .git edits. Adapter code was reused.

Checks performed:

- `python3 -B -m unittest discover -s tests/harness -v`: 10 tests passed. Fixtures include
  39 forbidden command strings and 13 inspection/documentation strings, each also checked
  through both adapters. No forbidden command was executed.
- Native `codex execpolicy check` evaluated plain commit and push strings as `forbidden`;
  Git status was unmatched. This evaluates policy without executing the supplied command.
  The CLI printed a sandbox warning about creating PATH aliases; evaluation exited zero.
- Claude JSON denial checks, root-wrapper equality, guidance paths, and `git diff --check`
  passed. These are configuration checks, not live Claude execution evidence.
- `Rscript tests/testthat.R --mode=synthetic` stalled in renv sandbox-lock acquisition
  before tests and was interrupted. No packages were installed or lockfile changed.
- The same synthetic suite completed with the existing framework R 4.6.1 installation,
  `--vanilla`, and the existing project library at
  `renv/library/macos/R-4.6/aarch64-apple-darwin23`: 222 passed, zero failures, errors,
  skips, or testthat warnings. Arrow printed sandbox CPU-query diagnostics; exit status
  was zero. This native run is not container or full scientific reproduction evidence.

Still pending: installed-client hook activation/dispatch tests, host-enforced Git metadata
protection, publishing-capability restrictions, and the documentation reorganization and
repository-review refresh. Arbitrary scripts, dynamic shell expansion, Git libraries,
remote tools, and inactive hooks remain outside this bounded command inspection. See
[harness verification](../ai/harnesses.md#verification).

Recommended human-created commit groups (recommendations only):

1. **Define recommendation-only Git policy** — `AGENTS.md`, `CLAUDE.md`,
   `doc/ai/rules/git-safety.md`, `doc/ai/README.md`, `doc/ai/architecture.md`,
   `doc/ai/collaboration.md`, `doc/ai/handoff.md`, `doc/TARGETS_MIGRATION_PLAN.md`.
2. **Deny agent Git mutations and test both adapters** — `tools/harness/guard_policy.py`,
   `tests/harness/test_guard.py`, `.codex/rules/project.rules`, `.claude/settings.json`,
   `.claude/hooks/README.md`, `doc/CLAUDE_CODE_SETUP.md`, `doc/ai/harnesses.md`,
   `doc/ai/evidence.md`, `doc/ai/implementation.md`.

## Container remediation — 9–10 September 2026

The accepted remediation prepares geography inside existing city processors, preserves
provider/package source copies, separates temporal manuscript production from optional
satellite comparisons, and retains three distinct container modes. `snapshot.dev = TRUE`
captures project testing dependencies without selecting downstream optional dependencies.
Scientific definitions and manuscript destinations are retained.

Measured checks during implementation:

- Native synthetic suite: 222 passed, no failures/errors/skips/warnings, using framework R
  with the declared existing local library. This is separate from container testing.
- Ten geographic products regenerated from local archives matched historical interim
  rows, identifiers, attributes, CRS and binary geometry exactly: Bogotá 2005 metro,
  municipalities and tracts; Bogotá 2018 metro and tracts; CDMX municipalities and AGEB;
  Santiago 2024 metro; São Paulo municipalities and census tracts. All nine unique source-file
  SHA-256 hashes were unchanged.
- The existing native censo2017 database and censobr v0.5.0 population cache were copied
  to declared source locations with identical SHA-256 hashes and unchanged originals.
  Their original provider retrieval dates remain unknown; copying is not baseline approval.
- Census component runs using those sources and historical geography matched both collapsed
  tables exactly: Santiago 5,931,919 individuals / 1,654 zones; São Paulo 1,216,611
  individuals / 633 weighting areas. Individual records matched exactly as multisets, with
  row ordering differing. All four source/geography hashes were unchanged. These checks do
  not establish fresh geography or complete reproduction.
- Temporal fixtures passed; the extracted 33 preparation expressions and both plotting
  loops matched their original expressions. Real temporal inputs are missing locally.
- Five harness tests passed from the repository and an unrelated working directory.

The fresh image restore initially exceeded renv's one-hour installation deadline while
DuckDB and Arrow were still compiling. The retry completed with a two-hour deadline and
unchanged package versions. The image also exposes the restored library to `Rscript --vanilla`
subprocesses; CI exercises both normal and verifier-compatible synthetic invocations.

Local evidence is under `data/verification/remediation-20260909/`. Historical intermediates
are comparison evidence, not an approved revision-matched baseline. Four declared geographic
source snapshots remain unavailable; the verifier reports these before analytical
rebuilding. Full source-to-manuscript execution, rendering review, and independent researcher
reproduction remain incomplete. No provider version was substituted to bypass these limits.

## Historical migration record — 7 September 2026

Implemented in the working tree based on revision `720f6412761bbfdcdaba008a8909bc2ce71b4889` on 7 September 2026. The following records describe that historical migration and its review state at the time. Analytical formulas, samples, weighting and missingness specifications were preserved. Existing audits retain their evidential value and original scope.

## What changed

1. **Baseline captured.** Local `data/verification/migration-baseline/` contains the original code archive, file inventory, original report source and migration checks. Existing result files are historical references because their producing revision was not established.
2. **Shared agent guidance.** `doc/ai/` is canonical. Root entry points and Claude commands/rules/reviewers route to it. Seven Codex skills, two reviewer definitions, minimal project configuration, command rules and hook wiring were added. Optional common guard policy lives in `tools/harness/guard_policy.py`; client adapters retain supported native decisions.
3. **Reliable checks.** Development, synthetic and release modes return nonzero on assertion failures/errors; synthetic and release reject skips. Deliberate failure, missing-input and subprocess fixtures exercise the runner. Freshness checks use the selected files of each producer, so unrelated historical plots in a newly shared topic folder do not falsely date that producer.
4. **Data layers corrected.** The four city configurations and their generated-geography/station/extraction producers and consumers now use interim paths. Bogotá's callable processing wrapper was also corrected, not just its standalone script. Original raw files remain. Original legacy satellite panels/geographies retain their specification-specific source paths; substituting current standardized panels would change the analysis and was not done.
5. **Results and export.** Only figures/ and tables/ remain under results. Figure topics follow the agreed seven categories; tables are flat. Interactive assets stay beside their HTML. The tracked manifest selects 117 current figure paths and 11 tables while preserving manuscript destinations. Eight matching table copies were consolidated; the additional identical census-table alias was consolidated too. Fourteen analogous exposure-figure pairs have different bytes and remain preserved historical presentations; no visual equivalence was assumed. Current producers save selected plot objects only once.
6. **Numerical evidence and packaging.** Added independent covariance, reporting-population denominator, IDW boundary/order, observed-value imputation, outlier temporal/spatial and synthetic integration checks. Added table parity comparisons, run/stage reports, extended optional Parquet provenance, a synthetic CI workflow, batch container configuration, font inclusion, build-time ICU caching and citation metadata from DESCRIPTION.

## Checks actually completed

| Check | Observed result |
|---|---|
| Synthetic suite before the final two exporter edge cases | 119 passed; no failures, errors, skips or warnings |
| Local release test suite | 245 passed; no failures, errors, skips or warnings |
| Additional exporter edge cases | Unbraced TeX references are reported; symlink escape is rejected; exporter test file passes |
| Shared guard and native adapter tests | Five Python tests passed, including multi-file patches, rename/delete, protected inputs, shell behavior and .env.example |
| Migration integrity | 417 artifact-map records accounted for; 146 copied derived files have identical source/destination SHA-256; no integrity findings |
| Original inputs | 7,111 original files retain baseline size and nanosecond mtime. SHA-256 inventories were subsequently captured. Initial source hashes were not captured, so this is not a retrospective cryptographic proof of their pre-migration contents. |
| Manuscript export | Dry-run and actual local export completed for all 128 selected artifacts, with copied-file checksum verification |
| Manuscript scanner | No unmapped or unused manifest paths; missing `doc/paper/data_appendix.tex` prevents complete coverage |
| Static checks | R source parsing, project TOML/JSON parsing, Compose configuration and YAML parsing passed; seven skill targets and frontmatters resolve |
| Installed Codex discovery | CLI 0.153.0 lists the pinned Context7 and DeepWiki configurations; startup remains unverified because npx is absent from this process's PATH |

The skill-creator quick_validate.py could not start because PyYAML is unavailable. Frontmatter was independently validated with the installed R YAML parser; this is not a claim that the official Python validator ran successfully. Hooks were tested as adapters; installed-client trust and live hook operation were not verified. No hook protection is advertised as active.

The first local inventory/check/export report is `data/verification/20260907T201921/report.json` (local, untracked). Its development test stage took about 28 seconds (231 checks at that point, one explicitly skipped release-only check). Later tests include the additional layout and runner assertions shown above. The local release verification report (`data/verification/release-check/report.json`, local, untracked) additionally records the absence of a reviewed baseline and fresh isolated rebuild. Reports describe the code snapshot they captured; later documentation edits are not silently attributed to earlier runs.

## Acceptance still outstanding

- **Full container reproduction was not executed.** Docker Desktop startup was approved, but the separate Docker build/run escalation was rejected by the user and was not retried. The attempt record (`data/verification/full-attempt/report.json`, local, untracked) records that boundary. No tested image or full runtime measurement exists from this task.
- **Revision-matched numerical parity remains unverified.** The comparison registry is intentionally empty until genuine baseline provenance, unique keys and review are supplied. The verifier reports incomplete evidence rather than fabricating a baseline. Existing historical files were preserved.
- **Clean source-to-geography preparation requires execution evidence.** City processors now
  rebuild their geographic prerequisites from preserved local sources with acquisition disabled.
  A fresh offline run from empty derived directories, source-hash checks, and geographic
  comparisons remain required before clean-room acceptance.
- **External manuscript coverage is incomplete.** The absent appendix was not invented or replaced. The local TeX draft was not edited.
- **New image/CI and Quarto rendering have not been executed.** Their configurations parse, but runtime operation requires their declared environment. Scientific rendering review, human review of new numerical evidence, input redistribution/access review and independent researcher reproduction remain separate recorded actions.

The repository now distinguishes a passing local test suite, successful copying of existing exhibits, and a verified clean reproduction. Only the first two have been established here. Use [HOW_TO_RUN](../HOW_TO_RUN.md) for commands and the clean-room protocol; use [evidence.md](../ai/evidence.md) to record reviewed scientific decisions.

## Manuscript targets migration candidate — 2026-09-23

The authorized migration now has complete four-city offline interfaces and a 96-target
manuscript graph. Twenty-eight main scripts call shared reusable stages. The registry retains
configuration/manual entry points; target commands expose concrete functions and upstream files.
Whole station datasets and city/vintage IDW families have one owner. The graph preserves temporal,
imputation, descriptive and scatter branches; optional workflows remain separate.

The target engine exposed two integration issues that were corrected: file targets discard path
names, and separate-process selections need literal names. File roles are reconstructed from
explicit contracts. The CLI inspection route succeeds and selects 90 manuscript targets/ancestors.
Processing targets pin the original s2 setting. CDMX rebuilds remove obsolete year partitions;
census extraction refreshes derived checkpoints. Writers expose required outputs, and missing
required plot objects now fail instead of accepting stale files.

Current evidence: 109 portable contract assertions and 24 engine assertions passed; all 21
extracted downstream bodies matched the reference after normalizing input/output plumbing;
145 R files parsed; three Compose configurations parsed. All 128 manifest producers and existing
artifacts resolve. The manuscript scanner reports no unmapped/unused destinations, but the absent
`data_appendix.tex` still prevents complete coverage. These checks do not establish regeneration,
numerical parity, rendered-output quality, or an executed container image.

The full synthetic command crashed in native `brio` code before assertions. Isolated full targets
verification crashed loading a compiled `sf` dependency before rebuilding; normal renv activation
also waited on a sandbox lock. Successful fixture processes emitted cleanup permission messages
at exit. Four preserved geographic inputs and a reviewed comparison baseline remain absent.

The user installed targets 1.12.0, but their concurrent lockfile change reduced the package set
from 175 to 48. Its intent was queried; the agent left the protected lockfile untouched. Restore
the complete scientific environment before interpreting any migration as accepted. The existing
default runner is retained pending parity. No data acquisition, scientific result regeneration,
Git staging, commit or push was performed.

Commands are in [HOW_TO_RUN](../HOW_TO_RUN.md#the-targets-graph).
The public development [migration record](targets-migration.md) contains acceptance
criteria, model responsibility and recommended review groups; it is excluded from runtime images.
## Reader-first targets revision — 2026-09-23

This entry supersedes the earlier thin-script candidate's structural design and check counts.
The governing requirement is now first in architecture/R style and in the four creation/review
workflows and reviewer guidance. Twenty-eight manuscript scripts expose individual operations
and named objects. All 56 R scripts have three/four ordered sections; the Quarto report keeps
its narrative organization and explicitly reads its comparison objects. Optional resolution,
satellite, acquisition and validation workflows remain separate from manuscript targets.

The graph has **109 literal target declarations**, including **13 rendering-data checkpoints**.
City preparation, whole station datasets and city/vintage IDW families retain their ownership.
Small tables, plot collections and distance objects are inspectable; large partitioned datasets
remain file-backed. Shared functions read supplied input roots instead of discarding them for
canonical roots. Renderers recreate their theme/directories when cached input objects are reused.
Render commands also reference their actual upstream files: a path-only checkpoint can
stay identical after file contents change. Public aggregate selections use file storage
to preserve content hashes; they forward files and never write competing products.
Scientific settings were preserved at source level; executed parity remains pending.

The [workflow inventory](remaining-work.md) covers **57 entry points** with commands,
prerequisites, target mappings/separation reasons, principal inputs/outputs/consumers, readiness
and next actions. Tests use that inventory instead of a hard-coded unwired list. It is the one
planning file included in the runtime image, because runtime checks consume it; verification
provenance includes its hash. Other planning material remains excluded. The deletion record
distinguishes current evidence from its preserved August claims. No optional analysis was deleted.

Checks actually run for this revision:

| Check | Evidence and limit |
|---|---|
| Portable reader contracts | 545 assertions passed: exact inventory coverage/links/target names, section/header structure, cache-independent recipes, alternate input roots, and mocked manual/render agreement with missing outputs. Mocked rendering does not establish numerical or graphical parity. |
| Portable city/targets contracts | 111 assertions passed, including offline geography contracts, aliases, missing inputs, failure propagation, output roles and acyclic dependency checks. |
| Targets engine fixtures | 32 assertions passed: selection, no-op reuse, changed files/functions/settings, source membership changes, missing-output regeneration, separately cached computation/rendering and unaffected branches. An additional fixture checks changes through a file selection and an unchanged path-only checkpoint. The real graph's city/outlier/render-data edges were inspected. |
| Source/structure checks | 151 R files plus Quarto R chunks parsed. Revised script/pipeline/resolution R code has no code lines above 90 characters. Formatting was separately checked for unchanged parsed expressions across 86 files. |
| Extraction audit | Compared manuscript operation statements with the pre-edit working-tree snapshot and optional resolution call expressions with their original scripts. Reviewed differences are explicit paths, retained result collections, setup/reporting, and explicit replacement of name-based checkpoint lookup. A missing cross-operation resolution collection was corrected. Static comparison is not executed scientific parity. |
| Transitional scheduler | Make dry run and active sequential runner cover the same 28 manuscript scripts; acquisition remains disabled. No analyses were run by this check. |
| Required synthetic suite | `Rscript tests/testthat.R --mode=synthetic`, with renv sandbox activation disabled, stopped because the project library lacks `here`. A vanilla fallback found `here` but lacks `testthat`; the full suite did not execute. |
| Required isolated verification | `Rscript tools/reproduction/verify.R --full --targets`, with renv sandbox activation disabled, stopped on missing `here` before Docker execution. No release verification or scientific rebuild occurred. |
| Manuscript references | No unmapped references or unused manifest destinations for the available draft; check fails on missing `doc/paper/data_appendix.tex`. |
| Public documentation | 252 local links checked, zero errors; four explicitly local-only targets and three historical pages excluded. Git whitespace check passed. |
| Preservation | No acquisition or analytical execution occurred. renv.lock SHA-256 remains `272bc378fb6c415c74da9c0742e79acfa3f40360c69c535f7986ac724307ce41`, matching the pre-edit working tree. No dependency installation/upgrade or lockfile regeneration was performed. |

Portable checks used existing installed libraries, not a restored release environment. Base-R
checks used `Rscript --vanilla`; engine checks added the existing Homebrew site library to the
activated project library so `here` and `targets` could coexist. Some successful R processes
printed temporary-directory cleanup permission errors at exit. These accommodations are bounded
development evidence, not a portable environment or image certification.

Rechecked blockers: three Santiago 2017 geographic responses and São Paulo's weighting-area
source are absent; `config/verification_comparisons.csv` still has zero baseline entries; the
manuscript appendix is absent. The package environment remains incomplete. Historical native
`brio`/`sf` failures are not claimed fixed; this run stopped earlier on missing packages.

**Scientific acceptance and cutover remain pending.** A real clean-RStudio walkthrough, isolated
pre/post numerical and rendered-output comparisons, fresh offline four-city execution, real
pipeline invalidation checks and container/release inspection have not been performed. The
pre-edit snapshot is a candidate-code comparison aid, not an approved independent baseline.
Makefile, its RStudio build setting and the sequential runner therefore remain transitional.
After acceptance, remove Makefile, translate its optional commands using the inventory, and
replace the sequential body with a targets compatibility launcher. Do not upgrade dependencies
or substitute missing scientific inputs as part of this structural change.

## Census schema and education bands — 14 August 2026

The canonical census schema replaced `n` and `weight`, which were identical in three cities
but not the fourth, with `n_records` and `pop_total`. Twenty-four columns of the collapsed
files that held values identical to another column, checked with `all.equal()` on the data,
were deleted:

| File | Identical groups | Deleted |
|---|---|---|
| `bogota_2018` collapsed | `weight == n`; `education_mean == escolaridad == escolaridad_avg`; `share_grad_pop == share_graduate_educ_pop`; `share_employed_pop == share_employed` | 5 |
| `cdmx_extended_2020` collapsed | `weight == n`; `education_mean == escolaridad`; `income_mean == income`; `share_grad_pop == share_grad_educ_pop` | 4 |
| `santiago_2017` collapsed | `n == weight`; `education_mean == avg_escolaridad` | 2 |
| `santiago_2024` collapsed | `weight == n`; `education_mean == educ_years == avg_escolaridad`; `share_grad_pop == share_grad_educ_pop` | 4 |
| `sao_paulo_2010` collapsed | `weight == n == total_adult_pop`; `education_mean == years_schooling == avg_escolaridad`; `income_mean == income`; `share_employed_pop == share_employed`; `share_women_pop == share_female`; `share_black_pop == share_black` | 8 |
| `santiago_2024` micro | `escolaridad == educ_years`, until the completed-level recode of 26 November 2026 made them differ (`raw_escolaridad` since) | 1 |

**Bogotá bands.** `map_education_2018()` coded 0, 5, 9, 11, 13, 14, 17 and 19 years, but
only four indicators existed (0; 11–12; 17; 18 or more). Primaria (5 years, 18.9% of
adults), básica secundaria (9, 10.3%), normalista (13, 0.5%) and técnica or tecnológica
(14, 12.8%) had none: 2,366,636 of 5,575,652 adults (42.4%) in no category, and the
`share_*` columns summed to 0.576. The two "incomplete" bands were added (commit
`79cbc3b`). No result lost those adults: every education result then used quintiles of
`educ_years`, and nothing read the bands; they became the paper's groups only in November.

**São Paulo missing schooling.** 15.39% of adult records (15.8% weighted) had no education
value. It was the census skip pattern, not non-response: IBGE asks the highest course
(`V0633`) only of former students, so adults who never attended school (4.8%) and adults
still in school (11.0%) were missing, and the São Paulo education results excluded the
bottom of the distribution. From 19 November 2026 `sp_process_census_2010()` reads
attendance and the current course (`V0628`, `V0629`, `V0631`, `V0632`).

(Moved from `doc/reference/data_dictionary.md` on 30 November 2026.)
