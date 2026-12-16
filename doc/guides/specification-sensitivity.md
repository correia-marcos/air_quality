# Specification sensitivity: geographic support, IDW buffer and exponent, education groups

Navigation:

- Need a step-by-step pencil check of the variance shares? Read [variance decomposition, worked by hand](../tutorials/variance_decomposition.md)
- Looking for the exact script and output file map? Open the [specification-sensitivity README](../../scripts/process_data/specification_sensitivity/README.md)
- Ready to run or verify the main manuscript? Go to [run, verify, and export](../HOW_TO_RUN.md)
- Unsure about a repository term (Design A/B/C, baseline, plot layers)? Check the [glossary](../reference/glossary.md)
- Feeling lost? Go back to the [documentation index](../README.md)

**Why this study exists.** Estimating environmental-justice exposure gaps requires four
modeling choices: the geographic support (`geo_id` resolution), the IDW station-eligibility
buffer, the IDW distance exponent, and how adults are grouped by education. This optional
methodological study measures how much each choice — and interactions among them — moves the
estimated lowest-minus-highest education gap across **Bogotá (2018 census)**, **Santiago
(2017)**, and **São Paulo (2010)** (Mexico City is excluded).

**What it compares.**

- **Paper baseline:** adults below a bachelor's degree (levels 1–4) minus bachelor's or more
  (levels 5–6; `edu_bachelor`), at the finest geographic support, 3 km IDW buffer, and
  distance exponent $p = 1$.
- **Primary design — Design A (exposure aggregation):** holds residents, groups, and weights
  fixed while averaging fine-unit exposure over each support, evaluated across the full
  grid of 10 buffers (1–20 km) × 4 exponents ($\{1, 2, 3, 5\}$) × 6 education groupings ×
  every city support (**14,400 specifications** in the 7 December 2026 run on the 30 November
  completed-level census).
- **Robustness designs — Design B (re-interpolation at the coarser support) and Design C
  (reclassification by area education):** estimated at 3 and 20 km with exponent 1 across
  all declared education groupings. Each design is named wherever its letter appears.

This study neither exports manuscript artifacts nor modifies the maintained manuscript run,
census definitions, station cleaning, or inputs of record. All analysis stays in R, with
reusable functions in `src/` and explicit execution in `scripts/`.

---

## 1. How to run

Use the project's restored R environment with the derived manuscript census, geometry,
station, distance, and exposure products already built.

### Freeze inputs and run the primary Design A grid

After the one-time Bogotá crosswalk (`build_bogota_localidad_crosswalk.R`, a frozen input),
run in order:

```sh
# 1. Freeze and hash derived inputs + build support distance matrices
Rscript scripts/process_data/specification_sensitivity/prepare_resolution_inputs.R

# 2. Primary Design A: IDW buffer x exponent grid, estimates, panel, variance shares, figures, tables
Rscript scripts/process_data/specification_sensitivity/estimate_idw_specification_grid.R
Rscript scripts/process_data/specification_sensitivity/estimate_design_a_grid.R
Rscript scripts/process_data/specification_sensitivity/build_specification_panel.R
Rscript scripts/process_data/specification_sensitivity/estimate_specification_variance_decomposition.R
Rscript scripts/tables_images/specification_sensitivity/figure_design_a_grid.R
Rscript scripts/tables_images/specification_sensitivity/table_specification_descriptives.R
```

### Run the A/B/C robustness designs and coauthor review figures

```sh
Rscript scripts/process_data/specification_sensitivity/estimate_resolution_sensitivity.R
Rscript scripts/tables_images/specification_sensitivity/figure_resolution_sensitivity.R
Rscript scripts/tables_images/specification_sensitivity/figure_resolution_review.R
```

### Run station-set sensitivity (optional)

```sh
Rscript scripts/process_data/specification_sensitivity/estimate_idw_station_sets.R
Rscript scripts/process_data/specification_sensitivity/estimate_design_a_station_sets.R
Rscript scripts/tables_images/specification_sensitivity/figure_station_sets.R
```

See the [specification-sensitivity README](../../scripts/process_data/specification_sensitivity/README.md)
for the complete script-to-function map.

### Variants, single-target runs, and exploration

The recipes read no command-line options. All declared variants live in
[`config/analysis_settings.R`](../../config/analysis_settings.R): `resolution_cities`,
`resolution_specifications` (one IDW buffer and one education grouping per id; quintiles
run first because the other groupings reuse their Design B exposure),
`resolution_figure_specifications`, `resolution_grid_buffers_km`,
`resolution_grid_distance_powers`, and `resolution_station_sets`.
`resolution_specification()` validates each entry and derives its folders and prefixes.

- **Run one declared variant via `targets`:**
  ```sh
  Rscript scripts/run_targets.R resolution_education_group3_3km
  Rscript scripts/run_targets.R resolution_education_group3_20km
  ```
- **Explore undeclared values safely:**
  ```sh
  Rscript tools/explore/run_resolution_sensitivity.R --run-id=<id> --buffer-km=<km> --grouping=<g>
  ```
  The exploration launcher calls the same functions and writes only under the git-ignored
  `data/exploration/<id>/`.

### Input-freeze guard and DuckDB memory

- **Input-hash guard:** `prepare_resolution_inputs.R` records input MD5 hashes and refuses
  an unreviewed change to an existing input manifest. It never downloads source replacements.
  The recipes rebuild every Design B exposure; only the exploration launcher can reuse one
  (`--reuse-b`), and only when pollution, distance, IDW code, and frozen cell hashes match.
  A `STATUS.txt` file reads `incomplete` until city verification finishes, and combined
  tables/figures require every declared city to be complete.
- **DuckDB memory:** Design B rebuilds run in DuckDB with `resolution_duckdb_mem_gb` (32 GB)
  in `config/analysis_settings.R`. Changing it alters runtime and memory fit, not estimates.
  The 3 km variants fit in 4 GB; Bogotá at 20 km exceeded 4 GB and ran at 32 GB. Lower the
  setting on smaller machines or pass `--duckdb-mem-gb=<n>` to the exploration launcher.
- **Archived Bogotá-only pilot:** The earlier Bogotá-only analysis (manzana exposure re-keyed
  to five supports with a 500-draw bootstrap) stays archived read-only in
  `data/processed/resolution_sensitivity/resolution_{ci,bootstrap,variance,decomposition,coverage}_bogota_3km_2023.*`.
  It predates the completed-level census and threshold-tie rule, so no current run is
  compared against it (see the
  [implementation record](../planning/implementation-record.md)).

---

## 2. Designs and methodology

### Fixed definitions and city supports

All designs use cleaned 2023 station data, the manuscript pollutant definitions, and hourly
renormalization over available readings. Robustness designs use positive distances $\le 3$
km (or 20 km) and inverse-distance exponent $p = 1$; the Design A grid varies both buffer
and exponent. Representative points use `st_point_on_surface()` after UTM validity repair
and transformation to WGS84. A city-specific evaluation CRS is fixed from the finest support
for Design B.

Annual threshold outcomes count available hourly estimates **at or above** the manuscript
thresholds: PM10 IT1/IT2 = 150/100 and PM2.5 IT1/IT2 = 75/50 µg/m³. These are hourly
peak-exposure counts, not WHO daily-compliance statistics. Missing hourly estimates never
count as zero exposure; observed hours are reported alongside threshold counts.

Individual education quintiles are cut once at the freeze from the manuscript adults files
(`*_indiv_groups.parquet`, in census order) with `assign_socio_group()` before exposure
selection, and then frozen (schooling ties depend on `geo_id` and row order, so re-cutting
after aggregation would change assignments). Person weights stay unit weights for Bogotá and
Santiago and IBGE expansion weights for São Paulo. Adults are aged 25+.

| City | Included supports | Specific qualification |
|---|---|---|
| Bogotá | Fine unit → sección → sector → municipio; separate fine → localidad/municipio → municipio | Fine units mix urban blocks and rural sections. Sections/sectors do not nest in localidades. |
| Santiago | Zona censal → distrito censal → comuna | Districts/comunas are metropolitan portions dissolved from selected 2017 zones, not whole administrative territories. |
| São Paulo | Área de ponderação → município | Individual microdata identify weighting areas; finer residence is not inferred. |

The identifier ledger preserves raw and canonical IDs. The crosswalk retains missing
parents; the unmatched-population table retains adults without a finest polygon (who can
enter native B at a valid parent support, but not a fine exposure assignment). Population
audit counts and geometry counts stay separate.

Rejected candidates remain documented rather than silently omitted:

| City | Candidate | Reason for exclusion from the first ladder |
|---|---|---|
| Bogotá | Identifier prefixes 6–14 | About 80.6% of adults fall in one group; little useful intermediate urban resolution. |
| Bogotá | Department or metropolitan total | Insufficient within-city variation and geographic clusters. |
| Santiago | 2017 manzana | Geometry exists; maintained person-to-residence linkage stops at zona. |
| Santiago | Provincia | Five metropolitan portions; pilot B reached only one. Inferential support is inadequate. |
| Santiago | 2024 comuna | Changes census vintage, population, and geography simultaneously. |
| Santiago | Region/metropolitan total | Insufficient within-city resolution. |
| São Paulo | Census tract | 30,815 geometries exist, but weighting-area microdata do not identify finer individual residence. |
| São Paulo | District/subdistrict | 164 distinct IDs exist; no validated weighting-area nesting crosswalk. |

Counts in the rejection table record the approved repository audit; the retained-level audit
generated on each run is authoritative for the frozen inputs. No pooled cross-city level
estimate is produced because administrative labels do not imply equal size, population, or
census definitions across cities.

### Design A: exposure aggregation and the IDW buffer × exponent grid (primary)

For each outcome, Design A averages saved finest-level annual outcomes using all retained
adult population weights over the covered fine support, then assigns the parent mean back
to the same fine-unit/group cells. Education-reporting adults estimate inequality; all
adults weight the aggregation. Averages of annual threshold counts differ from threshold
counts of average hourly concentrations, and Design A never reconstructs a pollution surface
or a parent monitoring matrix.

The fixed sample uses the intersection of valid crosswalks across included supports
(membership and weights are checked exactly for every outcome and level). The between/within
variance identity and non-increasing variance are checked along each nested branch; no
monotonicity is imposed on inequality gaps or across Bogotá's sector/localidad branches.

**Grid dimensions.** `estimate_idw_specification_grid.R` runs `aggregate_idw_exposure()` on
the frozen fine distance matrix and 2023 panel across all 10 buffers in
`resolution_grid_buffers_km` ($\{1, 2, 3, 5, 8, 10, 12, 15, 17, 20\}$ km) and all 4
distance exponents in `resolution_grid_distance_powers` ($\{1, 2, 3, 5\}$), while the
manuscript keeps `idw_distance_power <- 1`. Exponent-1 files at 3, 5, and 20 km must
reproduce the manuscript exposures. Existing files from the same frozen snapshot are skipped
on reruns, so adding an exponent computes only the new `power_<p>/` folder. Station catalogs
extend 20 km beyond each metro area, capping the buffer grid at 20 km.
`estimate_design_a_grid.R` evaluates Design A across all 6 education groupings, every city
support, and all 6 outcomes (**14,400 specification-panel rows**), plus nested fixed-cohort
levels (`resolution_grid_fixed_sample_buffers_km = c(1, 3)`) in
`design_a_grid_cohort_levels.csv`.

**What each choice changes.**

- **Buffer (`buffer_km`):** governs station eligibility ($0 < d \le b$) and therefore which
  fine units have exposure; Design A samples grow and nest with the buffer.
- **Exponent (`distance_power`):** only reweights eligible stations ($w = d^{-p}$). Samples,
  coverage, and observed hours are identical across exponents at a fixed buffer, making
  exponent comparisons pure-weighting checks on the same people. A single-station unit gets
  the same exposure under any exponent; exponents matter where two or more stations are in
  range (rare at 3 km, common at 20 km). Higher exponents ($2, 3, 5$) concentrate weight on
  the nearest station and damp large-buffer smoothing.
- **Threshold ties:** where one station sets an hourly reading exactly at an integer
  threshold, floating-point `(v * w) / w` can round just below `v`. `aggregate_idw_exposure()`
  compares against the target minus its proven rounding bound so exact ties always count.
  `design_a_grid_threshold_ties.csv` and `design_a_grid_single_station.csv` audit exact ties
  and single-station parity.

**Fixed-sample decomposition across buffers.** Let $G(s; S)$ be the Design A gap under
specification $s = (\text{buffer}, \text{exponent})$ on sample $S$, $r = (3\text{ km}, p = 1)$
the reference at the same city, grouping, support, and outcome, and $S_c = S_s \cap S_r$
the common residents:

```text
G(s; S_s) − G(r; S_r) =  [G(s; S_c) − G(r; S_c)]     exposure change, same people
                       + [G(s; S_s) − G(s; S_c)]     people added by the larger buffer
                       − [G(r; S_r) − G(r; S_c)]     people the reference has and s lacks
```

Because samples nest in buffer radius, one sample term is zero; this is the only computable
path (units outside the smaller buffer have no exposure under it, so it is not a Shapley
average). A change dominated by the sample term means the wider buffer describes a different
population, not that the 3 km estimate is biased for its own residents. Headline estimates
always keep each buffer's own sample.

Alongside baseline-subtracted change plots (`design_a_grid_decomposition_change_*.pdf`),
`figure_design_a_grid.R` plots the same decomposition in unnormalized outcome levels
(`design_a_grid_decomposition_levels_*.pdf`): the observed own-sample gap across 1–20 km
with the exposure-change (same people) and sample-change curves anchored at the highlighted
3 km baseline dot and horizontal guide. For $b \ge 3$ km, the exposure-change curve equals
the actual gap of the fixed 3 km residents ($G(b; S_3)$); for $b < 3$ km, the sample-change
curve equals the 3 km exposure gap on buffer $b$'s residents ($G(3; S_b)$); on each side,
the complementary curve adds the remaining term to the 3 km dot so deviations sum to the
observed change exactly.

| Comparison | People | What the difference measures |
|---|---|---|
| Supports, Design A, same buffer, exponent, and grouping | Fixed (asserted) | Exposure aggregation only |
| Exponents, Design A, same buffer | Fixed (asserted) | Distance weighting only |
| Groupings, same specification | Same people and weights (asserted) | A different socioeconomic contrast |
| Buffers, own samples | Nested, changing | Exposure construction and population represented |
| Buffers, common sample | Fixed | Exposure construction only |
| Native B across supports (robustness) | Changing | Rebuilt exposure and selection |
| C across supports (robustness) | Fixed, area groups | Socioeconomic reclassification |

### Design B (re-interpolation) and Design C (area reclassification) — robustness

- **Design B (re-interpolation at the coarser support):** dissolves finest polygons, builds
  new representative points, computes new distances in the fixed city CRS, applies the
  eligibility rule, and reruns `aggregate_idw_exposure()`. Geometry without adults stays in
  the support, and station histories stay fixed. *Native B* covers all education-reporting
  adults with exposure at that level; *pairwise common B* restricts to residents covered at
  both that level and the finest support. Native changes split exactly into: (1) selection
  from native B to common residents, (2) B minus finest on common residents (further split
  using Design A to separate exposure aggregation from the rest of the B procedure), and
  (3) selection from finest to common residents. Coarse supports with weak coverage or few
  clusters remain visible as descriptive estimates; undefined contrasts stay `NA`.
- **Design C (reclassification by area education):** holds finest exposure fixed, computes
  each area's education summary, and assigns area-level groups. Both quintile groupings use
  area quintiles of mean schooling weighted by total adults; attainment groupings assign
  each area the weighted median group of its education-reporting adults (lower median on
  ties). Large areas can skip cumulative bins (empty groups are never forced; missing
  endpoints yield `NA`). Design C changes reference populations and is supplementary and
  descriptive.

### Education groupings

Frozen quintiles cut inside tied schooling values and split ties by `geo_id` order (affecting
up to ~30% of a city's adults). Every declared grouping uses the exact same people and
weights as the quintile freeze (asserted unit by unit); only group labels change.

| Grouping | Groups | Headline contrast | Output folder |
|---|---|---|---|
| `edu_quintile` (first declared) | Frozen quintiles; ties split by `geo_id` order | Q1 − Q5 | `resolution_sensitivity/` |
| `edu_quintile_split` | Quintiles; each tied value split across adjacent quintiles proportionally | Q1 − Q5 | `quintile_split/` |
| `edu_group3` | Three attainment groups: bands 1–2, 3–4, 5–6 | Below secondary − bachelor's or more | `education_group3/` |
| `edu_level` | Six attainment bands below | None − graduate | `education_level/` |
| `edu_group5` | Paper's five groups: levels 1–4, then 5–6 merged | None − bachelor's or more | `education_group5/` |
| `edu_bachelor` | Paper baseline: levels 1–4 against 5–6 | Below bachelor's − bachelor's or more | `bachelor/` |

Split quintiles (`split_socio_group_cells()`) assign fractional weights so every quintile
holds exactly 20% of weight with no geographic tie-breaking. Attainment groupings use the
six bands cut from harmonized `educ_years` by `assign_education_levels()`
(`education_level_bands` in `config/analysis_settings.R`):

| `edu_level` | Band | Label | Three groups | Bogotá (%) | Santiago (%) | São Paulo (%) |
|---|---|---|---|---:|---:|---:|
| 1 | `no_education` | None | 1 Below secondary | 2.3 | 1.8 | 10.2 |
| 2 | `high_school_incomplete` | Below secondary | 1 Below secondary | 30.2 | 30.9 | 44.4 |
| 3 | `high_school_complete` | Secondary | 2 Secondary to some tertiary | 27.3 | 30.3 | 23.0 |
| 4 | `college_incomplete` | Some tertiary | 2 Secondary to some tertiary | 16.4 | 14.5 | 5.3 |
| 5 | `college_complete` | Bachelor's | 3 Bachelor's or more | 17.0 | 19.2 | 14.2 |
| 6 | `graduate_educ` | Graduate | 3 Bachelor's or more | 6.8 | 3.3 | 2.9 |

Percentages are weighted shares of education-reporting adults in the IDW adults files frozen
on 30 November 2026; the three groups hold 32.5 / 43.7 / 23.8 (Bogotá), 32.7 / 44.8 / 22.5
(Santiago), and 54.6 / 28.3 / 17.1 (São Paulo). Six-level endpoints are small (1.8–10.2% and
2.9–6.8%), so `edu_group5` merges levels 5 and 6. With six bands few areas have an endpoint
median, so Design C is unavailable for `edu_level` except at Bogotá's fine units (26 adults
in area group 1).

**Census coding notes.** Bogotá 2018 provides only `P_NIVEL_ANOSR` (highest level reached
without last grade; public microdata omit `P_NIVEL_ANOS`), so adults still attending
(`PA_ASISTENCIA`) are coded one step below the level (matching São Paulo's handling of
current students: 16.7% of adults 25+ at universitario and 10.8% at técnica/tecnológica
attend). Santiago codes tertiary completion via `p15a`. Technical tertiary degrees sit in
"Some tertiary" in Bogotá and Santiago; Brazilian *tecnólogo* degrees sit in completed
*graduação* (17, unverified against the IBGE codebook). See the
[data dictionary](../reference/data_dictionary.md#7-known-gaps) for full crosswalks.
Alternative groupings reuse the quintile run's Design B exposures at the same buffer after
verifying pollution, distance, and IDW-code hashes (interpolation never sees SES groups).

### Station sets

The default grid uses every station with a valid 2023 reading of the pollutant. Five
station-set rules in `resolution_station_sets` (`config/analysis_settings.R`) test
sensitivity to part-year or single-pollutant stations at exponent 1 across buffers
$\{1, 2, 3, 5, 10, 20\}$ km:

| Set | Rule | What it removes |
|---|---|---|
| `both_pollutants` | `require` = PM10 and PM2.5, `min_months` = 1 | Stations reporting only one pollutant |
| `three_months` | `require` = none, `min_months` = 3 | Pollutant records in fewer than 3 calendar months |
| `six_months` | `require` = none, `min_months` = 6 | Pollutant records in fewer than 6 calendar months |
| `nine_months` | `require` = none, `min_months` = 9 | Pollutant records in fewer than 9 calendar months |
| `twelve_months` | `require` = none, `min_months` = 12 | Pollutant records missing any calendar month |

The month rules nest (any calendar month with $\ge 1$ valid hour counts, separating
part-year from full-year coverage rather than dense from sparse reporting). The filter sits
*after* outlier cleaning and *before* IDW interpolation — blanking excluded station readings
via `restrict_station_panel()` so cleaning neighbor comparisons stay untouched and IDW
renormalizes automatically. `estimate_design_a_station_sets.R` decomposes differences from
the default network (and from each set's own 3 km gap) across five groupings
(`edu_bachelor`, `edu_group5`, `edu_level`, `edu_quintile`, `edu_quintile_split`).
`estimate_idw_station_sets.R` refuses a `station_sets/` folder built from different rules.

### Specification panel, variance decomposition, and descriptive summaries

- **Panel (`build_specification_panel.R`):** joins all Design A grid tables into one
  complete-factorial table (`specification_panel.csv`, 14,400 rows across the three cities,
  0 missing gaps) and verifies parity with the A/B/C robustness run at 3 and 20 km (0 of
  720 rows differ) and with the manuscript's `edu_bachelor` regression (0 of 18 outcomes
  differ). Designs B and C are excluded from the panel because they exist at two buffers and
  one exponent and vary several mechanisms at once.
- **Variance decomposition (`estimate_specification_variance_decomposition.R`):** applies
  saturated factorial ANOVA (`specification_variance_decomposition()`) to each city-outcome's
  complete grid, splitting total gap variance exactly into main effects (first-order shares)
  and interactions (total shares) for both `all_buffers` (1–20 km) and `buffers_3km_or_more`
  (3–20 km). No $p$-values or confidence intervals are attached because grid rows are
  deterministic transformations of the same people and stations; an exact decomposition is
  also preferred over LASSO because sample descriptors are functions of the choices and
  adjacent buffers are near-duplicates. For the math worked by hand and the 7 December 2026
  shares across all three cities, see
  [Variance decomposition, worked by hand](../tutorials/variance_decomposition.md).
- **Descriptive summaries (`table_specification_descriptives.R`):** builds four CSVs and
  three bare booktabs LaTeX tables in `results/tables/specification_sensitivity/panel/`:
  overall spread by city and outcome (`specification_descriptives_overall`), one-at-a-time
  and conditional spread alongside ANOVA shares (`specification_descriptives_by_choice`),
  marginal distributions per individual choice value (`specification_descriptives_by_level`),
  and an equal-weighted cross-city summary on dimensionless exposure-SD and variance-share
  scales (`specification_descriptives_cross_city`). Cities stay separate in native units
  because units and census support counts differ across cities.

### Estimands and conditional uncertainty

Primary estimand: weighted lowest-minus-highest group exposure in native units
(concentration or hours), alongside all group means, population shares, normalized percent
differences `100 * (low / high - 1)`, and standardized gaps scaled by the finest-level
all-adult exposure SD (`sd0`). Zero `high` means or zero `sd0` yield `NA`.

Paired Design A/B comparisons use 999 draws (`seed = 20260910`) resampling coarser parent
units (Bogotá sección/sector, Santiago distrito), carrying all fine units and group cells
together via precollapsed parent/group numerator sums (exact shortcut verified on synthetic
fixtures). Intervals are 95% percentile **conditional geographic-cluster bootstrap
intervals** (unavailable if any draw drops an endpoint group; localidad/comuna/municipal
comparisons, native B across changing samples, and Design C remain descriptive).

Operational screening rules for inference require at least 50 clusters, effective
population-weighted cluster count $\ge 30$, and no cluster holding $\ge 20\%$ of estimation
population (transparent screens, not coverage guarantees). Level-specific HC1 cluster
intervals additionally require all defined groups and a full-rank saturated model. All
intervals condition on fixed pollution data and exposure construction; they omit station
measurement, interpolation-model, time-series, spatial, and full survey-design uncertainty.
Exact observed-population differences remain the primary evidence.

---

## 3. Reference: schema, storage, outputs, and limits

### Specification panel fields (`specification_panel.csv`)

Fixed constants (2023, AEQD distances, point-on-surface points, hourly renormalization,
adults aged 25+, all-adult aggregation weights) are omitted as columns. Compare different
groupings on `gap_paper_sd` or `normalized_pct` together with endpoint shares
(`normalized_pct` is unstable when `high_mean` is near zero; no cutoff is applied).

| Field | Role | Definition | Units |
|---|---|---|---|
| `spec_id` | identifier | city, outcome, grouping, buffer, exponent, support | — |
| `city_id`, `census_year`, `outcome`, `pollutant`, `metric`, `outcome_unit` | identifier | city and census vintage covary; metric is annual mean or hours at or above IT1/IT2 | — |
| `grouping`, `n_groups`, `contrast_label` | choice | education grouping and its headline contrast | — |
| `buffer_km`, `distance_power` | choice | IDW eligibility radius; IDW exponent | km; 1, 2, 3, 5 |
| `level`, `level_label`, `level_rank`, `branch` | choice | support; rank 1 is finest; Bogotá's localidad branch | — |
| `sample_key` | sample | city, pollutant, and buffer: equal keys mean identical people | — |
| `sample_population`, `sample_fine_units`, `sample_share_city` | sample | education-reporting adults, fine units, share of city's education-reporting adults | persons; count; 0–1 |
| `low_group_share`, `high_group_share` | sample | population shares of the endpoint groups in the sample | 0–1 |
| `overlap_with_reference`, `share_in_reference` | sample | share of the 3 km sample in this sample; share of this sample in the 3 km sample | 0–1 |
| `n_clusters`, `n_level_units` | mechanism | support units with sampled adults; total units at the support | count |
| `pw_unit_area_km2`, `median_unit_area_km2`, `pw_unit_population` | mechanism | area of unit the average sampled adult lives in; median area; $\Sigma p^2 / \Sigma p$ | km²; km²; persons |
| `share_variance_retained` | mechanism | exposure variance retained after averaging over the support | 0–1 |
| `mean_eligible_stations`, `share_adults_multistation`, `mean_static_neff`, `mean_max_weight_share`, `median_nearest_eligible_km`, `mean_observed_hours` | mechanism | station weights of the specification, averaged over sampled adults | count; 0–1; count; 0–1; km; hours |
| `gap`, `low_mean`, `high_mean`, `normalized_pct`, `standardized_gap`, `sd0` | estimate | lowest minus highest group; $100(\text{low}/\text{high} - 1)$; `gap / sd0` of this spec | outcome units; %; SD |
| `gap_paper_sd` | estimate | `gap / sd0` of the paper baseline (one fixed scale per city and outcome) | SD |
| `se`, `lower`, `upper`, `inference_status` | estimate | HC1 where operational screens pass | outcome units |
| `gap_paper`, `delta_vs_paper`, `n_choices_vs_paper`, `sign_change_vs_paper` | reference | paper baseline (`edu_bachelor`, finest, 3 km, $p = 1$), change from it, choices changed | outcome units; count |
| `gap_ref_exposure`, `delta_exposure_total`, `delta_exposure_fixed_sample`, `delta_exposure_composition` | reference | change from 3 km, $p = 1$ at the same grouping and support, decomposed | outcome units |
| `gap_ref_fine`, `delta_resolution` | reference | change from the finest support at the same specification (same people) | outcome units |

### Monitoring matrices and storage

Persisted matrices are long-format station-to-station and geography-to-station distances in
Parquet. For Design B, full rebuilt distance Parquets, eligible edges, representative
points, manifests, and per-unit diagnostics are saved (distinguishing catalog, active,
eligible, and contributing stations, plus independent one-unit-at-a-time hourly
reconciliation against core IDW without adding a sparse-matrix tensor dependency). The
rebuilt finest matrix is retained as verification evidence (~43 MB for Bogotá).

### Outputs and review

| Location | Contents |
|---|---|
| `data/interim/resolution_sensitivity/<city>/` | Frozen input/source manifests, raw/canonical ID ledger, crosswalks, adult/group cells, nesting, geometries, points, unit populations, displacement |
| `data/processed/resolution_sensitivity/<city>/B/<level>/` | Rebuilt distances, exposure, frozen groups, eligible edges, station manifests, unit matrix diagnostics |
| `data/processed/resolution_sensitivity/<city>/` | Profiles, contrasts, paired differences/replicates, variance, sample decomposition, classification transitions, audits, verification (`STATUS.txt`) |
| `data/processed/resolution_sensitivity/idw_grid/power_<p>/<city>/` | Fine IDW exposure per buffer and exponent ($p \in \{1, 2, 3, 5\}$); `grid_manifest`, `manuscript_anchors` |
| `data/processed/resolution_sensitivity/design_a_grid/`, `results/tables/specification_sensitivity/design_a/` | Design A grid: samples, support sizes, station weights, contrasts, profiles, decomposition, `design_a_grid_cohort_levels.csv`, threshold ties, single-station checks, `design_a_grid_checks.csv` |
| `data/processed/resolution_sensitivity/specification_panel/`, `results/tables/specification_sensitivity/panel/` | `specification_panel.csv`, profiles, parity/regression anchors, `panel_checks.csv`, `variance_decomposition_{indices,terms}.csv`, `specification_descriptives_{overall,by_choice,by_level,cross_city}.{csv,tex}` |
| `results/figures/specification_sensitivity/design_a/` | `design_a_grid_by_exponent_*.pdf`, `design_a_grid_by_support_*.pdf`, `design_a_grid_exponent2_vs_1_by_support_*.pdf`, `design_a_grid_decomposition_change_*.pdf`, `design_a_grid_decomposition_levels_*.pdf`, `design_a_grid_samples.pdf`, `variance_decomposition.pdf` |
| `results/tables/specification_sensitivity/robustness_designs/`, `results/figures/specification_sensitivity/robustness_designs/` | Compact three-city A/B/C tables (`resolution_multicity_[<folder>_][20km_]*.csv`) and figure packets |
| `results/tables/specification_sensitivity/review/`, `results/figures/specification_sensitivity/review/` | Coauthor review tables/figures (3 vs 20 km Design A and native B, four-definition comparison `resolution_review_definitions_*`, `stations_by_pollutant_sets_2023.csv`, `station_reporting_2023.csv`, `support_variance.*`) |
| `data/processed/resolution_sensitivity/station_sets/`, `results/{tables,figures}/specification_sensitivity/station_sets/` | Restricted 2023 panels, fine IDW exposure, Design A contrasts/decompositions, maps, and comparison tables per station set |
| `data/processed/resolution_sensitivity/resolution_*_bogota_3km_2023.*` | Archived read-only tables of the first Bogotá-only pilot |

Main plots use named city-specific supports (coarse to fine, with separate Bogotá localidad
panels); supplementary plots use log covered-unit counts without assuming cross-city
equivalence. No smoothing or monotonicity constraint is applied, and boxplot whiskers in
matrix figures are descriptive, not confidence intervals.

### Verification boundary, interpretation limits, and source notes

- **Automated and run-level checks:** Every run verifies identifiers, geometry validity,
  representative points, nesting, exact Design A cells, fresh fine distances/IDW, group
  preservation, matrix eligibility/normalization, exposure reconciliation, variance
  identities, sample decompositions, cohort-level identities, and inferential screens.
  Synthetic tests in `tests/testthat/test-specification-grid.R`,
  `test-resolution-*.R`, `test-station-sets.R`, and
  `test-variance-decomposition-worked-example.R` cover edge cases independently of city
  data.
- **Preserved source status and scope boundary:** The preserved Santiago 2017 ArcGIS
  snapshots (`GRAN_SANTIAGO_13_{metro,zonas}.geojson`, `GRAN_SANTIAGO_13_count.json`) and
  São Paulo 2010 weighting-area snapshot (`sp_weighting_areas_2010.rds`) are present under
  `data/downloads/` with `.source.json` provenance receipts. Because this study reads
  frozen derived checkpoints rather than running inside the manuscript `verify.R --full`
  baseline, it is **not** part of the verified 330-product manuscript baseline and makes no
  independent-reproduction claim. Earlier run logs live in the
  [implementation record](../planning/implementation-record.md).
- **Interpretation limits:** Design A studies scale sensitivity of exposure assignment on
  fixed residents and groups; Design B studies the full procedure a researcher with coarser
  data would apply; Design C studies socioeconomic reclassification. None establishes true
  personal exposure, causal effects, a general MAUP zoning effect, or a universal advantage
  of finer supports. Residential assignment, non-population-centered representative points,
  monitoring sparsity, census lags, missing education, mobility, and indoor exposure remain
  limitations.
- **Implementation notes:** A dedicated minimal loader (`config_utils_resolution.R`) keeps
  this optional study from triggering package installs or acquisition code. For Santiago,
  the source audit records 6,139,087 residents and 4,037,849 adults before missing-education
  processing, versus 5,931,919 retained residents and 3,930,887 retained adults; pollution
  coverage tables use the retained adult denominator and keep source counts separate.
