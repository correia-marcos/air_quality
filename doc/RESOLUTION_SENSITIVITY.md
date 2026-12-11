# Specification sensitivity: geographic support, IDW buffer and exponent, education groups

The paper's education groups are five: None, Below secondary, Secondary, Some tertiary and
Bachelor's or more. Its headline test compares adults below a bachelor's degree (levels
1–4) with the rest (levels 5–6), so the baseline of this exercise is the `edu_bachelor`
grouping (`bachelor_3km`, `bachelor_20km`). The five groups, the six levels, the three
groups and the quintiles are declared variants. Quintiles come first in declaration order
because the other groupings reuse their Design B exposure.

**Design A (exposure aggregation) is the primary design**, estimated on a grid of IDW
buffers (1–20 km) and exponents (1 and 2). Design B (re-interpolation at the coarser
support) and Design C (reclassification by area education) are robustness checks at 3 and
20 km with exponent 1. Each design is named wherever its letter appears. The
[folder README](../scripts/process_data/specification_sensitivity/README.md) is the file
map. Numbers quoted below come from the October runs; the run of 30 November, on the
completed-level census, replaces them.

This optional methodological analysis covers Bogotá (2018 census), Santiago (2017),
and São Paulo (2010). Mexico City is excluded. It neither exports manuscript artifacts
nor changes the maintained manuscript run, census definitions, station cleaning, or
original inputs. Analysis remains in R, with reusable functions in `src/` and explicit
execution in `scripts/`.

## Run

Use the project's restored R environment with the existing derived census, geometry,
station, distance, and exposure products present. After the one-time Bogotá crosswalk
(`build_bogota_localidad_crosswalk.R`, a frozen input), run, in order:

```sh
Rscript scripts/process_data/specification_sensitivity/prepare_resolution_inputs.R
Rscript scripts/process_data/specification_sensitivity/estimate_resolution_sensitivity.R
Rscript scripts/tables_images/specification_sensitivity/figure_resolution_sensitivity.R
```

The recipes read no options. The variants they run are declared in
`config/analysis_settings.R`: `resolution_cities`, `resolution_specifications` (one IDW
buffer and one individual education grouping per id; quintile runs first) and
`resolution_figure_specifications` (the variants with review figures).
`resolution_specification()` validates each one and derives its folders and file prefix.
One declared variant runs alone through the specification-sensitivity targets graph, for
example `Rscript scripts/run_targets.R resolution_education_group3_20km`. Undeclared values (another
buffer, grouping or city subset) run with
`Rscript tools/explore/run_resolution_sensitivity.R --run-id=<id> --buffer-km=<km>
--grouping=<g>`, which calls the same functions and writes only to the git-ignored
`data/exploration/<id>/`.

The primary Design A grid then runs (`estimate_idw_specification_grid.R`,
`estimate_design_a_grid.R`), then the review script (`figure_resolution_review.R`), then
the panel (`build_specification_panel.R`,
`estimate_specification_variance_decomposition.R`, `figure_design_a_grid.R`). See the
folder README for the order.

The preparation step records input MD5 hashes and refuses an unreviewed change to an
existing input manifest. It does not download source replacements. The recipes rebuild
every B exposure; only the exploration launcher can reuse one (`--reuse-b`), and only
when the hashes of pollution, distances, IDW code and frozen quintile cells match. A
`STATUS.txt` file says `incomplete` until city verification finishes. Combined tables and
figures require every declared city to be complete.

The B rebuild runs in DuckDB with the memory limit `resolution_duckdb_mem_gb` (32 GB) in
`config/analysis_settings.R`. Changing it changes run time and whether the run fits in
memory, not the estimates. To run on a smaller machine, lower it to fit the machine, or
the memory Docker Desktop allows in the container. The 3 km variants fit in 4 GB; Bogotá
at 20 km ran out of memory at 4 GB and ran at 32 GB. The exploration launcher takes
`--duckdb-mem-gb=<n>` for one run.

The first, Bogotá-only version of this analysis (the manuscript's manzana exposure re-keyed
to five supports, with Design A, a joint A/C specification and a 500-draw manzana
bootstrap) is archived read-only in
`data/processed/resolution_sensitivity/resolution_{ci,bootstrap,variance,decomposition,coverage}_bogota_3km_2023.*`.
It predates the completed-level census and the threshold-tie rule, so no run is compared
with it; see the [implementation record](planning/implementation-record.md).

## Fixed definitions and city supports

All designs use cleaned 2023 station data, the existing pollutant definitions, and hourly
renormalization over available readings. The robustness designs use positive distances no
greater than 3 km (or 20 km) and inverse distance exponent 1; the Design A grid varies
the buffer and the exponent (see below). Representative points use the existing
`st_point_on_surface()` construction after UTM validity repair and transformation to
WGS84. A city-specific evaluation CRS is fixed from the finest support for B.

Annual threshold outcomes count available hourly estimates **at or above** the existing
numerical thresholds: PM10 IT1/IT2 = 150/100 and PM2.5 IT1/IT2 = 75/50. These are hourly
peak-exposure outcomes, not WHO daily-compliance statistics. Missing hourly estimates
do not count as zero exposure. Report observed hours with threshold counts.

Individual education quintiles are cut once, at the freeze, from the manuscript adults
(`*_indiv_groups.parquet`, in census order) with `assign_socio_group()`, before exposure
selection. Their assignment is then frozen: schooling ties depend on geographic ID and
row order, so re-cutting after geographic aggregation would change the classification. Person weights remain unit weights for Bogotá/Santiago and existing
IBGE expansion weights for São Paulo. Adults are 25 or older under existing processing.

| City | Included supports | Specific qualification |
|---|---|---|
| Bogotá | Fine unit → sección → sector → municipio; separate fine → localidad/municipio → municipio | Fine units mix urban blocks and rural sections. Sections/sectors do not nest in localidades. |
| Santiago | Zona censal → distrito censal → comuna | Districts/comunas are metropolitan portions dissolved from selected 2017 zones, not whole administrative territories. |
| São Paulo | Área de ponderação → município | Individual microdata identify weighting areas; finer residence is not inferred. |

The identifier ledger preserves raw and canonical IDs. The crosswalk retains missing
parents; the unmatched-population table retains adults with no finest polygon. They can
enter native B at a valid parent support, but cannot enter a fine exposure assignment
without a fine match. Population audit counts and geometry counts are separate.

Rejected candidates are part of the audit, not silently omitted:

| City | Candidate | Reason for exclusion from the first ladder |
|---|---|---|
| Bogotá | Identifier prefixes 6–14 | About 80.6% of adults remain in one group; little useful intermediate urban resolution. |
| Bogotá | Department or metropolitan total | Insufficient within-city variation and geographic clusters. |
| Santiago | 2017 manzana | Geometry exists; maintained person-to-residence linkage stops at zona. |
| Santiago | Provincia | Five metropolitan portions; pilot B reached only one. Inferential support is inadequate. |
| Santiago | 2024 comuna | Changes census vintage, population, and geography simultaneously. |
| Santiago | Region/metropolitan total | Insufficient within-city resolution. |
| São Paulo | Census tract | 30,815 geometries exist, but weighting-area microdata do not identify finer individual residence. |
| São Paulo | District/subdistrict | 164 distinct IDs exist; no validated weighting-area nesting crosswalk. |

Counts in the rejection table document the approved repository audit, not newly fitted
specifications. The retained-level audit is generated on each run and is authoritative
for the current frozen inputs. No pooled estimate is produced; similar administrative
names do not imply equivalent size, population, or census definitions across cities.

## Design A: exposure aggregation

For each outcome, aggregate saved finest-level annual outcomes with all retained adult
population weights over the predeclared covered fine support, then assign the parent mean
back to the same fine-unit/quintile cells. Education-reporting adults estimate inequality;
all adults weight the aggregation. This deliberately preserves the Bogotá reference.
Averages of annual threshold counts differ from threshold counts of average hourly
concentrations. A never reconstructs a pollution surface or a parent monitoring matrix.

The fixed sample uses the intersection of valid crosswalks across the included supports.
Currently the extra Bogotá locality exclusions do not remove covered adults. Membership
and weights are checked exactly for every A outcome and level. Population variance uses
the aggregation weights and support. The between/within identity and non-increasing
variance are checked along each validated nested branch; no monotonicity is imposed on
the inequality gap or across the sector/locality branches.

## Design B: re-interpolation at the coarser support

Dissolve finest polygons, construct new points, calculate new distances in the fixed city
CRS, apply the original eligibility rule, and rerun the maintained IDW estimator. Geometry
without adults remains part of the geographic support. Keep the station catalog and
reporting histories fixed; eligible and actually contributing stations may change.

Native B includes education-reporting adults with exposure at that level. Pairwise common
B restricts to people covered by both that level and the finest exposure. Both retain
frozen individual quintiles and weights. Native changes are decomposed exactly into:

1. selection from the native B population to the common population;
2. the B versus finest procedure difference on common people;
3. selection from the finest population to the common population.

The middle difference is also split using A on the common people. This distinguishes
exposure aggregation from the additional B procedure change; it does **not** separately
identify causal effects of point movement, station selection, missingness, and weights.
These mechanisms are reported jointly through matrices and exposure diagnostics.

Bogotá municipio, Santiago comuna, and São Paulo município remain visible even with weak
coverage or few clusters. Their gaps and profiles are descriptive; undefined contrasts
remain unavailable. No automatic larger buffer or fewer socioeconomic groups is used.

## Design C: reclassification by area education

Keep finest exposure fixed. Compute each area's mean education using education-reporting
population as denominator, then apply the repository's cumulative-population grouping
convention with total-adult area weights. Keep a fixed intersection of individually
classified adults whose areas can be classified at every included level. Report the five
profiles, actual population shares, and individual-to-area transition tables.

Large areas can skip cumulative quintile bins. Empty groups are not forced into existence;
missing Q1 or Q5 yields an unavailable gap. C changes the reference populations and must
not be interpreted as the same Q1–Q5 contrast as A or B. C is supplementary and descriptive.

## Design A over the IDW buffer and exponent grid (primary)

`estimate_idw_specification_grid.R` reruns the maintained estimator,
`aggregate_idw_exposure()`, on the frozen fine distance matrix and 2023 panel at every
buffer in `resolution_grid_buffers_km` ({1, 2, 3, 5, 8, 10, 12, 15, 17, 20} km) and every
distance exponent in `resolution_grid_distance_powers` ({1, 2, 3, 5}) in
`config/analysis_settings.R` (the manuscript keeps `idw_distance_power <- 1`). Exponent-1
files at 3, 5 and 20 km must reproduce the manuscript exposure files. Existing files from
the same frozen snapshot are skipped on reruns, so adding new exponents computes only the
missing `power_<p>/` directories. Station catalogs extend 20 km beyond each metropolitan
area, so no buffer exceeds 20 km. `estimate_design_a_grid.R` estimates Design A on every
specification for all six education groupings, every city support and all six outcomes
(14,400 specification-panel rows across the three cities), and also evaluates nested fixed
cohorts (`resolution_grid_fixed_sample_buffers_km = c(1, 3)`) in outcome levels across
wider buffers (`design_a_grid_cohort_levels.csv`).

*What each choice changes.* The buffer decides which stations are eligible (`0 < d ≤ b`)
and therefore which fine units have exposure: the Design A sample grows with the buffer
and the samples are nested. The exponent only reweights eligible stations (`w = 1/d^p`):
samples, coverage and observed hours are identical across exponents, so an exponent
comparison at a fixed buffer is a pure-weighting comparison on the same people. A unit
with one eligible station has the same exposure under any exponent; the exponent matters
where two or more stations are in range, which is rare at 3 km and common at 20 km.
Higher exponents (2, 3 and 5) place progressively sharper weight on the nearest station,
approaching nearest-station assignment and damping the smoothing of large buffers. Annual
means, threshold hours (non-linear in the hourly value), group means, gaps, `sd0` and the
variance retained by aggregation can change; distances, station counts and coverage
cannot.

*Threshold ties.* Threshold outcomes count interpolated hours at or above integer
thresholds, and many station readings are integers. Where one station sets the hourly
value, the interpolated `(v·w)/w` can round just below `v`, so an hour exactly at a
threshold is counted or not depending on the weight. `design_a_grid_threshold_ties.csv`
reports the share of station-hours exactly at each threshold, and
`design_a_grid_single_station.csv` the hour differences between exponents for
single-station units, which can only come from this rounding. `aggregate_idw_exposure()`
compares each hourly value with the target minus its proven rounding bound, so an hour
exactly at a target counts whatever the weight.

## Fixed-sample decomposition across buffers

Let G(s; S) be the Design A gap with exposure specification s = (buffer, exponent)
averaged over sample S, r = (3 km, exponent 1) the reference at the same city, grouping,
support and outcome, and S_c = S_s ∩ S_r the people covered by both:

```text
G(s; S_s) − G(r; S_r) =  [G(s; S_c) − G(r; S_c)]     exposure change, same people
                       + [G(s; S_s) − G(s; S_c)]     people added by the larger buffer
                       − [G(r; S_r) − G(r; S_c)]     people the reference has and s lacks
```

Samples are nested in the buffer, so one sample term is zero. The other ordering would need
exposure for units outside the smaller buffer's coverage, which does not exist; this path
is the only computable one, and it is not a Shapley average. The exposure term bundles
more stations, more smoothing and different weights. A change dominated by the sample term
means the larger buffer describes a different population; it does not show that the 3 km
estimate is biased for its own population. Headline estimates always keep each buffer's
own sample; the common-sample gaps are supplementary. Alongside the baseline-subtracted
change plots (`design_a_grid_decomposition_change_*.pdf`), `figure_design_a_grid.R` plots
the same decomposition in unnormalized outcome levels
(`design_a_grid_decomposition_levels_*.pdf`): the observed own-sample gap across 1–20 km
alongside the exposure-change (same people) and sample-change series anchored at the
highlighted 3 km paper baseline dot and dotted horizontal guide. For `b >= 3` km, the
exposure-change line equals the actual gap of the fixed 3 km residents (`G(b; S_3)`); for
`b < 3` km, the sample-change line equals the 3 km exposure gap on buffer `b`'s residents
(`G(3; S_b)`); on each side, the complementary curve adds the remaining decomposition term
to the 3 km baseline so deviations from the 3 km dot still sum to the observed change
exactly. The other primary grid figures follow matching names: `design_a_grid_by_exponent_*.pdf`
(exponents 1, 2, 3, 5 at the finest support), `design_a_grid_by_support_*.pdf` (supports at
exponent 1), `design_a_grid_exponent2_vs_1_by_support_*.pdf` (exponent 2 minus exponent 1
by support), `design_a_grid_samples.pdf` and `variance_decomposition.pdf`.

| Comparison | People | What the difference measures |
|---|---|---|
| Supports, Design A, same buffer, exponent and grouping | Fixed (asserted) | Exposure aggregation only |
| Exponents, Design A, same buffer | Fixed (asserted) | Weighting only |
| Groupings, same specification | Same people and weights (asserted) | A different contrast |
| Buffers, own samples | Nested, changing | Exposure construction and population represented |
| Buffers, common sample | Fixed | Exposure construction only |
| Native B across supports (robustness) | Changing | Rebuilt exposure and selection |
| C across supports (robustness) | Fixed, area groups | Classification change |

## Station sets

The grid interpolates every station with a valid reading of the pollutant in 2023. A
station set keeps fewer stations by a rule on their reporting, declared in
`resolution_station_sets` (`config/analysis_settings.R`). A station enters the network of
pollutant p when p and every pollutant in `require` have valid hours in at least
`min_months` calendar months; a month counts when it has at least one valid hour. Five
sets run at exponent 1 on `resolution_station_set_buffers_km` (1, 2, 3, 5, 10, 20 km):

| Set | Rule | What it removes |
|---|---|---|
| `both_pollutants` | `require` = PM10 and PM2.5, `min_months` = 1 | Stations that report only one pollutant |
| `three_months` | `require` = none, `min_months` = 3 | A pollutant's records shorter than three months |
| `six_months` | `require` = none, `min_months` = 6 | A pollutant's records in fewer than six months |
| `nine_months` | `require` = none, `min_months` = 9 | A pollutant's records in fewer than nine months |
| `twelve_months` | `require` = none, `min_months` = 12 | A pollutant's records missing any month |

The month sets are nested: each keeps a subset of the stations of the shorter rule. A
month with one valid hour counts as reported, so the rules separate part-year records from
full-year ones, not dense from sparse ones. `estimate_idw_station_sets.R` refuses a
`station_sets/` folder built from other rules; move such a folder aside before the run.

*Where the rule sits.* Reporting is known only once the hourly panel exists, and the hours
that enter interpolation only after outlier cleaning. The city recipes choose stations by
location before any reading exists. Outlier cleaning compares each reading with
neighbouring stations, so removing stations before it would change the cleaned values of
the stations kept. The rule therefore sits after cleaning and before interpolation:
`station_reporting()` counts hours and months in the frozen 2023 panel,
`station_set_members()` applies the rule, and `restrict_station_panel()` blanks the
readings outside the set. IDW drops a missing reading from the numerator and the
denominator of each hourly mean, so a blanked reading is the same as removing that station
for that pollutant; `aggregate_idw_exposure()` runs unchanged on the frozen fine matrix.
The manuscript graph is unchanged.

*What a set can change.* A station that never reports a pollutant never contributes to
that pollutant's exposure, so `both_pollutants` changes PM2.5 only by removing PM2.5-only
stations and PM10 only by removing PM10-only stations. Removing stations can only shrink a
unit's eligible set, so each set's sample is nested in the default sample at the same
buffer. `estimate_design_a_station_sets.R` splits the change from the default stations at
the same buffer with the fixed-sample decomposition above (the people both cover, then
the people the set loses), and the change from the set's own 3 km estimate the same way.

*Checks.* Wherever a set keeps a pollutant's whole network, its exposure must equal the
default grid file at the same buffer (`default_anchors`). The default Design A gaps are
recomputed and must equal the saved grid; set samples must sit inside the default samples
and nest in the buffer; both decompositions must add up. Five groupings: the paper's
comparison of adults below a bachelor's degree with the rest, the five education groups,
the six education levels, the frozen quintiles and quintiles with split ties. The variance decomposition is not rerun for the sets.

## Specification panel and variance decomposition

`build_specification_panel.R` writes `specification_panel.csv`: one row per Design A
estimate of the lowest-minus-highest gap for one city, outcome, grouping, buffer, exponent
and support (a complete factorial within each city). B and C are excluded: they exist at
two buffers and one exponent and change several things at once.

| Field | Role | Definition | Units |
|---|---|---|---|
| `spec_id` | identifier | city, outcome, grouping, buffer, exponent, support | — |
| `city_id`, `census_year`, `outcome`, `pollutant`, `metric`, `outcome_unit` | identifier | city and census vintage covary; metric is annual mean or hours at or above IT1/IT2 | — |
| `grouping`, `n_groups`, `contrast_label` | choice | education grouping and its headline contrast | — |
| `buffer_km`, `distance_power` | choice | IDW eligibility radius; IDW exponent | km; 1, 2, 3, 5 |
| `level`, `level_label`, `level_rank`, `branch` | choice | support; rank 1 is finest; Bogotá's localidad branch | — |
| `sample_key` | sample | city, pollutant and buffer: equal keys mean identical people | — |
| `sample_population`, `sample_fine_units`, `sample_share_city` | sample | education-reporting adults, fine units, share of the city's education-reporting adults | persons; count; 0–1 |
| `low_group_share`, `high_group_share` | sample | population shares of the endpoint groups in the sample | 0–1 |
| `overlap_with_reference`, `share_in_reference` | sample | share of the 3 km sample in this sample; share of this sample in the 3 km sample | 0–1 |
| `n_clusters`, `n_level_units` | mechanism | support units with sampled adults; units at the support | count |
| `pw_unit_area_km2`, `median_unit_area_km2`, `pw_unit_population` | mechanism | area of the unit the average sampled adult lives in; median area; Σp²/Σp sampled adults | km²; km²; persons |
| `share_variance_retained` | mechanism | exposure variance retained after averaging over the support | 0–1 |
| `mean_eligible_stations`, `share_adults_multistation`, `mean_static_neff`, `mean_max_weight_share`, `median_nearest_eligible_km`, `mean_observed_hours` | mechanism | station weights of the specification, averaged over sampled adults | count; 0–1; count; 0–1; km; hours |
| `gap`, `low_mean`, `high_mean`, `normalized_pct`, `standardized_gap`, `sd0` | estimate | lowest minus highest group; 100(low/high − 1); gap / sd0 of this specification | outcome units; %; SD |
| `gap_paper_sd` | estimate | gap / sd0 of the paper baseline: one fixed scale per city and outcome | SD |
| `se`, `lower`, `upper`, `inference_status` | estimate | HC1 where the existing screens pass | outcome units |
| `gap_paper`, `delta_vs_paper`, `n_choices_vs_paper`, `sign_change_vs_paper` | reference | paper baseline (below a bachelor's degree against the rest, finest, 3 km, exponent 1), change from it, choices changed | outcome units; count |
| `gap_ref_exposure`, `delta_exposure_total`, `delta_exposure_fixed_sample`, `delta_exposure_composition` | reference | change from 3 km and exponent 1 at the same grouping and support, decomposed | outcome units |
| `gap_ref_fine`, `delta_resolution` | reference | change from the finest support at the same specification (same people) | outcome units |

Fixed constants (2023, AEQD distances, point-on-surface points, hourly renormalization,
adults aged 25+, all-adult aggregation weights) are not columns. Groupings change the
estimand, so compare them on `gap_paper_sd` or `normalized_pct` with the endpoint shares.
`normalized_pct` is unstable when `high_mean` is near zero; no cutoff is applied.

`estimate_specification_variance_decomposition.R` splits the variance of the gap over each
city's complete grid exactly into main effects and interactions of support, grouping,
buffer and exponent (a saturated factorial ANOVA, i.e. a functional-ANOVA or Sobol
decomposition with every chosen value weighted equally). It reports first-order and total
shares, for all buffers and for buffers of 3 km or more, because the shares describe the
chosen grid. A buffer where some gap is undefined is dropped from that city's grid and
recorded. There is no test or interval: rows are deterministic transformations of the same
people and stations, not independent observations. For the same reason, and because
sample descriptors are functions of the choices, choices are nested in cities and adjacent
buffers are near-duplicates, a LASSO would select arbitrarily among aliased predictors;
the exact decomposition is preferred.

`table_specification_descriptives.R` summarizes the specification panel and variance shares
into four CSV tables and three bare booktabs LaTeX tables in
`results/tables/specification_sensitivity/panel/`: overall spread by city and outcome
(`specification_descriptives_overall`), one-at-a-time and conditional spread by choice
(`specification_descriptives_by_choice`), marginal distributions by individual choice value
(`specification_descriptives_by_level`), and an equal-weighted cross-city summary on
dimensionless exposure-SD and variance-share scales (`specification_descriptives_cross_city`).
Cities stay separate in native units because outcome units and census support counts differ
across cities; only dimensionless measures are pooled across cities, with equal weight per
city-outcome cell.

## Estimands and conditional uncertainty

Primary: weighted Q1 minus Q5 exposure, in documented concentration units or hours.
Also report all five means, population shares, normalized percent differences
`100 * (Q1 / Q5 - 1)`, and a standardized gap using the **fixed finest-level all-adult SD**.
Zero Q5 means or zero baseline SD produce NA for the corresponding normalized measure.

New paired comparisons use 999 draws, seed 20260910, resampling the comparison's coarser
parent units: Bogotá sección/sector and Santiago distrito. Each draw carries all fine
units and quintile cells together. Repeated parents contribute repeatedly without a
Cartesian join. Recomputing A within a whole-parent draw gives the same parent mean;
precollapsed parent/group numerator sums implement that identity exactly. B exposure
outputs are held fixed for common-sample resampling. Store every paired replicate.

Intervals are 95% percentile **conditional geographic-cluster bootstrap intervals**.
All draws must contain both endpoint groups; otherwise the interval is unavailable.
Localidad/comuna/municipal comparisons and C are descriptive. Native B decompositions
between changing populations do not receive paired confidence intervals.

As a conservative operational check, inference additionally requires at least 50 clusters,
effective population-weighted cluster count at least 30, and no cluster containing 20%
or more of the estimation population. These are transparent screening rules, not a
coverage guarantee. Level-specific HC1 geographic-cluster intervals for A/native B are
secondary and also require all five groups and a full-rank saturated model. The gap's
closed-form covariance is checked against the maintained weighted regression.

These intervals condition on pollution data and exposure construction. They omit station
measurement, interpolation-model, time-series, and full survey-design uncertainty.
Resampling parents does not eliminate spatial dependence or dependence through shared
stations. Exact observed-population differences are the primary evidence.

## Education groupings (optional)

The frozen individual quintiles cut inside tied schooling values, and
`assign_socio_group()` then splits the tied adults by geographic-code order (up to 30% of
a city's adults sit in a split value). Each declared variant names one individual
grouping. Every alternative uses the same people and weights as the quintile run
(asserted unit by unit); only the labels change.

| Grouping | Groups | Headline contrast | Output folder |
|---|---|---|---|
| `edu_quintile` (default) | Frozen quintiles; ties split by geo_id order | Q1 − Q5 | `resolution_sensitivity/` |
| `edu_quintile_split` | Quintiles; each tied value split across adjacent quintiles in proportion | Q1 − Q5 | `quintile_split/` |
| `edu_group3` | Three attainment groups: bands 1–2, 3–4, 5–6 below | Below secondary − bachelor's or more | `education_group3/` |
| `edu_level` | The six attainment bands below | None − graduate | `education_level/` |
| `edu_group5` | The paper's five groups: levels 1–4, then 5–6 merged | None − bachelor's or more | `education_group5/` |
| `edu_bachelor` | Paper baseline: levels 1–4 against 5–6 | Below bachelor's − bachelor's or more | `bachelor/` |

Split quintiles (`split_socio_group_cells()`) give every adult with one schooling value the
same shares of the quintiles that value spans, so each quintile holds exactly 20% of the
weight and no geographic order enters. Cells then carry fractional weights. This is the
bridge to the paper's quintile specification.

The attainment groupings use the six bands each census module derives from the harmonized
`educ_years` (`education_level_bands` in `config/analysis_settings.R`):

| `edu_level` | Band | Label | Three groups | Bogotá | Santiago | São Paulo |
|---|---|---|---|---:|---:|---:|
| 1 | `no_education` | None | 1 Below secondary | 2.3 | 1.8 | 10.2 |
| 2 | `high_school_incomplete` | Below secondary | 1 Below secondary | 30.2 | 30.9 | 44.4 |
| 3 | `high_school_complete` | Secondary | 2 Secondary to some tertiary | 27.3 | 30.3 | 23.0 |
| 4 | `college_incomplete` | Some tertiary | 2 Secondary to some tertiary | 16.4 | 14.5 | 5.3 |
| 5 | `college_complete` | Bachelor's | 3 Bachelor's or more | 17.0 | 19.2 | 14.2 |
| 6 | `graduate_educ` | Graduate | 3 Bachelor's or more | 6.8 | 3.3 | 2.9 |

Percentages are weighted shares of education-reporting adults in the IDW adults files
frozen on 30 November 2026; the three groups hold 32.5/43.7/23.8 (Bogotá),
32.7/44.8/22.5 (Santiago) and 54.6/28.3/17.1 (São Paulo). Each census file carries
`edu_level`, cut from completed years by `assign_education_levels()` with one set of cut
points for every city, and the merged groupings map it (`education_group_maps`). A city's
groups are those populated in its frozen population. The six-level endpoints are small
(1.8–10.2% and 2.9–6.8%); the five groups merge the top two.

Bogotá 2018 provides only `P_NIVEL_ANOSR`, the highest level reached without its last
grade; the public person files for Bogotá and Cundinamarca do not contain `P_NIVEL_ANOS`.
An adult still attending is therefore coded one step below the level (`PA_ASISTENCIA`), as
São Paulo codes current students: 16.7% of adults aged 25 or older at universitario attend
(10.8% at técnica/tecnológica). Santiago codes tertiary levels by the completion flag
`p15a`. See `doc/reference/data_dictionary.md` §7 for the crosswalks. Technical tertiary degrees sit in
"Some tertiary" in Bogotá and Santiago; Brazilian tecnólogo degrees are expected among
completed graduação (17), which has not been verified against the IBGE codebook. These
differences matter for cross-city magnitudes more than for within-city resolution changes.

Estimands, decomposition, variances, bootstrap and feasibility screens are unchanged; the
gap is the lowest minus the highest group and HC1 requires every group of the city. In C,
both quintile groupings use area quintiles of mean schooling, and the attainment groupings
give each area the weighted median group of its education-reporting adults (lower median
on ties). With six bands few areas have an endpoint median, so the C gap is unavailable at
every support except Bogotá's fine units, where the level-1 area group holds 26 adults.

Alternative groupings reuse the quintile run's B exposures at the same buffer after
checking their pollution, distance-matrix and IDW-code hashes; interpolation never sees
socioeconomic groups. The matrix diagnostics are rerun as an independent reconciliation:

```sh
Rscript scripts/run_targets.R resolution_education_group3_3km     # or any declared id
Rscript scripts/run_targets.R resolution_education_group3_20km
Rscript scripts/tables_images/specification_sensitivity/figure_resolution_review.R
```

The quintile variant at the same buffer runs first; the validator refuses any other
declared order. Tables are named
`results/tables/specification_sensitivity/robustness_designs/resolution_multicity_<folder>_[20km_]*`. The review script draws the
3 km versus 20 km native-B comparison for every grouping and the Design A headline gaps of
the four definitions side by side (`resolution_review_definitions_*`). Quintile products
and the frozen inputs are untouched.

## Monitoring matrices and storage

Persisted repository matrices are long-format station-to-station and geography-to-station
distances. Eligibility is an implicit positive-distance ≤3 km filter. Static weights are
inverse distances; actual normalized weights vary by pollutant and hour. Station-to-station
distances and the fine pollution surface are invariant inputs to A.

For B, save full new distance Parquets, eligible edges, points, manifests, and per-unit
summaries. Distinguish catalog, active, eligible, and contributing stations. Diagnostics
include nearest distances, eligible station counts, population coverage, static/effective
station counts, weight concentration, row sums, zero-weight hours, contributing stations
gained/lost, and representative-point movement. Independently reconstruct hourly values
one unit at a time to reconcile annual means and threshold counts against core IDW.
No geography × station × hour tensor or new sparse-matrix dependency is introduced.
The rebuilt fine matrix is retained as verification evidence, alongside its comparison
with the original; it can be reconstructed from the frozen inputs.

## Outputs and review

| Location | Contents |
|---|---|
| `data/interim/resolution_sensitivity/<city>/` | Frozen input/source manifests, raw/canonical ID ledger, crosswalks, adult/quintile cells, nesting, geometries, points, unit populations, displacement |
| `data/processed/resolution_sensitivity/<city>/B/<level>/` | Rebuilt distances, exposure, frozen groups, eligible edges, station manifests, unit matrix diagnostics |
| `data/processed/resolution_sensitivity/<city>/` | Profiles, contrasts, paired differences/replicates, variance, sample decomposition, classification transitions, audits and verification |
| `results/tables/specification_sensitivity/robustness_designs/resolution_multicity_*.csv` | Compact three-city robustness tables |
| `results/figures/specification_sensitivity/robustness_designs/resolution_multicity*.pdf` | Separate design figures and one multipage review packet |
| `data/processed/resolution_sensitivity/idw_grid/power_<p>/<city>/` | Fine IDW exposure per buffer and exponent; `grid_manifest`, `manuscript_anchors` |
| `data/processed/resolution_sensitivity/design_a_grid/`, `results/tables/specification_sensitivity/design_a/` | Design A grid: samples, support sizes, station weights, contrasts, profiles, decomposition, threshold ties, single-station checks, checks |
| `data/processed/resolution_sensitivity/specification_panel/`, `results/tables/specification_sensitivity/panel/` | Specification panel, profiles, parity and regression anchors, checks, variance decomposition |
| `results/figures/specification_sensitivity/design_a/` | Design A grid figures and variance shares |
| `data/processed/resolution_sensitivity/station_sets/<set>/` | Restricted 2023 panels and fine IDW exposure per station set; `set_manifest`, `default_anchors`, `snapshot.csv` |
| `data/processed/resolution_sensitivity/station_sets/design_a/`, `results/tables/specification_sensitivity/station_sets/`, `results/figures/specification_sensitivity/station_sets/` | Station-set samples, station weights, contrasts, profiles, decompositions, checks, comparison table, station maps and figures |
| `results/tables/specification_sensitivity/review/stations_by_pollutant_sets_2023.csv`, `station_reporting_2023.csv` | Stations by pollutant (four cities), valid hours before and after cleaning, months, first and last hour |
| `results/tables/specification_sensitivity/review/support_variance_*.csv`, `results/figures/specification_sensitivity/review/support_variance.pdf` | Support size, variance retained, gap relative to the finest support and intervals; change of the gap against the variance lost |
| `results/tables/specification_sensitivity/review/`, `results/figures/specification_sensitivity/review/` | Coauthor review tables and figures, including the 3 km versus 20 km Design A comparison |
| `data/processed/resolution_sensitivity/resolution_*_bogota_3km_2023.*` | Archived tables of the first, Bogotá-only analysis; read-only, compared with no run |
| `data/processed/resolution_sensitivity/<folder>/[buffer_20km/]<city>/` | Same products for an alternative grouping (`quintile_split`, `education_group3`, `education_level`); its group cells; copied B exposures with `exposure_source.csv` |
| `.../robustness_designs/resolution_multicity_<folder>_[20km_]*.csv` and figures, `.../review/resolution_review_<folder>_buffer_*`, `resolution_review_definitions_*` | Alternative-grouping tables, figure packets, 3 km versus 20 km figures and the four-definition comparison |

Main plots use named city-specific supports, coarse to fine, with separate Bogotá locality
panels. Supplementary plots use log covered-unit counts without assuming geographic
comparability. No smoothing or monotone inequality constraint is applied. Whiskers in
matrix distribution figures are descriptive boxplot whiskers, not confidence intervals.

## Verification boundary and interpretation

The run checks identifiers, valid geometry, representative points, nesting, exact A cells,
fresh fine distances/IDW, group preservation, matrix eligibility and normalization, exposure
reconciliation, variance identities, sample decomposition, and inferential feasibility.
Synthetic tests cover unequal weights, missing education, tied schooling, missing parents,
non-nesting, empty groups, zero denominators, threshold nonlinearity, the 3 km boundary,
zero distances, missing hours, bootstrap duplication, and regression equivalence.

Preserved Santiago geometry responses and São Paulo's unfiltered weighting-area source
snapshot are absent at their declared locations. The derived geometries permit this
conditional analysis with recorded hashes. This is **not a clean-source reproduction**.
Recovering or replacing those snapshots needs a separate source-data decision. No full
release reproduction or independent researcher review is claimed.

A studies scale sensitivity of exposure assignment on fixed people and SES groups. B
studies the complete procedure a researcher with coarser data would apply. C studies
socioeconomic classification. None establishes personal exposure truth, a causal effect,
a MAUP zoning effect, or a universal advantage of finer supports. Residential assignment,
non-population-centered representative points, monitoring interpolation and gaps, historical
censuses, missing education, mobility, indoor exposure, and time-activity patterns remain
limitations. Findings may conditionally inform environmental-justice screening and
monitoring assessment; they do not establish optimal station placement or intervention
effects. Start with a coauthor methodological appendix; review results before any manuscript
prose reconciliation or export.

## Execution evidence

Each run writes its verification tables and one `STATUS.txt` per city. The records of
earlier runs are in the [implementation record](planning/implementation-record.md).

## Implementation choices

A dedicated minimal dependency loader keeps this optional workflow from invoking package
installation or acquisition-specific setup. The fresh finest distance matrix is retained
alongside its original-input hash and exact comparison, so the isolated exposure rebuild
is directly reviewable; this adds approximately 43 MB for Bogotá relative to referencing
the original alone. Coarse outputs use the same long-Parquet convention. Whole-parent
bootstrap numerator aggregation is an exact computational shortcut for rebuilding each
parent mean inside each sampled parent draw, as verified by synthetic examples.

For Santiago, the source audit reproduces 6,139,087 residents and 4,037,849 adults before
missing-education processing, compared with 5,931,919 retained residents and 3,930,887
retained adults. Pollution coverage tables use the retained adult denominator and keep
these source counts separate.
