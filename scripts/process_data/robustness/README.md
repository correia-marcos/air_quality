# Robustness checks

Each check here repeats the exposure analysis in [`../exposure/`](../exposure/) with one
choice changed, to show that the education and income gaps do not depend on it. The checks
run with the manuscript (`Rscript scripts/run_pipeline.R`, or
`Rscript scripts/run_targets.R robustness` alone). None of their tables or figures is among the exported
manuscript files in [`config/paper_artifacts.csv`](../../../config/paper_artifacts.csv).
Their settings are in the Robustness section of
[`config/analysis_settings.R`](../../../config/analysis_settings.R).

| Folder | Choice changed | Recipes, in run order | Outputs |
|---|---|---|---|
| `buffer_5km/` | IDW buffer: 5 km (`robustness_buffer_km`) instead of 3 km | `estimate_idw_5km.R`, `estimate_exposure_5km.R`, then [`figure_exposure_5km.R`](../../tables_images/robustness/buffer_5km/figure_exposure_5km.R) | `data/processed/idw_estimates/<city>/*_5km_*`, `data/processed/idw_regressions/exposure_*_5km_2023.*`, 18 PDFs in `results/figures/robustness/buffer_5km/` |
| `individual_regression/` | Estimator: each person's exposure regressed on their education group, instead of group-level estimates | `estimate_exposure_individual.R` | `data/processed/idw_regressions/exposure_ci_estimates_education_individual_3km_2023.*` |
| `education_group3/` | Socioeconomic groups: three attainment groups (below secondary; secondary to some tertiary; bachelor's or more; `education_group3_of_level`) instead of the five education groups, at 3 km (`group3_exposure_buffer_km`) | `estimate_exposure_group3.R`, then [`figure_exposure_group3.R`](../../tables_images/robustness/education_group3/figure_exposure_group3.R) | `data/processed/idw_regressions/exposure_{ci_estimates,group_summaries}_education_group3_3km_2023.*`, 12 PDFs in `results/figures/robustness/education_group3/` |
| `education_level6/` | Socioeconomic groups: the six education levels, Graduate as the reference, instead of the five groups (bachelor's and graduate apart), at 3 km (`level6_exposure_buffer_km`) | `estimate_exposure_level6.R`, then [`figure_exposure_level6.R`](../../tables_images/robustness/education_level6/figure_exposure_level6.R) | `data/processed/idw_regressions/exposure_{ci_estimates,group_summaries}_education_level6_3km_2023.*`, PDFs in `results/figures/robustness/education_level6/` |

The exposure with imputed hourly readings is also a check on the main analysis, but its
figures are printed in the manuscript, so it has its own analysis folder,
[`../imputation/`](../imputation/).

## Results: three education groups

These results are from the run of 19 November 2026, before the completed-level recode of
26 November and when the main run used the six levels; rerun and rewrite them after the
next build. The paper's main run now uses five groups (Bachelor's or more as the
reference), so the three-group reference matches the main run's.

The three groups merge the six levels in pairs: None and below secondary; secondary and
some tertiary; bachelor's and graduate. The adults are those of the main run: for every
city and pollutant, the group populations add up to the six-level total (Bogotá PM10:
4,255,038 adults). The build finished without errors.

Each estimate is a group's population-weighted mean exposure divided by the mean of the
bachelor's-or-more group, minus one: 0.197 means 19.7% more exposure. The table shows
annual means at 3 km with 95% intervals. The last column is the main run's contrast
between adults with no schooling and graduates.

| City | Pollutant | Below secondary | Secondary to some tertiary | Main run: None vs Graduate |
|---|---|---|---|---|
| Bogotá | PM10 | 0.197 [0.189, 0.205] | 0.171 [0.164, 0.177] | 0.223 [0.215, 0.232] |
| Bogotá | PM2.5 | 0.138 [0.131, 0.145] | 0.125 [0.119, 0.130] | 0.152 [0.145, 0.159] |
| Mexico City | PM10 | 0.108 [0.014, 0.202] | 0.045 [−0.010, 0.101] | 0.131 [0.049, 0.212] |
| Mexico City | PM2.5 | −0.004 [−0.080, 0.072] | −0.005 [−0.034, 0.023] | 0.010 (no interval) |
| Santiago | PM10 | 0.033 [0.017, 0.049] | 0.027 [0.013, 0.041] | 0.071 [0.044, 0.098] |
| Santiago | PM2.5 | 0.062 [0.049, 0.075] | 0.044 [0.033, 0.054] | 0.101 [0.080, 0.121] |
| São Paulo | PM10 | 0.030 [0.012, 0.048] | 0.023 [0.008, 0.038] | 0.041 [0.017, 0.065] |
| São Paulo | PM2.5 | −0.007 [−0.039, 0.025] | −0.004 [−0.030, 0.022] | −0.001 [−0.040, 0.038] |

Group shares of the 3 km PM10 sample, from least to most educated:

- Bogotá: 29.5, 41.3 and 29.2%.
- Mexico City: 42.6, 44.0 and 13.4%.
- Santiago: 36.6, 49.4 and 14.0%.
- São Paulo: 50.2, 28.0 and 21.8%.

What the check shows:

- **The same conclusions.** The check covers 24 combinations of city, pollutant and
  outcome (the annual mean and hours above IT1 and IT2). Wherever either run's interval
  lies above zero, the other run's estimate is positive too. The bottom group is at least
  as exposed as the middle group, except in three combinations where no interval excludes
  zero (Mexico City PM2.5 hours above IT1; São Paulo PM2.5 annual mean and hours above
  IT2).
- **Bogotá and Santiago** have positive gaps with intervals above zero for all six
  outcomes, as in the main run. So does **São Paulo PM10**. São Paulo PM2.5 shows no gap
  in the annual mean or in hours above IT2, in either run.
- **Smaller gaps.** The three-group gaps are smaller than the main run's None-vs-Graduate
  gap. One reason is the reference group: it adds bachelor's holders, who are more
  exposed than graduates (the main run's bachelor's estimates are positive for every
  city, pollutant and outcome). In Santiago, for example, the PM10 annual-mean gap falls from 0.071 to
  0.033.
- **Two intervals now include zero:**
  - Mexico City PM10 hours above IT1: 1.318 [−0.179, 2.815], against the main run's
    None-vs-Graduate 1.746 [0.189, 3.303];
  - São Paulo PM2.5 hours above IT1: 0.208 [−0.004, 0.419], against 0.354
    [0.066, 0.642] in the main run. The São Paulo middle group's gap still excludes
    zero: 0.183 [0.022, 0.343].

  The Mexico City middle group's intervals include zero for every PM10 outcome. Mexico
  City has 10 geographic clusters for PM10.
- **Mexico City PM2.5.** The main run has no intervals here (6 clusters for 6
  coefficients). With three groups the intervals exist, but they rest on 6 clusters; read
  them with caution.
- **São Paulo groups depend on the 2010 census recode** under scientific review
  (`sp_process_census_2010()`). The recode gives a level to adults who never attended
  school and to adults still studying; before, they had none and left the sample.
  Unfinished graduação (12 or 14 years) falls in the middle group either way.

Source files: `exposure_ci_estimates_education_group3_3km_2023.csv` and
`exposure_group_summaries_education_group3_3km_2023.csv` in `data/processed/idw_regressions/`,
compared with `exposure_ci_estimates_education_3km_2023.csv`. The figures are in
`results/figures/robustness/education_group3/`.
