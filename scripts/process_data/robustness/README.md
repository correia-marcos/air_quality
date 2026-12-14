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
| `education_level6/` | Socioeconomic groups: the six education levels, Graduate as the reference, instead of the five groups (bachelor's and graduate apart), at 3 km (`level6_exposure_buffer_km`) | `estimate_exposure_level6.R`, then [`figure_exposure_level6.R`](../../tables_images/robustness/education_level6/figure_exposure_level6.R) | `data/processed/idw_regressions/exposure_{ci_estimates,group_summaries}_education_level6_3km_2023.*`, 12 PDFs in `results/figures/robustness/education_level6/` |

The exposure with imputed hourly readings is also a check on the main analysis, but its
figures are printed in the manuscript, so it has its own analysis folder,
[`../imputation/`](../imputation/).

## Outputs and historical summary

Each check writes its estimates (`exposure_ci_estimates_*.csv` and
`exposure_group_summaries_*.csv`) under `data/processed/idw_regressions/` and its figures
under `results/figures/robustness/<check>/`. The earlier 19 November 2026 three-group
summary (from the pre-recode census) is archived in
[the implementation record](../../../doc/planning/implementation-record.md).
