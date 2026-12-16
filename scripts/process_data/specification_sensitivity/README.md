# Specification sensitivity: file map

How much do analytical choices move the estimated education gap in pollution exposure?
This optional analysis varies four of them for Bogotá (2018 census), Santiago (2017) and
São Paulo (2010): the geographic support (`geo_id` resolution), the IDW buffer, the IDW
distance exponent and the definition of education groups. The manuscript keeps its own
specification (finest support, 3 km, exponent 1, adults below a bachelor's degree
against the rest, the `edu_bachelor` grouping). Definitions, interpretation
and limitations are in [the guide](../../../doc/guides/specification-sensitivity.md) (with
the variance shares worked by hand in
[the tutorial](../../../doc/tutorials/variance_decomposition.md)); this page is
the map of scripts, functions and outputs.

**Design A (exposure aggregation) is the primary design.** It keeps people, groups and
weights fixed and averages fine-unit exposure over each support. It runs on the full
buffer × exponent grid. Design B (re-interpolation at the coarser support: exposure
rebuilt at each support) and Design C (reclassification by area education) are
robustness checks at 3 and 20 km with exponent 1.

## Run order

| Step | Script | Role | Main functions | Inputs → outputs |
|---|---|---|---|---|
| 0 | `build_bogota_localidad_crosswalk.R` | Bogotá input | — | Manzanas and localidades → crosswalk |
| 1 | `prepare_resolution_inputs.R` | Freeze inputs | `resolution_freeze_inputs()`, `resolution_population_cells()`, `resolution_support_keys()`, `resolution_support_matrices()` | Manuscript derived files → frozen, hashed inputs in `data/interim/resolution_sensitivity/<city>/` and support distance matrices |
| 2 | `estimate_resolution_sensitivity.R` | Robustness A/B/C | `resolution_specification()`, `run_resolution_city()` | Frozen inputs, for each declared variant (buffer × grouping in `resolution_specifications`) → `results/tables/specification_sensitivity/robustness_designs/` |
| 3 | `estimate_idw_specification_grid.R` | Primary inputs | `aggregate_idw_exposure()`, `idw_grid_anchor()` | Frozen fine matrix and 2023 panel → fine exposure for 10 buffers at all declared exponents (1, 2, 3, 5) in `data/processed/resolution_sensitivity/idw_grid/` |
| 4 | `estimate_design_a_grid.R` | Primary estimates | `design_a_sample()`, `design_a_estimate()`, `design_a_decomposition()`, `idw_station_weights()` | Grid exposures → `results/tables/specification_sensitivity/design_a/` (including nested fixed-cohort levels) |
| 5 | `../../tables_images/specification_sensitivity/figure_resolution_review.R` | Coauthor review | `resolution_buffer_plot_data()`, `plot_resolution_buffer_gaps()` | Robustness and grid tables → `review/` tables and figures (3 vs 20 km, Design A and native B) |
| 6 | `build_specification_panel.R` | Analysis table | `specification_panel()`, `specification_add_baselines()` | Grid tables → `results/tables/specification_sensitivity/panel/specification_panel.csv` |
| 7 | `estimate_specification_variance_decomposition.R` | Which choices matter | `specification_variance_decomposition()` | Panel → variance shares per choice |
| 8 | `../../tables_images/specification_sensitivity/figure_design_a_grid.R` | Primary figures | `plot_design_a_*()`, `plot_variance_shares()` | Grid tables and shares → `results/figures/specification_sensitivity/design_a/` (`by_exponent`, `by_support`, `exponent2_vs_1_by_support`, `samples`, `decomposition_change`, `decomposition_levels`, `variance_decomposition`) |
| 8b | `../../tables_images/specification_sensitivity/table_specification_descriptives.R` | Descriptive tables | `specification_*_summary()`, `latex_specification_*()` | Specification panel and variance shares → `results/tables/specification_sensitivity/panel/specification_descriptives_*.{csv,tex}` |
| — | `../../tables_images/specification_sensitivity/figure_resolution_sensitivity.R` | Robustness figures | `resolution_figure_tables()`, `plot_resolution_designs()`, `plot_resolution_monitoring()` | Robustness tables of the 3 km variants → `robustness_designs/` figure packets |
| 9 | `estimate_idw_station_sets.R` | Station-set inputs | `station_reporting()`, `station_set_members()`, `restrict_station_panel()`, `aggregate_idw_exposure()` | Frozen panels and fine matrices → station tables in `review/`, fine exposure per set in `resolution_station_sets` at exponent 1 in `data/processed/resolution_sensitivity/station_sets/` |
| 10 | `estimate_design_a_station_sets.R` | Station-set estimates | `design_a_sample()`, `design_a_estimate()`, `design_a_decomposition()` | Set and default exposures → `results/tables/specification_sensitivity/station_sets/` |
| 11 | `../../tables_images/specification_sensitivity/figure_station_sets.R` | Station-set figures | `plot_station_set_map()`, `plot_resolution_buffer_gaps()`, `plot_design_a_gap_by_buffer()` | Station-set tables → `station_sets/` maps, figures and comparison table |
| — | `../../tables_images/specification_sensitivity/figure_support_variance.R` | Support size and variance | `plot_support_variance()` | Panel and paired differences → `review/support_variance_*` |

No recipe reads command-line options. The robustness variants, their cities and the
variants with figures are declared in `config/analysis_settings.R`
(`resolution_specifications`, `resolution_cities`, `resolution_figure_specifications`).
Each step runs with `Rscript` in the order of the table above: steps 1 and 2 for every
declared variant, then their figures; the grid (3, 4); the panel (6, 7, 8); and the station
sets (9, 10, 11). One declared variant runs alone with
`Rscript scripts/run_targets.R resolution_<id>`. Step 0, step 5 and the support-variance
figure also run directly; see `doc/HOW_TO_RUN.md`. Undeclared values run with
`tools/explore/run_resolution_sensitivity.R`, which writes only to `data/exploration/`.

When the paper adopts this analysis: prepare reads the live manuscript products instead of
refusing input drift; `config/targets/specification_sensitivity.R` joins `_targets.R`
(`_targets_specification.R` and the exclusion in `tests/check-targets-contracts.R` go);
and `scripts/run_pipeline.R` builds it. The folders already sit at the main level.

## Functions

`src/general_utilities/process_data/specification_sensitivity/`, loaded by
`src/general_utilities/config_utils_resolution.R`:

| File | Contents |
|---|---|
| `resolution_sensitivity.R` | Shared primitives: support aggregation, group estimates, bootstrap, classification, matrix diagnostics |
| `resolution_specification.R` | The validator of a declared A/B/C variant: its folders and file prefix |
| `resolution_workflow.R` | A/B/C robustness workflow (frozen inputs, B rebuild, contrasts, checks, combined tables) |
| `resolution_review.R` | Review summaries, including the buffer comparison and its plot data |
| `design_a.R` | Design A sample rule, Design A on a supplied sample, fixed-sample decomposition |
| `idw_grid.R` | Station-weight descriptors and manuscript anchors of the IDW grid |
| `specification_panel.R` | Panel assembly, baselines, variance decomposition and descriptive summaries |
| `station_sets.R` | Station reporting (hours, months), the station-set rule and the restricted panel |

Plot and LaTeX table functions are in `src/general_utilities/tables_images/specification_sensitivity/`
(`resolution_workflow.R`, `resolution_review.R`, `design_a_grid.R`, `specification_tables.R`,
`station_sets.R`).

## Outputs

| Folder | Contents |
|---|---|
| `results/tables/specification_sensitivity/design_a/` | `design_a_grid_*.csv`: samples, support sizes, station weights, contrasts, profiles, decomposition, cohort levels, threshold ties, single-station checks, checks |
| `results/tables/specification_sensitivity/robustness_designs/` | `resolution_multicity_[<grouping>_][20km_]*.csv` (A/B/C at 3 and 20 km) |
| `results/tables/specification_sensitivity/review/` | `resolution_review_*.csv` (coauthor review, including the Design A buffer samples and decomposition); `stations_by_pollutant_sets_2023.csv` and `station_reporting_2023.csv` (stations by pollutant, hours and months, four cities); `support_variance_*.csv` |
| `results/tables/specification_sensitivity/panel/` | `specification_panel.csv`, profiles, parity and regression anchors, checks, variance decomposition, `specification_descriptives_*.{csv,tex}` |
| `results/tables/specification_sensitivity/station_sets/` | `station_sets_*.csv`: samples, station weights, contrasts, profiles, decompositions against the default stations and against 3 km, checks, comparison |
| `results/figures/specification_sensitivity/<role>/` | Figures of the same roles |
| `data/processed/resolution_sensitivity/` | Parquet checkpoints: per-run city folders, `idw_grid/`, `design_a_grid/`, `specification_panel/`, `station_sets/`; `_frozen_*` archives |
