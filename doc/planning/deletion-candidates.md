# Deletion candidates

## Bogotá reference check of the specification exercise — 30 November 2026

| Candidate | Current callers / consumers | Outputs and replacement | Consequence / disposition |
|---|---|---|---|
| `resolution_reference_anchor()` in `src/general_utilities/process_data/specification_sensitivity/resolution_workflow.R` | None (retired 30 November 2026; see the implementation record) | `bogota_2018/all_levels_reference_anchor`; no replacement, the archived Bogotá tables stay read-only | Remove with its line in the file's index. |

## Quintile plot functions after the education levels — 25 November 2026

The paper's education figures use `build_exposure_ci_figures()`,
`build_exposure_level_figures()` and `plot_exposure_raincloud()`. Three quintile plot
functions in `src/general_utilities/tables_images/exposure_figures.R` have no caller in `src/`,
`scripts/`, `config/` or `tests/` (checked 25 November 2026); only a provenance audit cites
them.

| Candidate | Current callers / consumers | Outputs and replacement | Consequence / disposition |
|---|---|---|---|
| `plot_exposure_by_quintile()` | None; cited in `doc/audits/legacy_provenance/removed_citations.md` | Mean exposure by quintile; replaced by the level figures | Remove with its entry in the file's index, or keep if a quintile figure returns. |
| `plot_exposure_by_quintile_with_ci()` | None; cited in the same audit | Gaps with intervals by quintile; replaced by `build_exposure_ci_figures()` | As above. |
| `plot_hours_above_target_by_quintile()` | None | Hours above the WHO targets by quintile; replaced by the level figures | As above. |

## Callerless branches after the recipe split — November 2026

In November 2026 the recipes stopped building products that nothing reads. The functions below keep the
branches that built them; the branches now have no caller in `scripts/` or the targets
graph. Remove a branch only with the tests that exercise it.

| Candidate | Current callers / consumers | Outputs and replacement | Consequence / disposition |
|---|---|---|---|
| `bogota_harmonize_census_2005_data(is_extended = FALSE)` in `src/city_specific/bogota.R` | None; the basic 2005 census is no longer processed | `census/bogota_basic_2005/`; nothing read it | Remove the basic branch if the basic 2005 census stays unused. |
| `bogota_prepare_metro_area(mgn_year = 2005, level = "mpio" or "manzana")` | `test-bogota-geography.R` only | 2005 municipalities and 2005 tracts; nothing read them | Keep while the test documents the 2005 reader; remove with the test otherwise. |
| `sao_paulo_prepare_metro_area(level = "setor_censitario")` and the tract download in `download_sao_paulo_data.R` | `test-geography-separation.R` only | `sao_paulo_metro_2010_census_tracts.gpkg`; nothing read it, the analysis uses weighting areas | Stop acquiring the tract archive and remove the branch if tracts stay unused. |
| `build_bogota_progression_specs()` and `compare_results_progression()` in `src/general_utilities/validation/progression.R` | None: no script, report or test calls them (found 10 November 2026) | The Bogotá Step 1–4 exposure progression; Step 2 now finds the 2005 matrix that `prepare_bogota_2005_inputs.R` writes. Steps 1–3 key the legacy mock panel's station names, which differ from the new matrices' spelling (`PUENTEARANDA` against `PUENTE ARANDA`), and Step 3 reads a legacy-stations 2018 matrix no recipe writes | Wire it into `compare_bogota.R` with `legacy_station_key()` on both sides, or remove it. Decide with the Step 0–4 report. |

## Station summary by pollutant — August 2026

| Candidate | Current callers / consumers | Outputs and replacement | Consequence / disposition |
|---|---|---|---|
| `summarize_stations_by_pollutant()` / `table_stations_by_pollutant()` | No execution callers found in current src/scripts search | Long city/year/pollutant summary and corresponding table; manuscript uses the distinct compact station-count route | Remove as a pair only if that optional long-form product is retired. No deletion now. |

## Before removing anything

The complete entry-point inventory is [remaining-work.md](remaining-work.md). A script's
absence from targets is not evidence for removal. Readiness and scientific repair issues
belong in that inventory; this file lists open removal proposals only. Resolved proposals
are in the [implementation record](implementation-record.md).
