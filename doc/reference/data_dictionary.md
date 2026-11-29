# Data dictionary — processed layer

The canonical census, monitoring and derived datasets use the column names below. The
names are identical across the four cities; they differ between the *individual* (micro) and
*collapsed* (geo) file only where the underlying **concept** differs.

The provider's own column names are not carried alongside as duplicate columns. They are recorded
here, and in each city's `cfg$schema` (`src/city_specific/<city>.R`), which is the mapping the
processing scripts actually apply. Provider columns that survive into the output but are not part
of the canonical schema carry a `raw_` prefix, so the boundary is visible in the file itself.

Contents: [1. Census micro](#1-census-micro) · [2. Census geo](#2-census-geo) ·
[3. Stations & panels](#3-stations-and-panels) · [4. Native → canonical](#4-native--canonical-by-city) ·
[5. Identifiers](#5-identifier-provenance) · [6. Deleted duplicates](#6-duplicate-columns-deleted) ·
[7. Known gaps](#7-known-gaps)

---

## 1. Census micro

One row per person. Path: `data/interim/census/<city_id>/census_*_individual*.parquet`.

| Column | Type | Definition |
|---|---|---|
| `geo_id` | character | Code of the geographic unit of analysis. Character always, so leading zeros survive a CSV round trip. |
| `geo_level` | character | What kind of unit `geo_id` is: `manzana_censal`, `municipio`, `zona_censal`, `comuna`, `area_ponderacao`. |
| `person_weight` | double | Census expansion factor for this person. `1` where the census ships no factor (Bogotá 2018, Santiago 2017, Santiago 2024) — those are full enumerations, not samples. |
| `educ_years` | double | Completed years of schooling, harmonised by completed level: 12 secondary, 17 bachelor's, 19 master's or specialization, 23 doctorate (§7). |
| `income` | double | Monthly income, winsorised. `NA` where the census does not collect it (Bogotá, Santiago). |
| `income_raw` | double | Income as the census shipped it, before winsorising. |
| `adult` | double | 1 if the person is in the adult population used by every aggregation. |
| `women`, `employed`, `indigena`, `hh_head`, `hh_head_women` | double | Indicator variables, 0/1. |
| `no_education`, `high_school_incomplete`, `high_school_complete`, `college_incomplete`, `college_complete`, `graduate_educ` | double | 0/1 indicators of the six education levels, derived from `educ_years` by `assign_education_levels()`; `NA` where `educ_years` is missing. |
| `edu_level` | integer | The education level, 1 None (0 years), 2 Below secondary (under 12), 3 Secondary (12), 4 Some tertiary (13–16), 5 Bachelor's (17), 6 Graduate (18 or more); `NA` where `educ_years` is missing. The paper's five groups and the other groupings map it (`education_group5_of_level` in `config/analysis_settings.R`). |
| `comuna_id` | character | **Santiago 2017 only.** The commune — a *coarser* unit than `geo_id` (which is the zona censal). Named distinctly so it cannot be mistaken for the analysis unit. |
| `raw_*` | varies | Provider-native columns kept for auditability. Each is an input to a derived column above, so the derivation is checkable. |

The IDW stage's `*_indiv_groups.parquet` files carry every column above for the adults
(25+), in census order, and add no group. The exposure recipes map `edu_level` to the
paper's groupings and rank income with `assign_socio_group()`: `income_quintile` in Mexico
City, `income_decile` in São Paulo. The legacy validation and the specification exercise
cut the schooling quintile `edu_quintile` the same way: weighted quintiles of `educ_years`,
tied values split by geographic code, then census order. Until 29 November 2026 the IDW
stage wrote that quintile itself, a second copy of the adults with the income groups, and
a unit-level file (`*_geo_idw_exposure.parquet`) that no analysis read.

## 2. Census geo

One row per geographic unit. Path: `data/interim/census/<city_id>/*collapse*.parquet`.

| Column | Type | Definition |
|---|---|---|
| `geo_id`, `geo_level` | | as above |
| `pop_total` | double | Σ `person_weight` over adults in the unit. **This is the population weight every downstream stage uses.** |
| `pop_educ_known` | double | Σ `person_weight` over adults who *reported* education. The denominator of every education statistic. `pop_total − pop_educ_known` is the non-responding population. |
| `n_records` | integer | Count of census records behind the unit. Equals `pop_total` wherever `person_weight ≡ 1`. |
| `education_mean` | double | Population-weighted mean `educ_years` among adults **reporting education**: `Σ(educ_years · person_weight) / pop_educ_known`. `NaN` where nobody reported. |
| `income_mean` | double | Population-weighted mean income among adults reporting income. |
| `count_no_ed`, `count_hs_inc`, `count_hs_com`, `count_col_inc`, `count_col_com`, `count_grad`, `count_employed`, `count_women`, … | double | Population-weighted counts: `Σ(indicator · person_weight)`. |
| `share_no_ed_pop`, `share_hs_inc_pop`, `share_hs_com_pop`, `share_col_inc_pop`, `share_col_com_pop`, `share_grad_pop` | double | `count_* / pop_educ_known`. The six sum to 1. |
| `share_employed_pop`, `share_women_pop`, `share_indigena_pop`, … | double | `count_* / pop_total` — these are not conditional on reporting education. |

`n_records` and `pop_total` are separate columns because they answer different questions: how many
records support this cell, versus how many people it represents. Before this schema they were both
called `n`/`weight` and were identical in three cities but not the fourth.

## 3. Stations and panels

| Column | Type | Definition |
|---|---|---|
| `station_id` | character | Normalised station identifier; the join key between panels, distance matrices and station geometry. |
| `station_name` | character | Human-readable station label as the provider publishes it. |
| `datetime` | timestamp | Observation timestamp. |
| `pm10`, `pm25`, `ozone`, `no2`, `co`, `so2` | double | Hourly concentrations, µg/m³ (CO in mg/m³). |
| `geo_id`, `station_id`, `distance_km` | | Distance-matrix schema, unchanged — it was already canonical. |

## 4. Native → canonical, by city

The authoritative copy of each mapping is `cfg$schema` in the city module. Reproduced here so the
dictionary stands alone.

### Bogotá 2018 — `geo_level = "manzana_censal"`

| Native | Canonical | File | Note |
|---|---|---|---|
| `GEO_ID` | `geo_id` | both | DANE MGN área/manzana censal code, 22 chars |
| `fe` | `person_weight` | micro | injected as `1`; the 2018 CNPV is a full enumeration |
| `escolaridad` | `educ_years` | micro | completed years from `P_NIVEL_ANOSR` and `PA_ASISTENCIA` (§7) |
| `weight` | `pop_total` | geo | |
| `n` | *dropped* | geo | was identical to `weight` |
| `COD_DANE_ANM`, `MUNI_CODE`, `COD_ENCUESTAS`, `P_SEXO`, `P_EDADR`, `P_NIVEL_ANOSR`, `PA_ASISTENCIA`, `P_TRABAJO`, `raw_group` | `raw_*` | micro | DANE source variables |

### CDMX 2020 — `geo_level = "municipio"`

| Native | Canonical | File | Note |
|---|---|---|---|
| `CVE_MUN` | `geo_id` | both | INEGI key, 2-digit state + 3-digit municipality; **stored as double today**, becomes zero-padded character |
| `FACTOR` | `person_weight` | micro | INEGI expansion factor; a real sample weight |
| `escolaridad` | `educ_years` | micro | completed years from `NIVACAD`, `ESCOLARI` and `ESCOACUM` (§7) |
| `NIVACAD`, `ESCOLARI`, `ESCOACUM` | `raw_*` | micro | INEGI level, last grade approved and accumulated years |
| `ingtrmen` | `income_raw` | micro & geo | |
| `weight` | `pop_total` | geo | |
| `n` | *dropped* | geo | identical to `weight` |

### Santiago 2017 — `geo_level = "zona_censal"`

| Native | Canonical | File | Note |
|---|---|---|---|
| `zona_id` | `geo_id` | both | `geocodigo`: CUT(5) + distrito(2) + área(1) + zona(3) |
| `comuna` | `comuna_id` | micro | **coarser than `geo_id`** — joining on it would silently aggregate to commune level |
| `fe` | `person_weight` | micro | injected as `1` |
| `educ_years` | `educ_years` | micro | unchanged |
| `escolaridad` | `raw_escolaridad` | micro | the raw census code — **differs from `educ_years` for 24,967 records**, so both are kept |
| `p07`, `p08`, `p09`, `p14`, `p15`, `p15a`, `p16`, `p17`, `hogar_ref_id` | `raw_*` | micro | `p14` course, `p15` level, `p15a` level completed |
| `weight` | `pop_total` | geo | |
| `n` | `n_records` | geo | the one city where `n` was a genuine `dplyr::n()` count |

### Santiago 2024 — `geo_level = "comuna"`

| Native | Canonical | File | Note |
|---|---|---|---|
| `comuna` | `geo_id` | micro | the analysis unit at this vintage |
| `CUT` | `geo_id` | geo | Código Único Territorial — the same unit as `comuna`, renamed at `santiago.R:2528`. **Unifying these removes the only case that forced `run_idw_city()` to take two id parameters.** |
| `fe` | `person_weight` | micro | injected as `1` |
| `educ_years` | `educ_years` | micro | completed years from `escolaridad` and `cine11` (§7) |
| `escolaridad`, `cine11` | `raw_*` | micro | INE years of schooling and ISCED 2011 attainment |
| `parentesco`, `sexo`, `sit_fuerza_trabajo`, `p28_autoid_pueblo`, `edad_num` | `raw_*` | micro | |
| `weight` | `pop_total` | geo | |
| `n` | *dropped* | geo | identical to `weight` |

### São Paulo 2010 — `geo_level = "area_ponderacao"`

| Native | Canonical | File | Note |
|---|---|---|---|
| `code_weighting` | `geo_id` | both | IBGE Área de Ponderação, from census `V0011`; 13 digits, kept character |
| `weight` | `person_weight` (micro) / `pop_total` (geo) | | the one city where the same native name plays both roles |
| `years_schooling` | `educ_years` | micro | |
| `V6525` | `income_raw` | micro | |
| `V0010`, `V1004`, `V0601`, `V0606`, `V0633`, `V0634`, `V0648`, `V6036`, `V6400` | `raw_*` | micro | IBGE source variables |
| `n`, `total_adult_pop` | *dropped* | geo | both identical to `weight` |

## 5. Identifier provenance

| City | Native | What it is |
|---|---|---|
| Bogotá | `GEO_ID` | DANE *Marco Geoestadístico Nacional* área/manzana censal code, 22 characters, hierarchical. Rural sectors appear zero-filled in the census (`1100130070600000000000`) and un-filled spatially (`11001300706`) — reconciled by `reconcile_geo_ids()`. |
| CDMX | `CVE_MUN` | INEGI municipality/alcaldía key. Spatial layers ship the padded string `"09002"`; the census ships the number `9002`. Reconciled by `canonical_geo_id(width = 5)`. |
| Santiago | `zona_id` | Chilean *zona censal*: CUT(5) + distrito(2) + área(1) + zona(3). |
| Santiago | `CUT` / `comuna` | *Código Único Territorial*, the 5-digit commune. The first five characters of `zona_id`. |
| São Paulo | `code_weighting` | IBGE *Área de Ponderação*, the smallest unit at which the 2010 census sample is representative. |

Canonical column names are uniform by design, which is what makes a file ambiguous once it is
separated from the script that wrote it. Each processed census Parquet therefore states its own
provenance in the file's key-value metadata, written by `write_canonical_parquet()`:

| Key | Example | Meaning |
|---|---|---|
| `city_id` | `sao_paulo_2010` | City and vintage; matches the output folder |
| `census_year` | `2010` | Census the table is built from |
| `geo_level` | `area_ponderacao` | Analysis unit, same value as the `geo_level` column |
| `geo_id_source` | `code_weighting` | The native column `geo_id` was renamed from |
| `table_level` | `micro` / `geo` | One row per person, or per geographic unit |

Read it without loading the data:

```r
arrow::read_parquet(path, as_data_frame = FALSE)$metadata
```

Reading the file as a data frame is unaffected. `tests/testthat/test-canonical-schema.R` asserts
both the columns and these five keys on every processed census file, so this table is an enforced
claim rather than a description. It skips — with a message naming the script to run — when the
census on disk has not been regenerated since the schema changed.

## 6. Duplicate columns deleted

Twenty-four columns in the collapsed files held values identical to another column in the same
file. They were verified identical with `all.equal()` on the current data, not inferred from
source, and the canonical schema keeps one name per group:

| File | Identical groups | Deleted |
|---|---|---|
| `bogota_2018` collapsed | `weight == n`; `education_mean == escolaridad == escolaridad_avg`; `share_grad_pop == share_graduate_educ_pop`; `share_employed_pop == share_employed` | 5 |
| `cdmx_extended_2020` collapsed | `weight == n`; `education_mean == escolaridad`; `income_mean == income`; `share_grad_pop == share_grad_educ_pop` | 4 |
| `santiago_2017` collapsed | `n == weight`; `education_mean == avg_escolaridad` | 2 |
| `santiago_2024` collapsed | `weight == n`; `education_mean == educ_years == avg_escolaridad`; `share_grad_pop == share_grad_educ_pop` | 4 |
| `sao_paulo_2010` collapsed | `weight == n == total_adult_pop`; `education_mean == years_schooling == avg_escolaridad`; `income_mean == income`; `share_employed_pop == share_employed`; `share_women_pop == share_female`; `share_black_pop == share_black` | 8 |
| `santiago_2024` micro | `escolaridad == educ_years` (until 26 November 2026; now `raw_escolaridad`, which differs from the completed-level `educ_years`) | 1 |

A twin column carries no checkable information — there is nothing to verify, only an invariant
nobody enforces. That is different from a `raw_*` column, which differs from its derived
counterpart by a *transformation* a referee can check. Twins are deleted; `raw_*` is kept.

## 7. Known gaps

### Education non-response is under 3% in every city

Every education statistic is conditional on reporting (§2), following `old_appendix.tex:154`:
values such as *"No informa"* **"are excluded from the harmonized variable."** How much population
that excludes varies across the cities, which matters when comparing `education_mean` between them:

| City | Adults with no education recorded |
|---|---:|
| Bogotá | 2.07% |
| Santiago 2024 | 0.87% |
| CDMX | 0.37% |
| São Paulo | 0.00% |
| Santiago 2017 | 0.00% |

Our first results showed São Paulo at 15.39% of adult records (15.8% weighted). That gap was
not non-response but the census skip pattern: IBGE asks the highest course (`V0633`) only of
former students, so adults who never attended school (4.8% of adults, weighted) and adults still
in school (11.0%) had no value. `sp_process_census_2010()` now reads attendance (`V0628`) and the
current course (`V0629`, with `V0631` and `V0632`) for adults 25+; see its `@details`. The
never-schooled are the least educated adults, so the earlier São Paulo education results
excluded the bottom of the distribution.

Where a unit has no reporting adult at all, `education_mean` is `NaN` — 51 Bogotá units, 423 people,
0.0074% of the metro population. `assign_socio_group()` filters `!is.na(var)`, so those units are
left out of the education grouping rather than being counted as least-educated.

How this denominator came to be settled, what it changed in each city, and how the legacy code
handles the same question are in
[`audits/census_processing/education_mean_weight_shadowing.md`](../audits/census_processing/education_mean_weight_shadowing.md).

### Education levels by completed schooling

Since 26 November 2026 every census codes its education variables into completed years under
the paper's rule: "12 years of education to high school completion, 17 years to a Bachelor's
degree, 19 years to a Master's degree, and 23 years to a PhD degree." One function,
`assign_education_levels()` (`src/general_utilities/process/education_levels.R`), then cuts the
years into the six levels with the same cut points for every city: 0; under 12; 12; 13–16; 17;
18 or more. The census files carry `edu_level` and the six bands, so every later stage reads
them. Codes were checked against the codebooks: DANE CNPV 2018 (catalog 643), INEGI Censo 2020
cuestionario ampliado (catalog 632), INE 2017 (the `variables_codificacion` table of the census
database) and IBGE 2010 (Anexo 17.6). The full crosswalks are in
`doc/paper/appendix_education_tables.tex`.

| City | Source | Rule |
|---|---|---|
| Bogotá 2018 | `P_NIVEL_ANOSR` (level reached, no grade), `PA_ASISTENCIA` | ninguno or preescolar 0; básica primaria 5; básica secundaria 9; media 12; normalista 13; técnica or tecnológica 14; universitario 17; posgrado 19. An adult still attending (`PA_ASISTENCIA` 1) is one step below: media 11, técnica 13, universitario 14, posgrado 17 |
| Mexico City 2020 | `NIVACAD`, `ESCOLARI`, `ESCOACUM` | `ESCOACUM` up to secundaria; preparatoria and technical or normal studies after secundaria capped at 12; technical studies after preparatoria 12 + grade; licenciatura and normal de licenciatura 12 + grade for 1–3 grades, 17 from 4; especialidad 19; maestría 17 after one grade, 19 from two; doctorado 19 for 1–3 grades, 23 from 4 |
| Santiago 2017 | `escolaridad`, `p15`, `p15a` | INE years up to técnico superior; profesional 17 when completed, else INE years up to 16; magíster 19 or 17; doctorado 23 or 19; a missing `p15a` counts as not completed |
| Santiago 2024 | `escolaridad`, `cine11` | completed bachelor's, master's and doctorate (`cine11` 9, 10, 11) 17, 19, 23; other INE years capped at 16 |
| São Paulo 2010 | `V0628`, `V0629`, `V0631`–`V0634` | unchanged (see the São Paulo paragraph below) |

Attendance sets the level only in Bogotá, whose file records neither a grade nor
completion; São Paulo reads it to find the course of current students, whom `V0633` skips.
Mexico City counts approved grades and Santiago records completion (`p15a` in 2017,
`cine11` in 2024), so their attendance questions (`ASISTEN`, `p13`, `p33_edu_asiste`) add
nothing, and none says which level a person attends.

What changed, as shares of adults 25+ who report schooling, weighted, whole metro area,
simulated from the sources on 26 November 2026 (the rebuilt census files replace them):

| Level | CDMX before | CDMX after | Santiago 2017 before | Santiago 2017 after |
|---|---|---|---|---|
| None | 3.2% | 3.2% | 1.8% | 1.8% |
| Below secondary | 47.8% | 47.8% | 30.9% | 30.9% |
| Secondary | 20.8% | 21.0% | 30.4% | 30.3% |
| Some tertiary | 18.5% | 7.3% | 18.3% | 14.5% |
| Bachelor's | 6.8% | 17.3% | 15.1% | 19.2% |
| Graduate | 3.0% | 3.4% | 3.5% | 3.3% |

In Mexico City four approved grades of licenciatura were 16 (Some tertiary) and only five or more
reached 17; especialidad was 17; one grade of maestría was 18; and a later rule overwrote the cap
at 12 for technical and normal studies after secundaria (4–5 grades were 13, against
`tab1_mexico`). In Santiago INE's `escolaridad` caps profesional at 17 years, so a completed
four-year degree was 16 and an unfinished degree of five years was 17; no first degree reached
18–19 in 2017. In Bogotá the levels do not move except for current students (149,000 adults in
Bogotá D.C. at universitario still attend); media moves from 11 to 12 within the Secondary level.
Unfinished postgraduate studies now follow São Paulo in every city: an unfinished master's or
specialization is a bachelor's (17), an unfinished doctorate a master's (19).

Until August 2026 the Bogotá bands left 42.4% of adults in no category (5, 9, 13 and 14 years had
none); until November 2026 Bogotá's secondary band was 11–12 and every module wrote its own cut
points. Bogotá adults who left a level unfinished still count as completing it: the public file
has no grade.

**São Paulo.** IBGE asks the highest course (`V0633`) only of former students, so adults who never
attended school (4.8% of adults, weighted) and adults still in school (11.0%) had no value until
November 2026. `sp_process_census_2010()` reads attendance (`V0628`) and the current course
(`V0629`, with `V0631` and `V0632`) for adults 25+; see its `@details` and
`doc/paper/appendix_sao_paulo_education.tex`. Unfinished graduação, left or still attended, is
**14**: tertiary without a degree. A graduação student who already holds a degree
(`V0632 == "1"`, which IBGE's own level `V6400` counts as *superior completo*) is 17. With these
rules the six São Paulo levels held 10.2, 44.4, 23.0, 5.3, 14.2 and 3.0% of adults (weighted) on
19 November 2026, and every level agrees with `V6400` except the 0.67% that IBGE leaves
undetermined (médio students without a grade, coded below secondary). Tecnólogo degrees are
completed graduação (17); the census cannot separate them.

Some tertiary still means different attainment in each city: técnica, tecnológica and normalista
in Bogotá; technical studies after preparatoria and unfinished licenciatura in CDMX; técnico
superior and unfinished profesional in Santiago; unfinished graduação in São Paulo.
- **The 2005 Bogotá vintages** (`bogota_basic_2005`, `bogota_extended_2005`) are validation-track
  inputs whose structure deliberately mirrors the legacy pipeline. They are **not** converted to
  this schema.
- **Income exists only for CDMX and São Paulo.** Bogotá's and Santiago's censuses do not collect it.

During a recorded verification, canonical Parquet metadata additionally includes `verification_run` and `code_revision` when supplied by the run environment. Existing city/year/geography metadata is retained. Run-level SHA-256 inventories connect files to the recorded code and input versions; an unstamped historical file is not a verified baseline.

## 8. Observed station city-hours

`data/processed/station_hourly/<city>_pm25_<year>.parquet` contains one row per hour,
including hours when no station reports finite PM2.5. Each available station has equal
weight. Duplicate station/timestamp records are rejected rather than silently overweighted.
The source is the current cleaned observed metropolitan partition, with no imputation.

| Column | Definition |
|---|---|
| `datetime` | Complete calendar in the existing UTC-labelled stored convention; no new source-time conversion. |
| `Date`, `Hour` | UTC-labelled calendar date and integer hour from `datetime`. |
| `pm25_stations` | Mean of finite observed station readings at that timestamp; NA if none report. |
| `n_reporting` | Number of stations contributing to the mean; zero for missing city-hours. |

Station availability can change across hours. Missing hours break episodes. The appendix
retains the comparison PM2.5 >= 50 for IT2 (75 for optional IT1), including equality.
These hourly comparisons do not themselves implement WHO's daily averaging prescription.
Santiago 2017 and São Paulo 2010 census vintages remain approved analytical inputs.

## 9. Observed particulate quality fields

The cleaner writes five columns per particulate pollutant. PM10 uses the same suffixes.
The original is the **standardized station-hour concentration**, after source aggregation;
it is not an unmodified individual source record. A shared `station_original` column keeps
each row's original station label; each input year's SHA-256 identity is recorded once in
`_audit/input_partitions.csv`, not on the rows.

| Column | Type | Meaning |
|---|---|---|
| `pm25_original` | Numeric | Standardized input before screening and statistical cleaning; preserved even when withheld. |
| `pm25_source_validation` | Character | Acquisition evidence: `validated`, `raw_unvalidated`, `mixed`, or `unknown`; independent of project cleaning. |
| `pm25_screen_reason` | Integer category, 0–3 | Result of uniform concentration screening, defined below. |
| `pm25_outlier_reason` | Integer category, 0–4 or missing | Statistical result; missing means the reading was unavailable or screened out before this procedure. |
| `pm25` | Numeric | Final observed analytical concentration, or missing when unavailable or removed. |

The approved defaults are 2,000 µg/m³ for PM2.5 and 6,000 µg/m³ for PM10. Equality and
zero pass. The main analysis uses no individual retain/exclude overrides. Codes describe
categories, not confidence scores or confirmations of measurement error.

| Screening code | Label | Meaning |
|---|---|---|
| 0 | `within_bounds` | Finite, nonnegative input at or below the bound; enters statistical cleaning. |
| 1 | `above_upper_bound` | Finite input strictly above the bound; original preserved, analytical concentration missing. |
| 2 | `negative_value` | Finite input below zero; original preserved, analytical concentration missing. |
| 3 | `missing_or_nonfinite` | NA, NaN or infinite input, or a balanced hour with no supplied reading; analytical concentration missing. |

| Statistical code | Meaning |
|---|---|
| Missing | Not assessed: screening code 1, 2 or 3. |
| 0 | Assessed and retained; includes observations not above the station-month p99. |
| 1 | Above p99; no temporal benchmark and no feasible spatial rescue. |
| 2 | Above p99; failed temporal comparison and no feasible spatial rescue. |
| 3 | Above p99; failed temporal and spatial comparisons. |
| 4 | Above p99; no temporal benchmark and failed spatial comparison. |

The [worked outlier example](outlier_cleaning.md) shows how each code arises.
Screening code 0 alone does not mean the reading survived statistical cleaning. In the
**observed** dataset, a finite final concentration provides that conclusion, so no extra
usability flag is stored. Source validation describes the archived acquisition route;
CDMX sources do not provide an individual validation flag for every reading. In-bounds
or statistically retained observations are not thereby agency validated. Other cities
receive `unknown` unless their inputs contain documented pollutant-specific status.

In the **imputed robustness** dataset, the same final pollutant column may instead contain
an OLS prediction. The existing `pm25_imputed_from = "OLS_imputed"` identifies it;
missing `pm25_imputed_from` means no prediction was inserted. Original values, source
validation and both reasons still describe the observed input. Observed usability can be
derived from `pm25_screen_reason == 0` and `pm25_outlier_reason == 0`, treating a missing
reason as FALSE. Predictions do not become agency-validated readings.

The cleaner preserves detailed metadata under each cleaned dataset's `_audit/` directory.
Arrow ignores this directory when opening the analytical dataset; open the sidecars
explicitly to inspect them. The file target owns the entire directory, including sidecars.

| Audit table | Contents and join keys |
|---|---|
| `_audit/input_partitions.csv` | `year`, `input_id`; one identity per input year, joined by `year`. Identities hash all input files in that year and are independent of absolute location. They hash file bytes, which change when DuckDB writes rows in another order, so verification does not compare them between runs. |
| `_audit/station_month_diagnostics.parquet` | One row per `station`, `year`, `month`, `pollutant`, with counts of missing/zero temporal and spatial SD for above-p99 observations. |
| `_audit/source_contributions/year=YYYY/data.parquet` | Where source IDs are supplied (currently CDMX), actual contributing `source_ids` and source validation for each station-hour/pollutant, including retained readings. Join by `station`, `datetime`, `year`, `pollutant`; original labels are also retained. |

CDMX source IDs join to the interim source manifest and coverage reports; the screening
records (`<city>_screening_records.csv`) translate them into `source_files`, the paths of
the downloaded files behind each withheld reading. Empty links mean
no identified contribution; they do not imply validation. Negative raw contributions
already removed upstream appear as missing standardized inputs, so their losses must also
be read from source diagnostics and preserved downloads. The old repeated diagnostic
columns, duplicate statistical flag and QA state/eligibility/use fields are removed from
newly generated cleaned panels. Existing historical evidence retains its original schema.

See [particulate screening](particulate_quality.md) for the rationale, parameters and
remaining source-quality limitations.
