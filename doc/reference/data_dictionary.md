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
| `educ_years` | double | Completed years of schooling, harmonised to a common scale across cities. |
| `income` | double | Monthly income, winsorised. `NA` where the census does not collect it (Bogotá, Santiago). |
| `income_raw` | double | Income as the census shipped it, before winsorising. |
| `adult` | double | 1 if the person is in the adult population used by every aggregation. |
| `women`, `employed`, `indigena`, `hh_head`, `hh_head_women` | double | Indicator variables, 0/1. |
| `no_education`, `high_school_incomplete`, `high_school_complete`, `college_incomplete`, `college_complete`, `graduate_educ` | double | Education-category indicators derived from `educ_years`. |
| `comuna_id` | character | **Santiago 2017 only.** The commune — a *coarser* unit than `geo_id` (which is the zona censal). Named distinctly so it cannot be mistaken for the analysis unit. |
| `raw_*` | varies | Provider-native columns kept for auditability. Each is an input to a derived column above, so the derivation is checkable. |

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
| `escolaridad` | `educ_years` | micro | already years, not a raw code |
| `weight` | `pop_total` | geo | |
| `n` | *dropped* | geo | was identical to `weight` |
| `COD_DANE_ANM`, `MUNI_CODE`, `COD_ENCUESTAS`, `P_SEXO`, `P_EDADR`, `P_NIVEL_ANOSR`, `P_TRABAJO`, `raw_group` | `raw_*` | micro | DANE source variables |

### CDMX 2020 — `geo_level = "municipio"`

| Native | Canonical | File | Note |
|---|---|---|---|
| `CVE_MUN` | `geo_id` | both | INEGI key, 2-digit state + 3-digit municipality; **stored as double today**, becomes zero-padded character |
| `FACTOR` | `person_weight` | micro | INEGI expansion factor; a real sample weight |
| `escolaridad` | `educ_years` | micro | |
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
| `p07`, `p08`, `p09`, `p14`, `p15`, `p16`, `p17`, `hogar_ref_id` | `raw_*` | micro | |
| `weight` | `pop_total` | geo | |
| `n` | `n_records` | geo | the one city where `n` was a genuine `dplyr::n()` count |

### Santiago 2024 — `geo_level = "comuna"`

| Native | Canonical | File | Note |
|---|---|---|---|
| `comuna` | `geo_id` | micro | the analysis unit at this vintage |
| `CUT` | `geo_id` | geo | Código Único Territorial — the same unit as `comuna`, renamed at `santiago.R:2528`. **Unifying these removes the only case that forced `run_idw_city()` to take two id parameters.** |
| `fe` | `person_weight` | micro | injected as `1` |
| `educ_years` | `educ_years` | micro | |
| `escolaridad` | *dropped* | micro | verified identical to `educ_years` |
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
| `santiago_2024` micro | `escolaridad == educ_years` | 1 |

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

### The education-category indicators do not partition the population

The `count_*` / `share_*` education columns are, as of this writing, **written by the four city
modules and read by nothing else in the repo.**

The harmonised `educ_years` scale is anchored at 12 = secondary complete, 17 = bachelor's complete,
19 = master's complete, 23 = doctorate (`doc/paper/old_appendix.tex:83-86`, stated identically for
all four cities). The indicator bands were written against a source that records the *last year
approved within a level*; they misfire on sources that record only *level + completed?*.

**Bogotá 2018 — fixed.** `map_education_2018()` (`bogota.R:3439-3453`) emits
{0, 5, 9, 11, 13, 14, 17, 19} from the recoded DANE variable `P_NIVEL_ANOSR`, but only four
indicators were built: `no_education` (= 0), `high_school_complete` (11:12), `college_complete`
(17), `graduate_educ` (≥ 18). Nothing covered 5, 9, 13 or 14, leaving **2,366,636 of 5,575,652
adults (42.4%) in no category** and the four `share_*` columns summing to 0.576:

| `escolaridad` | DANE level | Adults | Share | Was | Now |
|---|---|---|---|---|---|
| 0 | Ninguno / Preescolar | 129,187 | 2.3% | `no_education` | `no_education` |
| 5 | Básica primaria | 1,052,612 | 18.9% | *none* | `high_school_incomplete` |
| 9 | Básica secundaria | 574,567 | 10.3% | *none* | `high_school_incomplete` |
| 11 | Media académica / técnica | 1,576,962 | 28.3% | `high_school_complete` | `high_school_complete` |
| 13 | Normalista | 26,064 | 0.5% | *none* | `college_incomplete` |
| 14 | Técnica profesional / Tecnológica | 713,393 | 12.8% | *none* | `college_incomplete` |
| 17 | Universitario | 1,050,158 | 18.8% | `college_complete` | `college_complete` |
| 19 | Especialización / maestría / doctorado | 452,709 | 8.1% | `graduate_educ` | `graduate_educ` |

`high_school_incomplete` (1–10) and `college_incomplete` (13–16) were added, together with the
matching `count_hs_inc` / `count_col_inc` and `share_hs_inc_pop` / `share_col_inc_pop`. Verified on
the current micro file: every one of the 5,575,652 adults now falls in exactly one band and the six
shares sum to 1. Note the `high_school_complete` band is `11:12` for Bogotá, not `12` alone —
*media académica* and *media técnica* both map to 11 in the 2018 recode. The 2005 Bogotá function
(`bogota.R:3184-3193`) already carried all six.

**São Paulo `college_incomplete` is populated.** The recode of
`doc/paper/old_appendix.tex:372-398` mapped *Superior de graduação incompleto*
(`V0633 == "11" & V0634 == "2"`) to **12**, crediting completed secondary, so the `[13, 16]`
band was unreachable and the "Some tertiary" education level was empty. The paper's groups are
now the six education levels (`education_level_bands` in `config/analysis_settings.R`), so
unfinished graduação, left or still attended, is coded **14**: tertiary without a degree, the
value Bogotá gives *técnica*. A graduação student who already holds a degree (`V0632 == "1"`, which
IBGE's own level `V6400` counts as *superior completo*) is coded 17. *Doutorado incompleto* still
maps to 19. With these rules the six São Paulo levels hold 10.2, 44.4, 23.0, 5.3, 14.2 and 3.0%
of adults (weighted), and every level agrees with `V6400` except the 0.67% that IBGE leaves
undetermined (médio students without a grade, coded below secondary).

The code additions beyond the appendix are the attendance branches of `sp_process_census_2010()`
and two blank-handling branches, `V0633 == "05" & is.na(V0634) ~ 2` and
`V0633 == "06" & is.na(V0634) ~ 4.5`; 4.5 is the only non-integer the scale produces.

Some tertiary still means different attainment in each city: técnica, tecnológica and normalista
in Bogotá; 13–16 years in CDMX and Santiago; unfinished graduação in São Paulo, where tecnólogo
degrees are completed graduação.

**CDMX and Santiago record years, not completion.** Their six levels are ranges of
`educ_years`, with the cut points every module uses. The recodes are in
`mexico_harmonize_census_data()` (`cdmx.R`: accumulated years `ESCOACUM`, overridden by the
level `NIVACAD` and grade `ESCOLARI` for technical, normal and postgraduate courses) and
`santiago_process_census_2017()` (`santiago.R`: `escolaridad`, overridden by `p14`/`p15` for
master's and doctorate). Shares of adults 25+ who report schooling, weighted, whole metro area,
from the interim micro files of 25 November 2026:

| Level | `educ_years` | CDMX 2020 | Santiago 2017 |
|---|---|---|---|
| None | 0 | 3.2% | 1.8% |
| Below secondary | 1–11 | 47.8% | 30.9% |
| Secondary | 12 | 20.8% | 30.4% |
| Some tertiary | 13–16 | 18.5% | 18.3% |
| Bachelor's | 17 | 6.8% | 15.1% |
| Graduate | ≥ 18 | 3.0% | 3.5% |

Adults without a schooling value: 50,173 in CDMX (0.4%) and 106,962 in Santiago (2.7%).

**Open: four approved years of profesional.** In the CDMX recode, 16 years is four approved
grades of profesional (table `tab1_mexico` of the data appendix); only five to eight grades
reach 17. Adults who completed a four-year licenciatura therefore fall in Some tertiary:
11.0% of reporting adults are at 16 years and 6.8% at 17. Santiago has 5.5% at 16 and 15.1%
at 17. Bogotá and São Paulo code a completed degree as 17 whatever its length. This shapes
the Bachelor's level and any reference group built on it; the coding is a scientific
decision not yet taken.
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
