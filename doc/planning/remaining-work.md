# Workflow inventory and remaining work

Updated 4 December 2026; individual execution records retain their original dates.
Every R entry point and Quarto report under scripts/ has
one row below. Targets declarations own manuscript dependencies; scripts remain
executable RStudio recipes. The inventory is descriptive, not another scheduler.

Readiness is separate from workflow: **maintained** means the entry point has execution
evidence and its current input/output contract has been reviewed; **unverified** means
that evidence remains incomplete; **blocked** identifies a known prerequisite or contract
issue. Each row states the evidence source. Maintained does not mean scientifically accepted
or fully reproduced.
Absence from targets is not evidence for deletion.

Since November 2026 the targets graph is the only manuscript runner; the Makefile is gone.
Complete isolated runs from the declared sources finished between 15 November and
4 December 2026; see [the implementation record](implementation-record.md). The reviewed
baseline installed on 4 December comes from revision `94bb08b` (`20261202T203757`,
confirmed by `20261204T143130`, 330 products); a fresh release baseline is cut after the
current cleanup wave lands.

Run commands from the project root, or execute the script sections in RStudio without
a targets cache. Preserve scientific settings and protected source inputs. See
[deletion candidates](deletion-candidates.md) for removal proposals and
[targets migration](targets-migration.md) for acceptance conditions.

## Updating a row after a run

Update the existing row rather than adding a second entry. Record who ran the script,
when the run was reported, whether it completed, and any observed output issues. Link a
saved log or comparison when available; record the R environment and input version when
known. Keep methodological questions and isolated reproduction in the next action.

**24 September 2026:** Marcos reports successful local execution of all four city-processing
scripts, distance matrices, outlier detection, IDW and observed exposure. Their rows now
record that evidence as maintained. The report covers the author-edited scripts before
this comment/layout polish; it does not provide a release log, input hashes or independent
scientific validation. Review explanations and analytical assumptions in a later inquiry.

Imputation, imputed exposure and imputation diagnostics have direct recipes and explicit
target commands. The small count table and station-ratio tables are inspectable summaries;
plots are computed before saving. Marcos's later run report below supplies local execution
evidence; independent full-year and downstream scientific validation remain pending.

**30 September 2026:** The four table recipes and `generate_exposure_plots.R` now read
saved summaries, retain named LaTeX/plot objects, and save them in Section III. Isolated
execution of the preserved implementation, revised recipes and target commands agrees
on 24 LaTeX tables and 54 exposure figures; each recipe also runs in a fresh R session.
Their inventory rows record this rendering evidence as maintained. Upstream estimation,
GUI readability review and full reproduction remain separate checks. See the
[rendering evidence](implementation-record.md#tables-and-exposure-figures--30-september-2026).

Marcos subsequently reviewed the rendering batch and added step comments. Those comments
were polished without changing executable expressions. The next completed recipe is
`compute_distance_band_descriptives.R`: four city summaries and their combined table are
now visible before saving. Isolated runs on the existing geography, distances and census
files match the preserved implementation's 342 rows and both downstream LaTeX panels.
The [distance-band evidence](implementation-record.md#distance-band-summaries--30-september-2026)
records the comparison and its limits. Marcos accepted this recipe's comment style.

`compute_descriptive_tables.R` now exposes all six summary families and saves them in
Section III. A fresh-session recipe and isolated targets execution match the preserved
implementation's intermediate tables, 41 saved files and 18 affected LaTeX tables on
existing inputs. All 200 input hashes are unchanged. See the
[descriptive evidence](implementation-record.md#descriptive-summaries--30-september-2026).
GUI review and scientific acceptance remain separate from these executed comparisons.

**30 September 2026 — author report:** Marcos reports rerunning every recipe revised so far
in `scripts/process_data/` and `scripts/tables_images/`. This includes the revised imputation,
imputed-exposure and diagnostic recipes. No run logs, input hashes or separate environment
record accompanied the report. It covers the preceding batches; it does not establish
execution of the station/figure revisions completed after that message, or resolve optional
workflow blockers.

The station-summary recipe and seven remaining manuscript figure recipes now use direct
scientific calls and separate saving. Isolated manual and targets runs match the preserved
implementation's four station tables and 105 figures on existing prepared inputs. See the
[station and figure evidence](implementation-record.md#station-summaries-and-manuscript-figures--30-september-2026).
Temporal preparation, optional/validation cleanup and operational cutover remain pending.

**29 September 2026:** Marcos approved starting imputation at the first finite cleaned
reading for each station, pollutant and year, continuing through year-end. Complete windows
skip fitting; observed readings remain available as predictors for other stations. Earlier
gaps, unsupported calendar levels and non-estimable predictions remain missing. Models with
no residual degrees of freedom are rejected. The shared function implements this policy
and returns `per_station` fitting summaries; existing production outputs need a deliberate
rerun and downstream scientific review. The separate timezone review remains deferred.

Verification: 528 synthetic checks passed using RStudio's R executable with `--vanilla`
and the restored project library; ordinary startup stalled at the renv sandbox lock.
Isolated December 2023 checks preserved finite observations in both cities. Cañada El Hato
and Casa Victorio PM10 skipped fitting; the other four reported Bogotá series were rejected
for zero residual degrees of freedom. The five reported São Paulo PM2.5 series filled
26, 53, 23, 20 and 20 gaps respectively (Capão Redondo, Carapicuíba, Interlagos, Santo Amaro,
Taboão da Serra). These are December-slice checks, not a full-year or downstream rerun.

## Completed-level education and five groups — open items, 26 November 2026

The censuses now code education by completed level, and the paper's groups are five
(levels 5 and 6 merged, Bachelor's or more as the reference), with a below-bachelor's
test in the tables, the six levels and the three groups as robustness checks, and the
raincloud exposure figures (evidence E16). The manuscript graph and the specification
exercise were rebuilt on 29 November–1 December. Open:

1. **New reviewed baseline.** The isolated runs of 1 and 2 December rebuilt, tested and
   exported without errors; their products differ from the 19 November baseline as the
   education update and the Bogotá hour-interval fix intend. Their run-to-run check led to
   the registry and raincloud changes of 2 December, so the candidate comes from a run of
   the revision that includes them, following the baseline steps of `doc/HOW_TO_RUN.md`.
2. **Specification and robustness documents.** `doc/guides/specification-sensitivity.md`
   was refreshed on 14 December 2026 from the 7 December 4-exponent run; still open:
   update the numbers quoted in `scripts/process_data/robustness/README.md` from the
   release baseline run.
3. **Santiago 2024 `cine11` codes** were read from the data, not from INE's dictionary,
   which was not reachable on 26 November; check them against the dictionary of the
   2024 person file.
4. **Bounds of the raincloud plot layers** (`plot_layers_*_exposure_density_plots`) and
   of the five-group regression rows are carried over from the six-level run; they held
   in the run-to-run check of 2 December, but their counts should be re-derived from the
   baseline candidate's files.
5. **Overleaf.** Paste `doc/paper/appendix_education_tables.tex` and
   `doc/paper/appendix_sao_paulo_education.tex`; change the eight 20 km
   `\includegraphics` paths of `paper_draft_part1.tex` to `distribution_20km_*`.
6. **Station-month robustness** (6, 9 and 12 months for the other results): designed in
   the plan of 26 November, to be built in a separate session.
7. **The IDW stage writes exposure and adults only** (29 November). The next run writes
   the adults without a quintile and no longer writes `*_geo_idw_exposure.parquet` or
   `*_income_indiv_groups.parquet`; the old files stay in `data/processed/idw_estimates/`
   and `idw_estimates_imputed/` until removed by hand.

## Education levels as the paper's groups — open items, 19 November 2026

Every education result now uses the six education levels (evidence E14), with the three
attainment groups as a 3 km robustness check, Tables A/B by education level and station
sets of 6, 9 and 12 months (evidence E15). The code was written on 12 November against an
older revision and its outputs were rerun there; it was moved onto the current code on
19 November, after the CDMX station-match and São Paulo text-code fixes, so none of its
saved outputs stands. Open:

1. **Review the rebuilt manuscript graph** with the new baseline (26 November item 1):
   the level shares, the Tables A/B rows, the below-bachelor's tests and the Mexico City
   PM2.5 captions.
2. **Scientific review of the São Paulo recode** (`sp_process_census_2010()` `@details`):
   current students coded like the same course left unfinished, unfinished graduação 14,
   adults only.
3. **Manuscript text and names.** The prose and the manuscript-facing file names
   (`table_means_education_quintiles.tex`, `plot_quintiles_*`,
   `missing_by_education_quintile_2023.tex`) still say quintiles; rename them together with
   the LaTeX. The density recipe became `figure_exposure_distributions.R` on 26 November.
4. **Mexico City PM2.5** had 6 clusters for 6 coefficients with six levels. With five
   groups it has 6 clusters for 5 coefficients: intervals exist but rest on 6 clusters;
   the six-level robustness check keeps the earlier case.

## Compact observed audit schema — 8 October 2026

Marcos accepted the three retained Primaria Revolución readings and approved five columns
per pollutant: original standardized input, source validation, screening reason,
statistical reason and final concentration. This replaces redundant QA states, gates,
statistical flags and observed-use booleans in newly generated cleaned panels. The four
screening codes and statistical codes are specified in the
[data dictionary](../reference/data_dictionary.md#9-observed-particulate-quality-fields).
Statistical reason is missing for unavailable or screened-out input. In imputed datasets,
the existing `*_imputed_from` field identifies OLS predictions, while these audit fields
continue to describe observed input.

Source contributions for every CDMX station-hour/pollutant, input partition identities,
and station-month SD diagnostics remain in file-backed `_audit/` tables owned by the
cleaned dataset target. The active decision-file dependency and optional per-reading
eligibility/review APIs are removed; the empty old CSV and dated evidence are historical.
Existing review-record target names and filenames are compatibility names for screened
records, not a manual disposition workflow. Bounds and statistical parameters are unchanged.

Schema verification compares newly generated four-city 2023 panels with the previous
2,000/6,000-bound candidate, checking concentrations, keys, missingness, original inputs,
source status, removal decisions, hourly summaries and episode data. The evidence is
recorded separately in `data/verification/particulate-schema-20261008/`; results there
are bounded implementation checks, not a complete manuscript reproduction. Production
panels need regeneration to adopt the new schema. All generated audit partitions must
be covered by a reviewed revision-matched baseline during full acceptance; the registry
includes CDMX source links for the currently available 2000–2023 partitions and the shared
diagnostic/input-identity tables. Add coverage when input years or source metadata expand.
Docker build and complete isolated execution remain separate from these host checks.

## Parameterized particulate screening and execution corrections

**6 October 2026 — initial implementation approved by Marcos.** A configurable quality
hold preceded statistical cleaning across all four cities, initially using 500/1,000 µg/m³.
**8 October 2026 — revised bounds approved:** 2,000/6,000 µg/m³ now apply uniformly before
statistical cleaning, with equality and zero eligible and no individual retain/exclude
decisions in the main analysis. Original values remain preserved. The earlier default
and its dated checks remain historical evidence. Implementation is separate from acceptance. Its
effects on analytical inputs and usable reporting-station counts require review apart from
the structural migration. See the [parameter and dataset contract](../reference/particulate_quality.md).

### Evidence and the recommended common policy

The local [CDMX source-to-clean audit](../audits/procedures/cdmx-source-quality/2026-10-06-source-to-clean.md)
traces the retained 79,999 µg/m³ PM2.5 observation to an explicit value in an unvalidated
SINAICA download. It is below its contaminated station-month p99 of 80,532.76, so the
current rule never screens it. Other extremes pass temporal or spatial checks whose
benchmarks also contain suspect values. Tightening the percentile alone would not
reliably address persistent errors or sparse, contaminated months.

The approved screening applies to **standardized hourly panels, after the existing source
aggregation and before statistical benchmarks**, including boundary-hour donors. Original
downloads and standardized values remain preserved. A statistical pass cannot override a
quality hold. Source selection, averaging, p99, SD tolerances, fallbacks and the source
clock remain unchanged. This does not screen every unaggregated contributing source record.

| Condition | Implemented action or explicit boundary |
|---|---|
| Negative or nonfinite concentration | Preserve the original record; represent it as missing in the analytical copy. Negative masking already precedes averaging. |
| Zero concentration | Keep the existing nonnegative-value rule. Current code accepts `>= 0`, not strictly positive values. Any detection-limit treatment requires a separate documented decision. |
| Agency-invalid flag, documented invalid sentinel, or documented monitor-range failure | Exclude the affected measurement or documented affected interval, with a reason and supporting evidence. Obtain instrument/range information rather than infer it from an air-quality index. |
| Hourly PM2.5 **> 2,000 µg/m³** or hourly PM10 **> 6,000 µg/m³** | Withhold uniformly before p99 and all reference moments, independently of source validation status. These configurable screening bounds are not physical maxima. |
| Repeated or quantized values, abrupt scale changes, prolonged flat segments, or same-hour PM2.5 > PM10 | Deferred for coauthor discussion; no corresponding exclusion rule is activated. |
| Individual exceptions or further suspicious-period exclusions | Not activated in the main analysis. The compact interface removes optional per-reading overrides; exceptions require a separately approved method. |

The selected bounds are supported by examples rather than a universal cap.
[SINAICA Manual 5](https://sinaica.inecc.gob.mx/archivo/guias/5%20-%20Protocolo%20de%20Manejo%20de%20Datos%20de%20la%20Calidad%20del%20Aire.pdf),
§3.2.1.1 and Cuadro 3 (printed p. 17), lists **both 0–500 and 0–1,000 µg/m³ for each
particulate pollutant**, with local operating limits potentially differing. It does not
assign one range to PM2.5 and the other to PM10. They are not the revised exclusion bounds.
The [current BAM-1020 datasheet](https://metone.com/wp-content/uploads/2026/03/MetOne-BAM-1020-Datasheet-v2.2-20260319-1.pdf)
reports a measurement range extending to 10,000 µg/m³; the
[older manual](https://metone.com/wp-content/uploads/2019/05/BAM-1020-9800-Manual-Rev-W.pdf)
(§§6.2, 6.11.2) distinguishes configured analog ranges and extended reporting. No source
confirms those instruments, channels or settings at CALPULALPAN in 2023. Instrument-specific
specifications remain unresolved. The
[EPA's 2021 data-validation guidance](https://www.epa.gov/system/files/documents/2021-10/data-validation-guidance-document-final-august-2021.pdf)
(§3.2, printed pp. 42–44) describes automated flags followed by review of supporting
records. The [INECC 2013 national report](https://sinaica.inecc.gob.mx/archivo/informes/Informe2013.pdf)
(§3.1, printed pp. 117–118) similarly reviews suspicious patterns with network operators
and their operating logs. Its historical exclusion of zeros is not adopted here.
A [primary field study of prescribed-fire smoke](https://amt.copernicus.org/articles/11/1087/2018/)
reported a 24-hour PM2.5 mean of 915 µg/m³: 500 cannot be defended as an absolute physical
limit. That different setting does not substantiate the CDMX measurements.
[Shahsavani et al. (2012), abstract reproduced by EPA](https://hero.epa.gov/reference/1255944/)
reports an overall PM10 maximum of 5,337.6 µg/m³; 2,028 describes the longest event's
reported peak rather than the overall maximum. These examples support choosing broader
screening thresholds, not universal physical ceilings or estimated probabilities of error.

**8 October bounded verification:** current defaults withhold 44 CDMX PM2.5 readings;
there are no above-bound PM10 readings in the four-city 2023 comparison. All three remaining
Primaria Revolución readings exceed p99 = 489.84 but pass the temporal band, so they remain.
CDMX IT2 results are 7 episodes/28 hours. No percentile or SD rule is changed to force their
removal. Evidence is under `data/verification/particulate-bounds-20261008/`. Update the
current appendix numerical table and temporal exports from this run; keep the earlier
500/1,000 results as dated historical comparisons. The later compact schema is documented
above and in the data dictionary; it removes unused override machinery. Main-analysis
screening does not require individual reviews.

**8 October execution diagnosis:** the host Docker run built its image and found all
declared sources, but the R subprocess died during Bogotá 2018 census processing. A
17.25 GB Docker memory allocation is reported; resource exhaustion is not yet established.
The earlier host probe confirmed Arrow 24.0.0 lacked Zstandard. The image requests its
build feature and checks a compressed round trip. Marcos subsequently rebuilt
`air-monitoring-verification:bounds-20261008` and reported `zstd = TRUE` and a successful
compressed write/read round trip on 8 October; the codec defect is resolved in that image.
The unsupported `expect_length(info=...)` call and host-only inventory entries are corrected.
Complete container checks require a fresh run; the old baseline is also revision-mismatched.
`references.bib` is now supplied. Compile the exported copy with it; the authors defer
manuscript layout repairs to Overleaf. Rendering acceptance remains open.

A new read-only scan of the existing 2023 partitions gives the following diagnostic
counts. They do not establish source validity or the effect of a new cleaning pipeline.

| City | Input PM2.5 > 500 | Cleaned PM2.5 > 500 | Input PM10 > 1,000 | Cleaned PM10 > 1,000 |
|---|---:|---:|---:|---:|
| Bogotá | 0 | 0 | 0 | 0 |
| CDMX | 56 | 16 | 5 | 0 |
| Santiago | 0 | 0 | 0 | 0 |
| São Paulo | 0 | 0 | 2 | 0 |

Evidence is local-only: `data/verification/pm-quality-policy-20261006/` contains the
R script, summaries, station counts, environment record and input hashes. All consumed
partition hashes remained unchanged. A first Homebrew R attempt failed while loading
the existing `data.table` library; the completed scan used Framework R 4.6.1 and the
matching project library. This is an executed scan, not a source rebuild or reproduction.

### CDMX disposition and source-status fields

**Superseded early 6 October recommendation:** placing CALPULALPAN's whole 2023 PM2.5
series on a provisional hold is now deferred. The approved implementation retains its
catalog membership and station-year rows and applies reading-level bounds. The earlier
negative readings, sparse months and numerical lattice remain dated audit findings;
they do not prove that every reading is erroneous or justify an inferred scaling correction.
Whole-series or interval dispositions require coauthor review of source and operating evidence.

Eight of the 27 stations with finite 2023 PM2.5 use the matched secondary feed:
Biblioteca, Centro de Salud, Estación de Bomberos de Cd. Sahagún, Primaria Melchor Ocampo,
Primaria Revolución, Universidad Tecnológica de Tula Tepeji, Cuernavaca 01 and Calpulalpan.
[SINAICA's raw-data portal](https://sinaica.inecc.gob.mx/data.php?tipo=C) explicitly describes
its readings as preliminary and unvalidated; the
[validated-data portal](https://sinaica.inecc.gob.mx/data.php?tipo=V) reports a different
validation status. Unvalidated does not by itself mean incorrect. Recommend preserving
these source distinctions and reviewing eligibility, rather than automatically deleting
all eight stations. Use a validated-feed-only rerun as a sensitivity analysis; source
availability changes geographic coverage and can change the exposure estimand.

Prefer **pollutant-specific source status** over a single `verified` column. PM2.5 and
PM10 at one station-hour can have different sources and validation histories.

This table preserves the initial **6 October interface**, superseded by the compact schema
above. Current field definitions are in the data dictionary. Historical evidence remains
in its original form.

| Historical field or record | Meaning |
|---|---|
| `pm25_source_status`, `pm10_source_status` | Provider-reported `validated`, `preliminary`, `raw_unvalidated`, `unknown`, or `mixed`; derive from acquisition evidence, never from an outlier flag. The SINAICA raw route is `raw_unvalidated`. |
| `pm25_qa_status`, `pm10_qa_status` | Project review state: `not_flagged`, `pending_review`, `reviewed_retained`, `excluded`, or `missing`. `not_flagged` is not a certification of validity. |
| `pm25_qa_eligible`, `pm10_qa_eligible` | Logical permission to enter statistical cleaning; only TRUE permits use. |
| `pm25_use`, `pm10_use` | Logical usability of the final observed concentration; does not label imputed predictions as observed or validated. |
| A linked source manifest | Provider, source file/hash, units, averaging interval, query period and retrieval date when known. Retain the secondary acquisition log; do not invent historical retrieval dates. |
| A versioned quality-decision table | Station/pollutant/time or interval, original value where applicable, flags, decision, evidence, reviewer and date. Keep statistical-removal reasons separate. |

The CDMX recipe, preparation adapter and targets explicitly enable source metadata; the
merger's `include_source_metadata` default remains FALSE. Both engines retain actual
nonnegative, finite contributors after the canonical-code join. Overlapping validated and
unvalidated contributions are labeled `mixed`, preserving existing averaging. Linked
manifest and coverage CSVs stay outside the dataset. Unknown query/retrieval metadata is
explicit; observed coverage and file modification dates are not substituted for it.
Other cities receive `unknown` unless input metadata already supplies source status.
Further source-status recovery remains work; preserve Bogotá's documented source
priority; recover Santiago's validated/preliminary/raw choice and establish São Paulo's
status from provider metadata. Keep imputed values identified separately from observations.
Withholding a pollutant series does not remove the physical station from the station
catalog; distinguish network presence from usable pollutant reporting.

### Separate execution corrections

These repairs should preserve the current scientific specification and be reviewed
separately from introducing the quality policy.

| Issue and affected area | Proposed repair and completion check |
|---|---|
| CDMX memory reader drops primary wide CSVs; `src/city_specific/cdmx.R` | Parse station columns inside primary CSVs instead of treating the pollutant filename component as a station. Test primary-only and mixed-source fixtures, qualified station identifiers and bounded memory/DuckDB parity. The default DuckDB path is separate. |
| Arrow year-boundary filter fails in non-UTC R sessions; `src/general_utilities/process_data/outliers.R` | Match timestamp literal types to stored Arrow metadata without converting the source clock. Compare boundary keys, values and removal reasons under UTC, America/Sao_Paulo and America/Mexico_City. The broader timezone-methodology decision remains deferred. |
| Download/preparation directory casing differs; CDMX download/process recipes and targets inputs | Agree on canonical paths for future execution and verify them on case-sensitive Linux. Preserve existing downloaded files and their hashes. |
| Baseline code inventory includes generated Python bytecode; `src/general_utilities/verification_cli.R` | Exclude `__pycache__` and bytecode from code identity, including runtime packaging where relevant. Running documentation checks must not change scientific code identity. Recreate a candidate inventory deliberately; do not modify the prior baseline. |
| Integer-backed POSIXct/Arrow serialization failed in an audit fixture | Add a focused timestamp round-trip regression in the actual supported R/library combination. Production bounded-reader timestamps matched; do not infer production corruption or change `renv.lock` from that fixture alone. |

Use the R executable that matches the restored project library, and record executable
paths and library paths for terminal and RStudio runs. The successful Framework R scan
and failed Homebrew R load are separate execution evidence; the latter's root cause has
not been established. Do not resolve it through an unreviewed dependency upgrade.

The supplied `data_appendix.tex` now exists and declares `outlier_procedure`; the missing
include identified by the earlier audit is historical. Five revised temporal PDFs were
rendered and inspected in isolation. Complete TeX compilation was attempted but stopped
because `amsthm.sty` is absent; fetching it failed with DNS errors. Complete manuscript
rendering remains pending. Docker's socket now exists, but the 6 October full-verifier check from
this managed session still receives a permission denial. The socket resolves inside the
protected user Docker directory. Run verification from an environment with authorized
daemon access; do not bypass that boundary or count daemon availability as a successful
isolated rebuild.

### Data appendix and manuscript review

The approved implementation updates `doc/paper/data_appendix.tex` (local, untracked) with
the quality policy, source distinctions and corrected outlier formulas. Numerical losses,
captions and claims require reviewed regeneration. The following remains the manuscript
acceptance record; bounded checks are not a full clean-source rebuild.

The completed 2023 source replay matches existing CDMX concentrations, keys and missingness.
Disabled-screening cleaner output matches the preserved statistical implementation for
all four cities on identical bounded inputs, including the previous-year donor hour.
The **6 October checks with the initial 500/1,000 bounds** affected 56 CDMX PM2.5 hours,
five CDMX PM10 hours and two São Paulo PM10 hours;
the other 2023 panels have no above-bound readings. CDMX's PM2.5 statistical decisions
change at 95 hours: 40 previously removed extremes now have separate quality holds,
and 55 other readings change classification when eligible-data benchmarks are recomputed.
Usable PM2.5 readings change from 167,418 to 167,347, with the maximum falling from 79,999
to 280 µg/m³. All station-year rows and reporting-station counts remain intact in this
bounded comparison; this does not assume unchanged counts in other years or after future
source decisions. CDMX IT2 episodes change from 20/41 hours to 6/26 hours. Bogotá, Santiago
and São Paulo episode results are unchanged. These are implementation comparisons,
not approval of every source reading or full manuscript scientific acceptance.

The final portable suite reports **804 passes and zero failures, errors, warnings or skips**.
Production outlier target commands and direct functions agree on identical bounded inputs;
their isolated selected graph supports a no-op rerun. The 62-entry comparison registry now
also covers observed panels, annual IDW estimates, station-context plot data, imputation
predictions, exposure coefficients and manuscript tables. Full downstream regeneration
and human baseline approval remain pending. Working-tree documentation links pass;
tracked-only links identify 17 missing new dependencies, including existing untracked
migration files and the new quality reference. Those groups require review before staging.

1. Add a **source validation and particulate quality review** subsection before the
   statistical outlier procedure. Explain source status, preserved originals, review
   triggers, pending/excluded observations and the decision record. Label any adopted
   numeric trigger as a project choice; cite the monitoring guidance accurately.
2. Revise the Mexico City source paragraph to describe the actual validated SINAICA
   route and secondary unvalidated route, station coverage and verified retrieval
   metadata. The present email-acquisition narrative describes an older input route.
   Include a station/pollutant source-status table and the final disposition of the eight
   raw-feed PM2.5 series. Do not describe project-screened data as agency validated.
3. Correct the two outlier formulas. If `delta_t` is the station's first difference and
   `b_t` is the difference from its adjacent-hour benchmark, the temporal band is
   `mean_month(delta) - 2 * sd_month(delta) < b_t < mean_month(delta) + 2 * sd_month(delta)`.
   The spatial band similarly centers on the monthly **mean station-peer difference**,
   not the individual difference being tested. Define moments by station, month and
   pollutant; document strict inequalities, sparse/zero-SD cases, Type 3 spatial fallback,
   second-nearest use only when the nearest check is infeasible, and current `with_data`
   peer eligibility. Passing these relative checks does not establish source validity.
4. Report losses separately by negative/invalid input, quality-review hold, agency
   invalidation and statistical removal. Show reporting-station and city-hour coverage
   before/after the approved policy. Avoid double-counting reasons or calling an outlier
   flag of zero a validation result.
5. Explain that temporal figures average available eligible observed station readings
   each hour, with a changing reporting count; entirely missing hours break episodes.
   Keep the current IT2 comparison, PM2.5 >= 50 µg/m³. Replace episode counts and related
   numerical claims only from the reviewed rerun. Extend comparison coverage to these
   numerical and plotting inputs and the other affected manuscript products.
6. Report sensitivity to retaining reviewed raw-feed data versus validated-feed-only
   data, and to the CALPULALPAN disposition. If hard caps are investigated, identify them
   as separate alternative methods and compare them without choosing a cap to obtain
   preferred results. Recompute cleaning and downstream results for each input policy;
   the earlier post-cleaning exclusions are diagnostics, not full alternative pipelines.

### Order and acceptance

Repair checks and metadata-only comparisons must use unchanged concentrations and disabled
screening. The approved functions and callers are implemented; regenerate affected
inputs and analytical products, compare numerical and
plotting data, then update the appendix and inspect the complete compiled manuscript.
Record the human RStudio walkthrough separately. Create a new revision-matched baseline
for the reviewed specification and run complete isolated verification with original
sources mounted read-only, recording failures and skips. Editing this planning document
also changes an inventoried file; the old candidate must not be relabeled as matching.
Independent reproduction remains a separate claim. Local implementation logs, before-code snapshots, the bounded
second-model review and isolated comparisons are under
`data/verification/particulate-screening-implementation-20261006/`. Consult their recorded
outcomes; this document does not approve a baseline or establish complete reproduction.

### Deferred source-quality work for coauthor review

- **Suspicious patterns:** assemble evidence and candidate parameters for flat/quantized
  segments, repeated values, scale changes and PM2.5/PM10 inconsistencies. Discuss methods
  and sensitivity results before adopting further rules.
- **Validated 2023 replacements:** later check CALPULALPAN and other secondary-feed stations.
  Archive replacement downloads separately with retrieval metadata and hashes; compare
  them before changing inputs. No replacement acquisition is activated here.
- **Station or interval disposition:** review source availability and operating evidence
  before excluding whole station-years or intervals. CALPULALPAN remains included now.
- **Instrument-specific bounds:** establish model, configuration, reporting channel and
  applicable operating dates. Future overrides require parameters and that evidence.

Future manuscript versions must disclose replacement sources, acquisition dates, revised
station/pollutant counts and consequences for coverage and exposure. The current cleaner
also allows appended boundary rows to establish neighbor availability, despite its
year-only description. That existing behavior is preserved for disabled-screening parity;
changing its scientific interpretation is deferred.

## Deferred development and validation of the imputation model

**30 September 2026 — requested by Marcos; continue the structural migration.**
Evaluate the current station-specific OLS model and propose an improved methodology
for the imputed robustness analysis. The first-reading policy above remains the current
specification; recording this task does not select or implement a replacement model.

- Define eligibility consistently by station and pollutant. Where available, use operating
  dates and previous-year records to distinguish outages from periods before installation
  or after closure. Treat the first finite cleaned reading as a conservative fallback,
  not a commissioning date. Do not introduce an arbitrary late-year cutoff or interpret
  a complete eligible window as complete annual monitoring coverage.
- Compare the current OLS model with a simpler calendar specification and a regularized
  linear model. Validate by hiding observed blocks that resemble actual gaps, including
  short outages, long gaps, edge gaps and simultaneous outages where relevant. Fit and
  tune using only the remaining observations; retain neighboring readings that would
  actually be available during reconstruction. Fix seeds and record the held-out blocks.
- Assess mean bias, MAE/RMSE, upper concentrations, threshold-exceedance hours and downstream
  socioeconomic exposure differences. Report performance and the fraction imputed by city,
  pollutant, gap length and socioeconomic group. Separate changes in analytical coverage
  from changes in estimated exposure. In-sample agreement and synthetic tests alone do
  not establish predictive accuracy.
- Assess methods that propagate parameter and residual uncertainty while respecting
  temporal and spatial dependence, including stochastic multiple imputation. Deterministic
  mean predictions can distort exceedance counts; clustered downstream standard errors
  alone do not account for the uncertainty of imputed concentrations.

Deliver a documented comparison and a proposed specification for scientific review before
changing the production model. Keep observed-data main results distinct from this robustness
analysis. Coordinate calendar definitions with the deferred timezone review below.
Start with [imputation.R](../../src/general_utilities/process_data/imputation.R),
[its diagnostics](../../src/general_utilities/tables_images/imputation_diagnostics.R) and
[imputed exposure](../../scripts/process_data/imputation/estimate_exposure_imputed.R).
Newly filled readings now use the label `OLS_imputed`; existing datasets retain their old
labels until deliberately regenerated. No production dataset was rebuilt for this rename.

## Deferred review of pollution timestamp metadata

**29 September 2026 — deferred by Marcos.** Review the timezone contract from source
readings through interim Parquet, outlier removal, imputation and temporal summaries.

The read-only comparison of Bogotá and São Paulo's 2023 panels found timezone-naive
interim timestamps and UTC-tagged cleaned timestamps. Numeric time values matched;
the change in metadata can change their display in R. The affected stations' late-year
PM coverage was already present in the preserved sources, not caused by this difference.
This finding does not establish timestamp consistency for other cities, years or joins.

- Document whether each source reports local wall-clock labels or actual UTC instants,
  including hour-ending conventions, `24:00` and historical daylight-saving changes.
  Distinguish attaching a timezone label from converting an instant between timezones.
- Agree on the stored timestamp contract and make R, Arrow and DuckDB metadata consistent.
  Preserve the intended scientific time alignment; do not blindly convert labels currently
  stored using UTC as a technical convention.
- Check year partitions, station-hour joins, outlier windows, imputation calendar factors
  and alignment with MERRA-2. Test midnight, year boundaries and relevant clock changes.
- Include descriptive summaries: compare DuckDB extraction of year/month/hour from tagged
  timestamps with the partition-year filter used for threshold summaries. A synthetic UTC
  midnight fixture exposed this boundary sensitivity during the 30 September refactor;
  no production time definition was changed.
- Verify Parquet round trips and identical analytical results under UTC and city-local
  R session timezones, including RStudio and Rscript. Record any necessary changes to
  timestamps or sample membership separately from display-only corrections.

Start with the parsers in [bogota.R](../../src/city_specific/bogota.R) and
[sao_paulo.R](../../src/city_specific/sao_paulo.R), then
[outliers.R](../../src/general_utilities/process_data/outliers.R) and
[imputation.R](../../src/general_utilities/process_data/imputation.R).
The [30 November implementation record](implementation-record.md#bogota-hour-ending-labels)
documents the Bogotá interval correction, its 2023 exposure check and the source-label
checks for São Paulo and Santiago. Historical time zones, alignment with MERRA-2 and
the full set of Bogotá sensitivity estimates remain open.

## Deferred Santiago 2024 population and geography alignment

**24 September 2026 — deferred by Marcos; continue the structural migration.**
The coauthors prefer INE's **Gran Santiago conurbation**, rather than the separate
48-commune legal metropolitan area. Preserve that preference when revisiting this task.
Santiago 2017 remains the main specification; the 2024 branch is a robustness analysis.

The 2024 preparation selects urban portions of 39 communes, but census processing selects
all people in those communes. The audited source counts are 6,255,650 people in the urban
entities versus 6,706,391 in the selected whole communes. A shared CUT does not establish
the same geographic population. The 40 source rows become 39 communes because Lampa has
two entities; their dissolve preserves both geometries. Do not force equal commune counts
between 2017 and 2024. `cfg$cities_in_metro` applies to `metro_santiago`, not `gran_santiago`.

Before interpreting the 2024 robustness results:

- Resolve how to match census population to the preferred Gran Santiago footprint.
  An urban-only commune filter can still include settlements outside that footprint.
  If the available data require whole communes instead, seek a scientific decision and
  label that alternative explicitly; do not silently substitute the legal metro area.
- Align geography, census selection, representative points and population weights; verify
  membership and totals against the same geographic definition. Rebuild dependent products
  together and record the changed specification.
- State the census-vintage and population-concept differences. A 2017/2024 comparison is
  not a pure spatial-resolution test.

Code: `src/city_specific/santiago.R`, `santiago_prepare_metro_area_2024()` and
`santiago_process_census_2024()`. The local audit is in
`data/verification/santiago-definition-audit-20260924/`; it is ignored evidence, not a
required public file. This deferred correction does not block the structural migration
and does not authorize changing 2024 analytical outputs now.

The three preserved 2017 geographic responses are now available and were checked.
Marcos reports rerunning the Santiago processing script after removing the 2017
missing-education filter. Audit the paired census outputs and resulting downstream changes
before scientific acceptance; the run report alone does not establish their equivalence.

## Complete entry-point inventory

<!-- workflow-inventory:start -->
| Entry point | Workflow / readiness | Targets or reason for separation | Direct command / prerequisites | Inputs -> outputs / consumers | Next action |
|---|---|---|---|---|---|
| [scripts/download_data/inputs/download_bogota_data.R](../../scripts/download_data/inputs/download_bogota_data.R) | acquisition; **unverified** | Outside targets: deliberate provider/network access. | `Rscript scripts/download_data/inputs/download_bogota_data.R`<br>Provider access and required credentials/Selenium; never invoked by processing. | Provider inputs -> preserved downloads, source-region diagnostic and acquisition logs; derived GeoPackages belong to processing | Acquisition/preparation split implemented; live provider access remains unverified. |
| [scripts/download_data/inputs/download_cdmx_data.R](../../scripts/download_data/inputs/download_cdmx_data.R) | acquisition; **unverified** | Outside targets: deliberate provider/network access. | `Rscript scripts/download_data/inputs/download_cdmx_data.R`<br>Provider access and required credentials/Selenium; never invoked by processing. | Provider inputs -> preserved downloads, source-region diagnostic and acquisition logs; derived GeoPackages belong to processing | Acquisition/preparation split implemented; live provider access remains unverified. |
| [scripts/download_data/not_in_paper/satellite/download_merra2_data.R](../../scripts/download_data/not_in_paper/satellite/download_merra2_data.R) | acquisition; **unverified** | Outside targets: deliberate provider/network access. | `Rscript scripts/download_data/not_in_paper/satellite/download_merra2_data.R 2023-01-01 2023-12-31 M2T1NXAER.5.12.4 data/raw/merra2_aerosol_products`<br>Provider access and required credentials/Selenium; never invoked by processing. | Provider inputs -> preserved downloads, geographic products and acquisition logs | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/download_data/inputs/download_santiago_data.R](../../scripts/download_data/inputs/download_santiago_data.R) | acquisition; **unverified** | Outside targets: deliberate provider/network access. | `Rscript scripts/download_data/inputs/download_santiago_data.R`<br>Provider access and required credentials/Selenium; never invoked by processing. | Provider inputs -> preserved downloads, source-region diagnostic and acquisition logs; derived GeoPackages belong to processing | Acquisition/preparation split implemented; live provider access remains unverified. |
| [scripts/download_data/inputs/download_sao_paulo_data.R](../../scripts/download_data/inputs/download_sao_paulo_data.R) | acquisition; **unverified** | Outside targets: deliberate provider/network access. | `Rscript scripts/download_data/inputs/download_sao_paulo_data.R`<br>Provider access and required credentials/Selenium; never invoked by processing. | Provider inputs -> preserved downloads, source-region diagnostic and acquisition logs; derived GeoPackages belong to processing | Acquisition/preparation split implemented; live provider access remains unverified. |
| [tools/reproduction/export_paper.R](../../tools/reproduction/export_paper.R) | operational utility; **unverified** | Targets: `paper_export` (shared export function). | `Rscript tools/reproduction/export_paper.R --destination data/verification/export-preview --dry-run`<br>Declared input files must already exist. | Artifact manifest and selected results -> checksum-verified manuscript export | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/process_data/specification_sensitivity/build_bogota_localidad_crosswalk.R](../../scripts/process_data/specification_sensitivity/build_bogota_localidad_crosswalk.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/process_data/specification_sensitivity/build_bogota_localidad_crosswalk.R`<br>Declared input files must already exist. | Prepared 2018 manzanas/localities -> crosswalk for resolution workflows | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/process_data/descriptives/compute_descriptive_tables.R](../../scripts/process_data/descriptives/compute_descriptive_tables.R) | manuscript; **maintained** | Targets: `compute_descriptive_tables` | `Rscript scripts/process_data/descriptives/compute_descriptive_tables.R`<br>Prepared raw/clean panels, distance matrices and individual census files must exist. | Six city-summary families -> 25 files; consumed by station, missingness and census rendering. Missingness uses the cleaned panels (after outlier removal) | Isolated real-input parity checked on 30 September 2026; review the recipe in RStudio and assess scientific definitions separately. |
| [scripts/process_data/descriptives/compute_distance_band_descriptives.R](../../scripts/process_data/descriptives/compute_distance_band_descriptives.R) | manuscript; **maintained** | Targets: `distance_band_summary`, `compute_distance_band_descriptives` | `Rscript scripts/process_data/descriptives/compute_distance_band_descriptives.R`<br>Prepared geography, distance matrices and individual census files must exist. | Four city area/summary tables -> combined Parquet and CSV; consumed by census rendering | Isolated real-input parity checked on 30 September 2026 (342 rows); review the new recipe in RStudio and assess the scientific definitions separately. |
| [scripts/process_data/monitoring/compute_station_scatter_inputs.R](../../scripts/process_data/monitoring/compute_station_scatter_inputs.R) | manuscript; **maintained** | Targets: `compute_station_scatter_inputs` | `Rscript scripts/process_data/monitoring/compute_station_scatter_inputs.R`<br>Declared input files must already exist. | Cleaned panels, geography and census -> named pollution/context tables -> four station Parquets; consumed by station figures and imputation diagnostics | Four station tables agree with the preserved implementation, direct recipe and targets on 30 September 2026. Review the RStudio layout and scientific definitions separately. |
| [scripts/process_data/inputs/detect_outliers.R](../../scripts/process_data/inputs/detect_outliers.R) | manuscript; **maintained** | Targets: `outliers` | `Rscript scripts/process_data/inputs/detect_outliers.R`<br>Declared input files must already exist. | Pollution partitions and station distances -> cleaned partitions for IDW/imputation | Marcos reports a successful local run (24 September); isolated recipe/target parity was checked previously. Scientific review and isolated reproduction remain pending. |
| [scripts/process_data/exposure/estimate_exposure.R](../../scripts/process_data/exposure/estimate_exposure.R) | manuscript; **maintained** | Targets: `estimate_exposure` | `Rscript scripts/process_data/exposure/estimate_exposure.R`<br>Declared input files must already exist. | 3 km IDW families and distances -> exposure regressions for figures/tables | The 5 km buffer and the individual-level regression moved to robustness/ in November 2026. Marcos reports a successful local run (24 September). Comment/layout polish retains the explicit city calls and buffer loop; estimates agree on isolated fixtures. Review scientific explanations later. |
| [scripts/process_data/imputation/estimate_exposure_imputed.R](../../scripts/process_data/imputation/estimate_exposure_imputed.R) | manuscript; **maintained** | Targets: `estimate_exposure_imputed` | `Rscript scripts/process_data/imputation/estimate_exposure_imputed.R`<br>Declared input files must already exist. | Imputed panels, distances, census -> imputed IDW/regression families | Marcos reports rerunning this revised recipe (30 September). Fixture parity was checked previously; independently verify full-year outputs and downstream scientific validity. |
| [scripts/process_data/exposure/estimate_idw.R](../../scripts/process_data/exposure/estimate_idw.R) | manuscript; **maintained** | Targets: `idw` | `Rscript scripts/process_data/exposure/estimate_idw.R`<br>Declared input files must already exist. | Cleaned 2023 data, distances and census -> city IDW families at 3 and 20 km | The 5 km buffer moved to robustness/ in November 2026. Marcos reports a successful local run (24 September); isolated file-family parity was checked previously. Scientific review and isolated reproduction remain pending. |
| [scripts/process_data/robustness/buffer_5km/estimate_idw_5km.R](../../scripts/process_data/robustness/buffer_5km/estimate_idw_5km.R) | manuscript; **unverified** | Targets: `idw_5km` | `Rscript scripts/process_data/robustness/buffer_5km/estimate_idw_5km.R`<br>The inputs of estimate_idw.R. | Cleaned 2023 data, distances and census -> city IDW families at 5 km | Moved from the exposure recipes in November 2026; verify its outputs match the earlier files. |
| [scripts/process_data/robustness/buffer_5km/estimate_exposure_5km.R](../../scripts/process_data/robustness/buffer_5km/estimate_exposure_5km.R) | manuscript; **unverified** | Targets: `estimate_exposure_5km` | `Rscript scripts/process_data/robustness/buffer_5km/estimate_exposure_5km.R`<br>The outputs of estimate_idw_5km.R and the adults of estimate_idw.R. | 5 km IDW families and distances -> 5 km exposure regressions and coverage | Moved from the exposure recipes in November 2026; verify its outputs match the earlier files. |
| [scripts/process_data/robustness/education_group3/estimate_exposure_group3.R](../../scripts/process_data/robustness/education_group3/estimate_exposure_group3.R) | manuscript; **unverified** | Targets: `estimate_exposure_group3` | `Rscript scripts/process_data/robustness/education_group3/estimate_exposure_group3.R`<br>The 3 km outputs of estimate_idw.R. | 3 km IDW exposure and adults -> regressions and group means by three education groups | Added in November 2026 as a robustness check of the five education groups; run it and review the estimates. |
| [scripts/process_data/robustness/education_level6/estimate_exposure_level6.R](../../scripts/process_data/robustness/education_level6/estimate_exposure_level6.R) | manuscript; **unverified** | Targets: `estimate_exposure_level6` | `Rscript scripts/process_data/robustness/education_level6/estimate_exposure_level6.R`<br>The 3 km outputs of estimate_idw.R. | 3 km IDW exposure and adults -> regressions and group means by the six education levels, Graduate as the reference | Added on 26 November 2026 as the robustness check of the five groups; run it and review the estimates. |
| [scripts/process_data/robustness/individual_regression/estimate_exposure_individual.R](../../scripts/process_data/robustness/individual_regression/estimate_exposure_individual.R) | manuscript; **unverified** | Targets: `estimate_exposure_individual` | `Rscript scripts/process_data/robustness/individual_regression/estimate_exposure_individual.R`<br>The 3 km outputs of estimate_idw.R. | 3 km IDW exposure and individual groups -> individual-level regression table | Moved from the exposure recipes in November 2026; verify its outputs match the earlier files. |
| [scripts/process_data/specification_sensitivity/estimate_resolution_sensitivity.R](../../scripts/process_data/specification_sensitivity/estimate_resolution_sensitivity.R) | optional analysis; **unverified** | Targets: `resolution_robustness` (specification graph; one target per declared variant). | `Rscript scripts/process_data/specification_sensitivity/estimate_resolution_sensitivity.R`<br>Frozen inputs from prepare_resolution_inputs.R; variants declared in config/analysis_settings.R. | Frozen inputs -> A/B/C estimates, diagnostics and combined tables for every declared variant | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/process_data/specification_sensitivity/estimate_idw_specification_grid.R](../../scripts/process_data/specification_sensitivity/estimate_idw_specification_grid.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/process_data/specification_sensitivity/estimate_idw_specification_grid.R`<br>Frozen inputs from prepare_resolution_inputs.R. | Frozen fine matrices and 2023 panels -> fine IDW exposure for 10 buffers across all declared exponents (1, 2, 3, 5), grid manifest, manuscript anchors at 3/5/20 km | Verify execution; exponent 1 must reproduce the manuscript files. |
| [scripts/process_data/specification_sensitivity/estimate_design_a_grid.R](../../scripts/process_data/specification_sensitivity/estimate_design_a_grid.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/process_data/specification_sensitivity/estimate_design_a_grid.R`<br>Completed IDW grid and frozen inputs. | Grid exposures -> Design A samples, support sizes, station weights, contrasts, profiles, fixed-sample decomposition, nested cohort levels, threshold ties and checks | Verify execution; parity with the robustness Design A at 3 and 20 km. |
| [scripts/process_data/specification_sensitivity/estimate_idw_station_sets.R](../../scripts/process_data/specification_sensitivity/estimate_idw_station_sets.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/process_data/specification_sensitivity/estimate_idw_station_sets.R`<br>Frozen inputs and the IDW grid; Bogotá runs for hours. | Frozen 2023 panels, fine matrices, raw and cleaned station panels -> station tables, restricted panels and fine IDW exposure per station set and buffer (exponent 1), default anchors | Verify execution; sets that keep a pollutant's whole network must equal the default grid. |
| [scripts/process_data/specification_sensitivity/estimate_design_a_station_sets.R](../../scripts/process_data/specification_sensitivity/estimate_design_a_station_sets.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/process_data/specification_sensitivity/estimate_design_a_station_sets.R`<br>Completed station-set exposures and Design A grid. | Station-set and default exposures -> samples, station weights, contrasts, profiles, decompositions against the default and 3 km, checks | Verify execution; the recomputed default must equal the saved grid. |
| [scripts/process_data/specification_sensitivity/build_specification_panel.R](../../scripts/process_data/specification_sensitivity/build_specification_panel.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/process_data/specification_sensitivity/build_specification_panel.R`<br>Completed Design A grid and A/B/C robustness runs at 3 and 20 km. | Design A grid tables -> one row per specification with baselines, parity and manuscript-regression anchors | Verify the panel checks; preserve the field definitions. |
| [scripts/process_data/specification_sensitivity/estimate_specification_variance_decomposition.R](../../scripts/process_data/specification_sensitivity/estimate_specification_variance_decomposition.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/process_data/specification_sensitivity/estimate_specification_variance_decomposition.R`<br>Completed specification panel. | Specification panel -> exact first-order and total variance shares per choice | Descriptive only; shares describe the chosen grid. |
| [scripts/process_data/inputs/generate_distance_matrices.R](../../scripts/process_data/inputs/generate_distance_matrices.R) | manuscript; **maintained** | Targets: `distances` | `Rscript scripts/process_data/inputs/generate_distance_matrices.R`<br>The eight prepared geographic/station files shown in Section I must exist. | Prepared geography/stations -> distance matrices for outliers and IDW | Marcos reports a successful local run (24 September); pilot readability and prepared-input parity were checked previously. Review scientific geography choices separately. |
| [scripts/process_data/not_in_paper/supporting/generate_inegi_lab_inputs.R](../../scripts/process_data/not_in_paper/supporting/generate_inegi_lab_inputs.R) | optional analysis; **blocked** | Outside manuscript targets: optional scientific question. | `Rscript scripts/process_data/not_in_paper/supporting/generate_inegi_lab_inputs.R`<br>Declared input files must already exist. | CDMX 2023 and declared 2020/current 2024 geography -> INEGI CSV deliverables | Resolve the stated 2020 versus implemented 2024 geographic contract. |
| [scripts/process_data/not_in_paper/satellite/generate_panel_air_quality_merra2.R](../../scripts/process_data/not_in_paper/satellite/generate_panel_air_quality_merra2.R) | optional analysis; **blocked** | Outside manuscript: satellite extraction | `Rscript scripts/process_data/not_in_paper/satellite/generate_panel_air_quality_merra2.R` | MERRA aerosol files and generated metropolitan geography | Four city aerosol CSVs; real source regeneration unverified |
| [scripts/process_data/imputation/impute_missing_hourly.R](../../scripts/process_data/imputation/impute_missing_hourly.R) | manuscript; **maintained** | Targets: `impute_missing_hourly` | `Rscript scripts/process_data/imputation/impute_missing_hourly.R`<br>Declared input files must already exist. | Cleaned panels -> imputed panels/predictions for exposure and diagnostics | Marcos reports rerunning this revised recipe (30 September). Fixture parity was checked previously; independently verify full-year outputs and downstream scientific validity. |
| [scripts/process_data/specification_sensitivity/prepare_resolution_inputs.R](../../scripts/process_data/specification_sensitivity/prepare_resolution_inputs.R) | optional analysis; **unverified** | Targets: `resolution_inputs` (specification graph, _targets_specification.R). | `Rscript scripts/process_data/specification_sensitivity/prepare_resolution_inputs.R`<br>Freeze reviewed derived inputs deliberately; changed existing manifests must fail. | Reviewed derived city inputs -> frozen manifests, populations, crosswalks and B matrices | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/process_data/not_in_paper/supporting/compute_cleaning_removals_by_group.R](../../scripts/process_data/not_in_paper/supporting/compute_cleaning_removals_by_group.R) | optional analysis; **unverified** | Outside manuscript targets: supplement to the availability-by-group table. | `Rscript scripts/process_data/not_in_paper/supporting/compute_cleaning_removals_by_group.R`<br>Cleaned panels with `<pollutant>_original`, distance matrices and individual census files. | Share of reported readings removed by cleaning, by education group -> `data/processed/missing_proportions/cleaning_removals_by_education_group_2023` (.parquet, .csv) | Added November 2026 on request; renamed on 26 November 2026 for the five groups. Review the numbers with the coauthors before reporting. |
| [scripts/process_data/not_in_paper/supporting/prepare_santiago_alternative_geography.R](../../scripts/process_data/not_in_paper/supporting/prepare_santiago_alternative_geography.R) | optional analysis; **unverified** | Outside manuscript targets: alternative administrative-commune boundary. | `Rscript scripts/process_data/not_in_paper/supporting/prepare_santiago_alternative_geography.R`<br>Preserved Cartografia_censo2024_Pais.zip and installed packages. | National 2024 archive -> santiago_metro_area_2024.gpkg; optional boundary inspection. | Preserves the former download-script branch; compare real-source geometry before analytical use. |
| [scripts/process_data/temporal/prepare_station_hourly.R](../../scripts/process_data/temporal/prepare_station_hourly.R) | manuscript; **maintained** | Targets: `prepare_station_hourly` | `Rscript scripts/process_data/temporal/prepare_station_hourly.R` | Current cleaned observed partitions | Four city/year hourly Parquets; no imputation or satellite join |
| [scripts/process_data/not_in_paper/satellite/prepare_station_temporal.R](../../scripts/process_data/not_in_paper/satellite/prepare_station_temporal.R) | optional analysis; **unverified** | Outside manuscript: satellite comparison | `Rscript scripts/process_data/not_in_paper/satellite/prepare_station_temporal.R` | Optional aerosol panels and current station-hourly checkpoints | Converted PM2.5 and joined satellite CSVs |
| [scripts/process_data/inputs/process_bogota_data.R](../../scripts/process_data/inputs/process_bogota_data.R) | manuscript; **maintained** | Targets: `bogota_geography`, `bogota_stations_filter`, `bogota_pollution_parquet`, `bogota_census` | `Rscript scripts/process_data/inputs/process_bogota_data.R`<br>Declared input files must already exist. | bogota preserved sources -> interim 2018 geography/stations, partitioned pollution and the 2018 census | Marcos reports a successful local run (24 September). Review census/geography explanations and full source-to-output scientific reproduction later. |
| [scripts/process_data/inputs/process_cdmx_data.R](../../scripts/process_data/inputs/process_cdmx_data.R) | manuscript; **maintained** | Targets: `cdmx_geography`, `cdmx_stations_filter`, `cdmx_pollution_parquet`, `cdmx_census` | `Rscript scripts/process_data/inputs/process_cdmx_data.R`<br>Declared input files must already exist. | cdmx preserved sources -> interim geography/stations, partitioned pollution and all census variants | Marcos reports a successful local run (24 September). Review geographic vintage, source precedence and scientific interpretation later. |
| [scripts/process_data/not_in_paper/satellite/process_merra2_panels.R](../../scripts/process_data/not_in_paper/satellite/process_merra2_panels.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/process_data/not_in_paper/satellite/process_merra2_panels.R`<br>Declared input files must already exist. | Temporal series and country/NASA inputs -> optional comparison tables | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/process_data/inputs/process_santiago_data.R](../../scripts/process_data/inputs/process_santiago_data.R) | manuscript; **maintained** | Targets: `santiago_geography`, `santiago_stations_filter`, `santiago_pollution_parquet`, `santiago_census` | `Rscript scripts/process_data/inputs/process_santiago_data.R`<br>Declared input files must already exist. | santiago preserved sources -> interim 2017 zones/stations, partitioned pollution and the 2017 census | Marcos reports a successful local run (24 September). Audit paired 2017 census outputs after filter removal. The 2024 communes and census moved to process_santiago_2024_data.R in November 2026. |
| [scripts/process_data/inputs/process_sao_paulo_data.R](../../scripts/process_data/inputs/process_sao_paulo_data.R) | manuscript; **maintained** | Targets: `sao_paulo_geography`, `sao_paulo_stations_filter`, `sao_paulo_pollution_parquet`, `sao_paulo_census` | `Rscript scripts/process_data/inputs/process_sao_paulo_data.R`<br>Declared input files must already exist. | sao_paulo preserved sources -> interim geography/stations, partitioned pollution and all census variants | Marcos reports a successful local run (24 September). The preserved weighting-area source now exists. Scientific review and isolated reproduction remain pending. |
| [scripts/run_pipeline.R](../../scripts/run_pipeline.R) | operational utility; **unverified** | Targets: `paper_export`, `robustness`, `verification_records` (launcher of the whole manuscript graph) | `Rscript scripts/run_pipeline.R`<br>Declared input files must already exist. | Preserved sources and explicit graph -> every manuscript result | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/run_targets.R](../../scripts/run_targets.R) | operational utility; **maintained** | Targets: `paper_export` (launcher; accepts any declared target) | `Rscript scripts/run_targets.R all`<br>Declared input files must already exist. | Preserved sources and explicit graph -> selected target and prerequisites | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/tables_images/not_in_paper/satellite/figure_aerosol_composition.R](../../scripts/tables_images/not_in_paper/satellite/figure_aerosol_composition.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/tables_images/not_in_paper/satellite/figure_aerosol_composition.R`<br>Declared input files must already exist. | Prepared MERRA-2 PM2.5 panels -> species-distribution PDFs | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/tables_images/imputation/figure_exposure_imputed.R](../../scripts/tables_images/imputation/figure_exposure_imputed.R) | manuscript; **unverified** | Targets: `figure_exposure_imputed` | `Rscript scripts/tables_images/imputation/figure_exposure_imputed.R`<br>The education tables of estimate_exposure_imputed.R. | Imputed-reading regressions -> 12 manuscript PDFs in results/figures/imputation/ | Moved from generate_exposure_plots.R in November 2026; verify the PDFs match the earlier ones. |
| [scripts/tables_images/imputation/figure_imputation_diagnostics.R](../../scripts/tables_images/imputation/figure_imputation_diagnostics.R) | manuscript; **maintained** | Targets: `figure_imputation_diagnostics` | `Rscript scripts/tables_images/imputation/figure_imputation_diagnostics.R`<br>Declared input files must already exist. | Predictions and station socioeconomic tables -> diagnostic PDFs | Marcos reports rerunning this revised recipe (30 September). Fixture parity was checked previously; independently verify full-year outputs and downstream scientific validity. |
| [scripts/tables_images/temporal/figure_kernel_distributions.R](../../scripts/tables_images/temporal/figure_kernel_distributions.R) | manuscript; **maintained** | Targets: `figure_kernel_distributions` | `Rscript scripts/tables_images/temporal/figure_kernel_distributions.R`<br>Declared input files must already exist. | Cleaned partitions -> temporal density/exceedance PDFs | Isolated manual/targets rendering matches all seven preserved figures on 30 September 2026. Review density/threshold interpretation separately. |
| [scripts/tables_images/not_in_paper/satellite/figure_merra2_vs_stations.R](../../scripts/tables_images/not_in_paper/satellite/figure_merra2_vs_stations.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/tables_images/not_in_paper/satellite/figure_merra2_vs_stations.R`<br>Declared input files must already exist. | Temporal series, inversion/geographic inputs -> satellite PDFs | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/tables_images/not_in_paper/supporting/render_cleaning_removals_table.R](../../scripts/tables_images/not_in_paper/supporting/render_cleaning_removals_table.R) | optional analysis; **unverified** | Outside manuscript targets; reads the output of `compute_cleaning_removals_by_group.R`. | `Rscript scripts/tables_images/not_in_paper/supporting/render_cleaning_removals_table.R` | Cleaning removals by education group -> `results/tables/not_in_paper/supporting/cleaning_removals_by_education_group_2023.tex` | Not exported to the manuscript. |
| [scripts/tables_images/not_in_paper/supporting/figure_missing_heatmap.R](../../scripts/tables_images/not_in_paper/supporting/figure_missing_heatmap.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/tables_images/not_in_paper/supporting/figure_missing_heatmap.R`<br>Declared input files must already exist. | Cleaned station panels, analysis year -> heatmap PDFs | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/tables_images/monitoring/figure_pollution_quintile_maps.R](../../scripts/tables_images/monitoring/figure_pollution_quintile_maps.R) | manuscript; **maintained** | Targets: `figure_pollution_quintile_maps` | `Rscript scripts/tables_images/monitoring/figure_pollution_quintile_maps.R`<br>Declared input files must already exist. | Geography, stations, census, pollution membership -> map PDFs | Isolated manual/targets rendering matches all four preserved maps on 30 September 2026. Review geographic membership and captions separately. |
| [scripts/tables_images/not_in_paper/supporting/figure_pollution_stations_by_hour.R](../../scripts/tables_images/not_in_paper/supporting/figure_pollution_stations_by_hour.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/tables_images/not_in_paper/supporting/figure_pollution_stations_by_hour.R`<br>Declared input files must already exist. | Historical Santiago 2013 sample -> station-hour PDFs | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/tables_images/monitoring/figure_population_density_maps.R](../../scripts/tables_images/monitoring/figure_population_density_maps.R) | manuscript; **maintained** | Targets: `figure_population_density_maps` | `Rscript scripts/tables_images/monitoring/figure_population_density_maps.R`<br>Declared input files must already exist. | Geography, stations, census, pollution membership -> map PDFs | Isolated manual/targets rendering matches all four preserved maps on 30 September 2026. Review census matching, area definitions and captions separately. |
| [scripts/tables_images/exposure/figure_exposure_distributions.R](../../scripts/tables_images/exposure/figure_exposure_distributions.R) | manuscript; **unverified** | Targets: `figure_exposure_distributions` | `Rscript scripts/tables_images/exposure/figure_exposure_distributions.R`<br>Declared input files must already exist. | IDW families -> 16 raincloud PDFs, `distribution_<3|20>km_<city>_<pollutant>.pdf` | Rewritten on 26 November 2026: five education groups, weighted half-violins and boxes; the 20 km files lost their `_3km_..._v2` names. Render and review; the 30 September match no longer applies. |
| [scripts/tables_images/specification_sensitivity/figure_resolution_sensitivity.R](../../scripts/tables_images/specification_sensitivity/figure_resolution_sensitivity.R) | optional analysis; **unverified** | Targets: `resolution_figures` (specification graph; one target per 3 km variant). | `Rscript scripts/tables_images/specification_sensitivity/figure_resolution_sensitivity.R`<br>Completed runs of the variants in resolution_figure_specifications. | Completed robustness estimates -> PDFs and review packets | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/tables_images/specification_sensitivity/figure_resolution_review.R](../../scripts/tables_images/specification_sensitivity/figure_resolution_review.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/tables_images/specification_sensitivity/figure_resolution_review.R`<br>Completed 3 km and 20 km multicity products and frozen resolution inputs. | Frozen inputs and saved multicity tables -> review CSVs and PDFs (IT reading, schooling ties, Santiago composition, monitoring by support, 3 km vs 20 km) | Estimates nothing; verify against the saved multicity tables. |
| [scripts/tables_images/specification_sensitivity/figure_design_a_grid.R](../../scripts/tables_images/specification_sensitivity/figure_design_a_grid.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/tables_images/specification_sensitivity/figure_design_a_grid.R`<br>Completed Design A grid and variance decomposition. | Design A grid tables and variance shares -> by-exponent (1, 2, 3, 5), by-support, exponent 2-vs-1 by support, sample, 3 km decomposition (change and level scales) and variance figures | Estimates nothing; verify against the saved grid tables. |
| [scripts/tables_images/specification_sensitivity/table_specification_descriptives.R](../../scripts/tables_images/specification_sensitivity/table_specification_descriptives.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/tables_images/specification_sensitivity/table_specification_descriptives.R`<br>Completed specification panel and variance decomposition. | Specification panel and variance shares -> overall, by-choice, by-level and equal-weighted cross-city descriptive CSV and LaTeX tables | Estimates nothing; rerun after expanding the IDW exponent grid. |
| [scripts/tables_images/specification_sensitivity/figure_station_sets.R](../../scripts/tables_images/specification_sensitivity/figure_station_sets.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/tables_images/specification_sensitivity/figure_station_sets.R`<br>Completed station-set IDW and Design A runs. | Station table, station-set and default Design A tables, frozen geography -> station maps, 3 vs 20 km and finest-support figures, comparison table | Estimates nothing; verify against the saved station-set tables. |
| [scripts/tables_images/specification_sensitivity/figure_support_variance.R](../../scripts/tables_images/specification_sensitivity/figure_support_variance.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/tables_images/specification_sensitivity/figure_support_variance.R`<br>Completed specification panel and 3/20 km robustness runs. | Specification panel and paired differences -> support table, summary and variance-lost figure | Estimates nothing; verify against the saved panel. |
| [scripts/tables_images/monitoring/figure_station_scatter.R](../../scripts/tables_images/monitoring/figure_station_scatter.R) | manuscript; **maintained** | Targets: `figure_station_scatter` | `Rscript scripts/tables_images/monitoring/figure_station_scatter.R`<br>Declared input files must already exist. | Station socioeconomic tables -> monitoring PDFs | Isolated manual/targets rendering matches all 28 preserved figures on 30 September 2026. Review socioeconomic context and schooling units separately. |
| [scripts/tables_images/temporal/figure_station_temporal.R](../../scripts/tables_images/temporal/figure_station_temporal.R) | manuscript; **maintained** | Targets: `figure_station_temporal` | `Rscript scripts/tables_images/temporal/figure_station_temporal.R`<br>Declared input files must already exist. | Current observed city-hour checkpoints -> five appendix PDFs | Station-only replacement implemented on 5 October 2026; changed station membership, episode counts and captions require current-input review. The 30 September ten-figure comparison is historical evidence for the superseded input route. |
| [scripts/tables_images/not_in_paper/supporting/figure_stations_on_metro_area.R](../../scripts/tables_images/not_in_paper/supporting/figure_stations_on_metro_area.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/tables_images/not_in_paper/supporting/figure_stations_on_metro_area.R`<br>Self-contained HTML needs pandoc, bundled with RStudio. | CDMX metro municipalities, buffer stations and standardized panel -> two interactive station HTML widgets | Ran on 18 November 2026; review the maps. |
| [scripts/tables_images/not_in_paper/supporting/figure_study_area_maps.R](../../scripts/tables_images/not_in_paper/supporting/figure_study_area_maps.R) | optional analysis; **unverified** | Outside manuscript targets: optional scientific question. | `Rscript scripts/tables_images/not_in_paper/supporting/figure_study_area_maps.R`<br>Context geography; terrain tiles may require networking. | Context geography and optional terrain tiles -> context maps | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/tables_images/exposure/generate_exposure_plots.R](../../scripts/tables_images/exposure/generate_exposure_plots.R) | manuscript; **maintained** | Targets: `generate_exposure_plots` | `Rscript scripts/tables_images/exposure/generate_exposure_plots.R`<br>Declared input files must already exist. | Observed 3 km regressions -> exposure PDFs | The imputed-reading figures moved to figure_exposure_imputed.R and the 5 km figures to robustness/ in November 2026. Isolated rendering and fresh-session execution checked on saved inputs (30 September 2026); review in RStudio and verify fresh upstream results. |
| [scripts/tables_images/robustness/buffer_5km/figure_exposure_5km.R](../../scripts/tables_images/robustness/buffer_5km/figure_exposure_5km.R) | manuscript; **unverified** | Targets: `figure_exposure_5km` | `Rscript scripts/tables_images/robustness/buffer_5km/figure_exposure_5km.R`<br>The tables of estimate_exposure_5km.R. | 5 km regressions -> 18 exposure PDFs in results/figures/robustness/buffer_5km/ | Moved from the exposure recipes in November 2026; verify its outputs match the earlier files. |
| [scripts/tables_images/robustness/education_group3/figure_exposure_group3.R](../../scripts/tables_images/robustness/education_group3/figure_exposure_group3.R) | manuscript; **unverified** | Targets: `figure_exposure_group3` | `Rscript scripts/tables_images/robustness/education_group3/figure_exposure_group3.R`<br>The tables of estimate_exposure_group3.R. | Three-group regressions -> 12 exposure PDFs in results/figures/robustness/education_group3/ | Added in November 2026; not exported to the manuscript. Render and review the figures. |
| [scripts/tables_images/robustness/education_level6/figure_exposure_level6.R](../../scripts/tables_images/robustness/education_level6/figure_exposure_level6.R) | manuscript; **unverified** | Targets: `figure_exposure_level6` | `Rscript scripts/tables_images/robustness/education_level6/figure_exposure_level6.R`<br>The tables of estimate_exposure_level6.R. | Six-level regressions -> 12 exposure PDFs in results/figures/robustness/education_level6/ | Added on 26 November 2026; not exported to the manuscript. Render and review the figures. |
| [scripts/tables_images/monitoring/plot_station_monitoring_figures.R](../../scripts/tables_images/monitoring/plot_station_monitoring_figures.R) | manuscript; **maintained** | Targets: `plot_station_monitoring_figures` | `Rscript scripts/tables_images/monitoring/plot_station_monitoring_figures.R`<br>Declared input files must already exist. | Distances, census and station socioeconomic tables -> 24 distance PDFs and 12 station PNGs | Isolated manual/targets rendering matches all 36 preserved figures on 30 September 2026. Review coverage definitions and axes separately. |
| [scripts/tables_images/descriptives/render_census_tables.R](../../scripts/tables_images/descriptives/render_census_tables.R) | manuscript; **maintained** | Targets: `render_census_tables` | `Rscript scripts/tables_images/descriptives/render_census_tables.R`<br>Declared input files must already exist. | Census and distance-band summaries -> descriptive LaTeX tables | Isolated rendering and fresh-session execution checked on saved inputs (30 September 2026); review in RStudio and verify fresh upstream results. |
| [scripts/tables_images/exposure/render_exposure_tables.R](../../scripts/tables_images/exposure/render_exposure_tables.R) | manuscript; **maintained** | Targets: `render_exposure_tables` | `Rscript scripts/tables_images/exposure/render_exposure_tables.R`<br>Declared input files must already exist. | Exposure regressions -> education/income LaTeX tables | Isolated rendering and fresh-session execution checked on saved inputs (30 September 2026); review in RStudio and verify fresh upstream results. |
| [scripts/tables_images/descriptives/render_missing_tables.R](../../scripts/tables_images/descriptives/render_missing_tables.R) | manuscript; **maintained** | Targets: `render_missing_tables` | `Rscript scripts/tables_images/descriptives/render_missing_tables.R`<br>Declared input files must already exist. | Missingness and education availability -> LaTeX tables | Isolated rendering and fresh-session execution checked on saved inputs (30 September 2026); review in RStudio and verify fresh upstream results. |
| [scripts/tables_images/descriptives/render_station_tables.R](../../scripts/tables_images/descriptives/render_station_tables.R) | manuscript; **maintained** | Targets: `render_station_tables` | `Rscript scripts/tables_images/descriptives/render_station_tables.R`<br>Declared input files must already exist. | Counts, WHO, thresholds -> station/threshold LaTeX tables | Isolated rendering and fresh-session execution checked on saved inputs (30 September 2026); review in RStudio and verify fresh upstream results. |
| [scripts/process_data/not_in_paper/legacy_validation/bogota_report.qmd](../../scripts/process_data/not_in_paper/legacy_validation/bogota_report.qmd) | legacy validation; **unverified** | Outside manuscript targets: separate historical comparison. | `quarto render scripts/process_data/not_in_paper/legacy_validation/bogota_report.qmd`<br>Matching preserved legacy inputs, comparison configuration and producer outputs. | Existing comparison products and matching cfg -> self-contained HTML | Verify execution and scientific parity independently; preserve the specification. |
| [scripts/process_data/not_in_paper/legacy_validation/prepare_bogota_2005_inputs.R](../../scripts/process_data/not_in_paper/legacy_validation/prepare_bogota_2005_inputs.R) | legacy validation; **unverified** | Outside manuscript targets: first step of the legacy validation, before compare_bogota.R. | `Rscript scripts/process_data/not_in_paper/legacy_validation/prepare_bogota_2005_inputs.R`<br>Preserved 2005 geography, extended 2005 census, station locations and metadata. | Bogotá preserved 2005 sources -> interim 2005 metropolitan area, its stations and the extended 2005 census; processed `distances_matrices/bogota_2005/` | Moved from the Bogotá processing recipe in November 2026; verify it reproduces the earlier files. |
| [scripts/process_data/not_in_paper/santiago_2024/process_santiago_2024_data.R](../../scripts/process_data/not_in_paper/santiago_2024/process_santiago_2024_data.R) | optional analysis; **unverified** | Outside manuscript targets: Santiago with the 2024 census communes, first of three steps. | `Rscript scripts/process_data/not_in_paper/santiago_2024/process_santiago_2024_data.R`<br>Preserved 2024 census cartography and the 2024 census archive. | Santiago 2024 preserved sources -> interim 2024 communes and the 2024 census | Moved from the Santiago processing recipe in November 2026; verify it reproduces the earlier files. Retain the deferred 2024 population/geography task above. |
| [scripts/process_data/not_in_paper/santiago_2024/estimate_santiago_2024_exposure.R](../../scripts/process_data/not_in_paper/santiago_2024/estimate_santiago_2024_exposure.R) | optional analysis; **unverified** | Outside manuscript targets: second of the three Santiago 2024 steps. | `Rscript scripts/process_data/not_in_paper/santiago_2024/estimate_santiago_2024_exposure.R`<br>The 2024 station selection, the cleaned Santiago panel and the outputs of process_santiago_2024_data.R. | 2024 communes, stations, census and cleaned panel -> santiago_2024 distances, IDW families (3/5 km) and education and coverage tables in data/processed/idw_regressions/santiago_2024/ | Moved from the distance, IDW and exposure recipes in November 2026, without the unread 20 km IDW and individual regression; verify its rows match the earlier shared tables. |
| [scripts/tables_images/not_in_paper/santiago_2024/figure_santiago_2024_exposure.R](../../scripts/tables_images/not_in_paper/santiago_2024/figure_santiago_2024_exposure.R) | optional analysis; **unverified** | Outside manuscript targets: last of the three Santiago 2024 steps. | `Rscript scripts/tables_images/not_in_paper/santiago_2024/figure_santiago_2024_exposure.R`<br>The tables of estimate_santiago_2024_exposure.R. | Santiago 2024 education tables -> six santiago_comuna_2024 PDFs in results/figures/not_in_paper/santiago_2024/ | Moved from generate_exposure_plots.R in November 2026; verify the PDFs match the earlier ones. |
| [scripts/process_data/not_in_paper/legacy_validation/compare_bogota.R](../../scripts/process_data/not_in_paper/legacy_validation/compare_bogota.R) | legacy validation; **unverified** | Outside manuscript targets: separate historical comparison. | `Rscript scripts/process_data/not_in_paper/legacy_validation/compare_bogota.R`<br>Matching preserved legacy inputs, comparison configuration and producer outputs. | Configured legacy/current inputs -> comparison products, the 2005 maps in `data/validation/bogota/maps/` and the report | Verify execution and scientific parity independently; preserve the specification. The maps show the 19 stations with legacy pollution data, matched by name; until November 2026 they took rows 1-19 of the 2005 station layer, which drew BOSA instead of MOVIL 7MA. |
| [scripts/process_data/not_in_paper/legacy_validation/compare_cdmx_raw_ground_stations.R](../../scripts/process_data/not_in_paper/legacy_validation/compare_cdmx_raw_ground_stations.R) | legacy validation; **blocked** | Outside manuscript targets: separate historical comparison. | `Rscript scripts/process_data/not_in_paper/legacy_validation/compare_cdmx_raw_ground_stations.R`<br>Matching preserved legacy inputs, comparison configuration and producer outputs. | Historical CDMX inputs -> station comparison widgets/tables | Resolve historical raw/geographic paths from provenance. |
| [tools/reproduction/check_manuscript.R](../../tools/reproduction/check_manuscript.R) | operational utility; **unverified** | Outside analytical graph: execution/export/verification utility. | `Rscript tools/reproduction/check_manuscript.R doc/paper/paper_draft_part1.tex`<br>Declared input files must already exist. | TeX and manifest -> reference coverage diagnostics | Verify execution and scientific parity independently; preserve the specification. |
| [tools/reproduction/verify.R](../../tools/reproduction/verify.R) | operational utility; **unverified** | Outside analytical graph: execution/export/verification utility. | `Rscript tools/reproduction/verify.R --full`<br>Docker, complete preserved sources, installed dependencies and reviewed baseline. | Candidate, sources, environment and reviewed baseline -> isolated verification report | Verify execution and scientific parity independently; preserve the specification. |
| [tools/reproduction/prepare_baseline.R](../../tools/reproduction/prepare_baseline.R) | operational utility; **maintained** | Outside manuscript: baseline review preparation | `Rscript tools/reproduction/prepare_baseline.R --source data/verification/<run> --destination data/verification/new-baseline-candidate` | An isolated run's registered products and container report | New local snapshot with all human approval flags FALSE; never overwrites a baseline |
| [tools/explore/run_resolution_sensitivity.R](../../tools/explore/run_resolution_sensitivity.R) | operational utility; **unverified** | Outside analytical graph: exploration of undeclared values. | `Rscript tools/explore/run_resolution_sensitivity.R --run-id=<id> --buffer-km=<km> --grouping=<g>`<br>Frozen inputs, or --prepare to rebuild them inside the run root; --declared reruns every declared variant. | Chosen variants -> the same robustness products under data/exploration/<id>/ only | Use for exploration and acceptance runs; never replaces saved results. |
<!-- workflow-inventory:end -->

## Explicit optional command sequences

Use the full script paths from the inventory. These sequences run the optional
workflows, which stay outside the manuscript graph.

- Robustness designs A/B/C: supply reviewed frozen inputs (after the one-time
  build_bogota_localidad_crosswalk.R); run prepare_resolution_inputs.R,
  estimate_resolution_sensitivity.R, then figure_resolution_sensitivity.R. They run every variant declared in
  config/analysis_settings.R; one variant runs with
  `Rscript scripts/run_targets.R resolution_<id>`.
  Never automatically refresh the frozen inputs by invoking manuscript exposure.
  Undeclared values: tools/explore/run_resolution_sensitivity.R.
- Specification sensitivity (primary Design A): after the frozen inputs exist, run
  estimate_idw_specification_grid.R and estimate_design_a_grid.R; after the robustness
  runs, figure_resolution_review.R; then
  build_specification_panel.R, estimate_specification_variance_decomposition.R,
  figure_design_a_grid.R and table_specification_descriptives.R. File map:
  scripts/process_data/specification_sensitivity/README.md.
- Satellite: complete temporal preparation; run process_merra2_panels.R,
  figure_merra2_vs_stations.R and figure_aerosol_composition.R with their extra inputs.
- Context maps: complete city preparation and run figure_study_area_maps.R explicitly.
- Legacy validation: run the selected comparison with matching preserved inputs, then
  render its report. A missing comparison is not evidence of agreement.

## Preserved historical methodological record

The dated material below preserves earlier findings. Its old paths, counts and execution
instructions are historical, not the current inventory or an acceptance claim.

> September 2026 note: [HOW_TO_RUN](../HOW_TO_RUN.md) is the operational source of truth and
> [doc/ai](../ai/README.md) is the shared harness guidance. The dated methodological findings below
> are retained as evidence. Current produced artifacts are tracked by
> `config/paper_artifacts.csv` under `results/figures/` and `results/tables/`; historical paths
> mentioned below do not define the current pipeline.

# What is left to build in this repo

What the manuscript needs from the **default pipeline** (`scripts/process_data/` →
`scripts/tables_images/`), and what the pipeline does not answer for. The legacy track is
mentioned only where it explains why something is absent.

Hand-maintained. Rewritten **31 August 2026**, revised **1 September 2026** against
`doc/paper/paper_draft_part1.tex`. Re-check before acting.

## The manuscript's inventory, re-derived

The `.tex` carries **123 distinct `\includegraphics` paths**, of which **117 are active**
and 6 are commented out. `appendix_distance_computation` is **not** `\input` anywhere, and
there is no `\include`.

**Current manuscript export uses `config/paper_artifacts.csv`.** It maps selected files under
`results/figures/` and `results/tables/` to unchanged manuscript-relative destinations. The
1 September 2026 `results/paper/` arrangement and its path-mapping script are historical
observations, not current instructions. The draft still carries **11 `\input` table targets**
plus `data_appendix`.

Nothing on the figure or table side is outstanding. What remains is in section D: choices
the code cannot make, and prose that disagrees with what the pipeline now computes.

---

## A. Deliberately not produced

The six commented-out `\includegraphics` paths. Three are the Santiago "others" panels
(O3, CO and NO2), whose whole figure block is commented out; three are non-imputed
`plot_quintiles_*` variants superseded by the `_imp` family. If the coauthors reinstate
the quintile ones the `_imp` chain already covers them; the O3/CO/NO2 ones would need the
interpolation widened past PM.

## B. Tables

**Eleven of the manuscript's twelve tables are now produced by code** and `\input` from
`results/paper/tables/`. Every fragment is a bare `tabular`; the manuscript keeps its own
float, caption and label.

| Table | Producer |
|---|---|
| `table_census_coverage`, `table_descriptives_a`, `table_descriptives_b` | `render_census_tables.R` |
| `stations_by_pollutant_2023`, `table_days_above_thresholds`, `table_avg_hours_above_thresholds` | `render_station_tables.R` |
| `missing_by_education_quintile_2023` | `render_missing_tables.R` |
| the four exposure-by-group tables | `render_exposure_tables.R` |

The twelfth, the WHO interim-target values, stays hardcoded in the `.tex`: it is a table
of definitional constants, not a result. `data_appendix` is hand-maintained prose and is
not a code target either.

Three things to know about the tables that were hardcoded until 1 September 2026 and now
come from the pipeline.

First, the **station counts** rose sharply against the published table (Bogotá 19 → 48
PM10, CDMX 23 → 32, São Paulo 29 → 28), because the metro station universe changed.

Second, **data availability is now reported by education level**, with the person-level
method the paper describes (November 2026). Every cell is filled, and availability rises
mildly with education (Mexico City PM10: 0.53 for None, 0.62 for Graduate). The earlier
nearest-unit quintile table left Santiago's Q1 empty (§D.3). The `.tex` keeps the
manuscript's `missing_by_education_quintile_2023` name until the prose changes.

Third, the **two income tables can no longer be cut in deciles for both cities** — CDMX is
estimated in quintiles (§D.5). The tables print Mexico City Q1–Q5 and São Paulo D1–D10 in
one tabular, and their captions say so. The body prose has not been updated to match.

Two things to know about the descriptive tables. First, they are computed from the
individual census, so the population row is the whole resident population; the published
version's density rows are not reproduced as printed, because the published "average
population density" was computed as total population times the mean of 1/area, which is
not a density and grows with the number of units. This repo reports mean(population/area).
Second, the row set differs by city because the censuses do: Bogotá's canonical census
carries no household-head or ethnicity variable, so the published "Share of HH women" and
"Share of black" rows have no counterpart, and Santiago's age comes from its raw column.

## C. Kept but not cited

The 5 km exposure figures, the PM2.5 twins of the station-distance panels, and the other
uncited figure families stay under the repo's own names as appendix and slide material.

## D. Carried-forward items

0. **The published density rows are wrong.** See §B: the "average population density" row
   of the two descriptive tables was computed as total population times the mean of 1/area.
   Demonstrated in `doc/audits/census_processing/`, and it explains why those cells grow
   with the radius while the total density falls. The new producer computes the mean of
   the units' own densities.
1. **The IDW stage now computes a 20 km buffer.** `estimate_idw.R` runs
   `buffers_km <- c(3, 5, 20)`. Only the exposure density figures use 20 km, so no
   regression is estimated on it and `estimate_exposure.R` keeps its own `c(3L, 5L)`.
   The 20 km pass is the slow one: Bogotá's 57,032 units against 58 stations at 8,760
   hours dominates the stage's runtime.

   `figure_exposure_by_quintile.R` was retired rather than repaired. Both of its modes
   read artifact names this repo no longer writes, its regression figures were already
   superseded by `generate_exposure_plots.R`, and the densities it was meant to draw now
   come from `figure_quintile_kernel_distributions.R`. The 30 September reader revision
   replaces its artifact-path helper with explicit paths and separately computed weights;
   saved filenames and rendered figures match the preserved implementation.
2. **The imputed specification is built for 2023 only.** The estimator fits one OLS per
   station per pollutant per year, and the cleaned panels run from 2000, so imputing
   every year is hours of fitting for results the manuscript never reports.
   `impute_missing_hourly.R` therefore passes `years = 2023L`. Widen it if another year
   is ever needed. The imputed panels are written to `data/processed/imputed_ols/` and
   the fitted values for the diagnostics figures alongside them, as
   `<city>_imputed_predictions.parquet`.

   Two things worth recording about the result. The model tracks the observed series
   closely: on Santiago's observed hours the correlation between prediction and reading
   is 0.93 for both pollutants. And the paper's claim that the imputed results are
   qualitatively similar holds — across the 80 education-gap estimates at 3 km, the
   observed and imputed specifications agree in sign 80 times out of 80, and the two
   sets of point estimates correlate at 0.995.
3. **Resolved by the November 2026 availability table (by education level, person-level
   method); kept for the prose.** Santiago has no monitoring station in the lowest
   education quintile. With the 2017
   zonas censales, quintile 1 is empty in the availability table. Substantive, not a bug.
   Since 1 September 2026 the manuscript prints this: `table_share_missings` is now
   `\input` from the pipeline and shows `--` in Santiago's Q1 cell. **The surrounding
   prose still does not explain it**, which is now a visible gap rather than a latent one.
4. **The manuscript's prose disagrees with the census coverage table** on the geographic
   unit for three cities: Bogotá is 2018 census tracts here versus 2005 localities in the
   text, Mexico City has 63 municipalities versus 76, and Santiago is 1,654 zonas censales
   versus 384 census tracts. The vintages the pipeline uses are the current ones; the text
   needs updating, not the code.
5. **Mexico City income is estimated in quintiles, not deciles.** 63 municipalities leave
   too few clusters to identify ten coefficients. The two appendix tables were fixed on
   1 September 2026 — they now print Mexico City in quintiles and São Paulo in deciles,
   and their captions and notes say why. **Five prose locations and one figure caption
   still say deciles** (`\ref{figure_exposure_it1_decile}` and the paragraphs around
   lines 630, 637 and 716 of `paper_draft_part1.tex`).
6. **`doc/audits/` is stale in two places.** The São Paulo duplicate-station finding is
   fixed (`sp_process_stations_data_to_parquet()` now hard-stops if a station name carries
   more than one CETESB code, and the rebuilt panel has no duplicate station-hours), and
   the Bogotá geo-id and CDMX cluster-count findings are closed.
