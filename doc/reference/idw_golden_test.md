# The IDW golden-value test, worked by hand

*What `tests/testthat/` proves, on a 3-station toy small enough that every number
can be checked with a pencil. Read this alongside the suite; if the estimator ever
changes, the fixture, the tests, and this page change together.*

Date: August 2026 · Author: Marcos Paulo (initial draft by Claude Code)

---

## 1. The estimator under test

For geographic unit $g$, hour $t$, and one pollutant, the exposure estimate is the
missingness-aware inverse-distance weighted mean over stations $s$:

$$
y_{g,t} \;=\;
\frac{\sum_s w_{gs}\, B_{gs}\, C_{st}\, p_{st}}
     {\sum_s w_{gs}\, B_{gs}\, C_{st}},
\qquad w_{gs} = d_{gs}^{-1}
$$

- $B_{gs} = \mathbf{1}\{0 < d_{gs} \le 3\text{ km}\}$ — the buffer. Pairs with
  $d = 0$ are **excluded and reported** (paper footnote), never silently dropped.
- $C_{st} = \mathbf{1}\{p_{st} \text{ is observed}\}$ — a station with a missing
  reading leaves **both** numerator and denominator for that hour: the weights of
  the surviving stations re-normalize.

Annual quantities use only *defined* geo-hours $H_g$ (hours with $\ge 1$
contributing station):

$$
\bar{y}_g = \frac{1}{|H_g|}\sum_{t \in H_g} y_{g,t},
\qquad
N^{(k)}_g = \sum_{t \in H_g} \mathbf{1}\{y_{g,t} \ge \theta_k\},
\qquad
\theta^{\text{PM10}} = (150,\, 100,\, 75,\, 50)
$$

Equal-population grouping sorts by (value, geo_id, row order) — fully deterministic
ties — and assigns group $k$ when $(k-1)/n < F_i \le k/n$, with $F_i$ the
cumulative population-weight share.

## 2. The problem set

**Distances** (km) and implied weights $w = 1/d$, buffer $B$ at 3 km:

| pair  | $d$ | $B$ | $w$  | note                         |
|-------|-----|-----|------|------------------------------|
| g1–s1 | 1   | 1   | 1    |                              |
| g1–s2 | 2   | 1   | 1/2  |                              |
| g1–s3 | 4   | 0   | —    | outside buffer               |
| g2–s1 | 1   | 1   | 1    |                              |
| g2–s2 | 1   | 1   | 1    |                              |
| g2–s3 | 2   | 1   | 1/2  |                              |
| g3–s1 | 0   | 0   | —    | $d = 0$: excluded, reported  |

**PM10 readings** ($C = 0$ for NA):

| hour | s1 | s2 | s3  |
|------|----|----|-----|
| h0   | 60 | 120| 300 |
| h1   | 40 | NA | 60  |
| h2   | NA | NA | NA  |

**Census** (for geo-level grouping): g1 (n = 100), g2 (n = 200), g3 (n = 50).

**Questions.** (a) Hourly IDW for every geo-hour. (b) Annual means and hour
counts. (c) WHO interim-target counts. (d) What happens to g3 and to h2?
(e) Assign 2 equal-population groups from values (1, 2, 3) with weights (2, 1, 1).

## 3. Solutions

**(a) Hourly.** g1 sees {s1, s2}; g2 sees {s1, s2, s3}:

$$
y_{g1,h0} = \frac{60\cdot 1 + 120\cdot \tfrac12}{1 + \tfrac12}
          = \frac{120}{1.5} = 80,
\qquad
y_{g2,h0} = \frac{60 + 120 + 300\cdot \tfrac12}{1 + 1 + \tfrac12}
          = \frac{330}{2.5} = 132
$$

At h1, s2 is missing, so the denominators shrink — this is the re-normalization:

$$
y_{g1,h1} = \frac{40}{1} = 40,
\qquad
y_{g2,h1} = \frac{40 + 60\cdot \tfrac12}{1 + \tfrac12}
          = \frac{70}{1.5} \approx 46.67
$$

**(b) Annual.** h2 has no observed station, so $|H_{g1}| = |H_{g2}| = 2$:

$$
\bar{y}_{g1} = \frac{80 + 40}{2} = 60,
\qquad
\bar{y}_{g2} = \frac{132 + 46.67}{2} \approx 89.33
$$

**(c) WHO counts** (150 / 100 / 75 / 50, counted with $\ge$):

| geo | hours   | it1 | it2 | it3 | it4 |
|-----|---------|-----|-----|-----|-----|
| g1  | 80, 40  | 0   | 0   | 1   | 1   |
| g2  | 132, 47 | 0   | 1   | 1   | 1   |

**(d) Edge cases.** g3's only pair has $d = 0$ → excluded (with a diagnostic
message) → g3 is **absent** from the output. h2 is all-missing → **no geo-hour
row**, so it inflates neither the mean nor the hour count.

**(e) Grouping.** Sorted cumulative shares: $F = (2/4,\ 3/4,\ 4/4)$. The 0.5 edge
satisfies $F_1 \le 0.5$, so the cut falls after the first row: groups **(1, 2,
2)**. Without weights the split would be (1, 1, 2) — the expansion weight moves
the boundary, which is why the quintiles are population-equal, not count-equal.
The suite also checks: exact fifths for unweighted values 1–10; a tie block split
by geo_id order (six units tied at the cut → {a,b,c,d} vs {e,f,g,h}), invariant
to input row order (`set.seed(20260808)`); NA value or weight → NA group, with
the weight totals computed on valid rows only.

## 4. The run

`Rscript tests/testthat.R` (first run needs network once: DuckDB fetches its ICU
extension). Output from the run of 2026-08-10:

```text
assign-socio-group: .......
idw-exposure-golden:
[toy] Starting DuckDB engine ...
[toy] Loading and normalizing distances ...
[toy] Distance table: 2 geo unit(s), 3 station(s).
[toy] Station overlap: 3 of 3 pollution station(s) overlap distance matrix.
[toy] Processing 1 year(s).
[toy] Year 2023 ...
[toy] Census match: 2 of 2 exposure geo unit(s) matched (0 unmatched).
...............

══ DONE ═══════════════════════════════════════════════════════════════════
```

How to read it: the summary reporter prints **one dot per expectation** —
7 for the five grouping tests, 15 for the integration test (14 assertions plus
the `expect_message` itself). Nothing after `DONE` means zero failures and zero
skips. Three things worth noticing:

- The breadcrumbs are soft checks in themselves: "2 geo unit(s)" because g3 was
  already filtered out; "3 of 3" because even out-of-buffer s3 stays in the
  matrix (it serves g2).
- The $d = 0$ diagnostic does **not** appear in the console: `expect_message(...,
  "excluded")` consumes the matching message — that *is* the assertion. Its
  absence from the log plus a green dot proves the footnote behavior fired.
- No results file survives: outputs are written to R's per-session tempdir and
  verified there (the last assertion re-reads the Parquet checkpoint from disk),
  then deleted on exit. Tests leave no trace in `data/`.

To inspect the toy artefacts by hand, source `tests/testthat/helper-fixtures.R`,
call `make_toy_fixture(<dir>)`, and run `aggregate_idw_exposure()` with
`out_dir = <dir>` — the same arguments as in
`tests/testthat/test-idw-exposure-golden.R`.

## 5. What has been verified, and how

- 2026-08-08 — golden numbers re-derived independently by simulating the
  estimator's SQL (CTEs `h` → `hr_geo` → annual sums) in `data.table`; the five
  grouping scenarios run against the real `assign_socio_group()`. All matched.
- 2026-08-10 — full suite run locally (macOS, R + arrow/duckdb/testthat):
  22 expectations, 0 failures.

## 6. The same problem with exponent 2 (specification sensitivity only)

The manuscript uses $w = d^{-1}$. The specification-sensitivity analysis also uses
$w = d^{-2}$, which gives nearer stations more weight. The buffer is unchanged, so the
same pairs are eligible and the same hours are defined; only the weights move:

| pair  | $d$ | $w = d^{-2}$ |
|-------|-----|--------------|
| g1–s1 | 1   | 1            |
| g1–s2 | 2   | 1/4          |
| g2–s1 | 1   | 1            |
| g2–s2 | 1   | 1            |
| g2–s3 | 2   | 1/4          |

$$
y_{g1,h0} = \frac{60 + 120/4}{1.25} = 72, \qquad y_{g1,h1} = 40, \qquad \bar{y}_{g1} = 56
$$

$$
y_{g2,h0} = \frac{60 + 120 + 300/4}{2.25} = 113.\overline{3}, \qquad
y_{g2,h1} = \frac{40 + 60/4}{1.25} = 44, \qquad \bar{y}_{g2} = 78.\overline{6}
$$

Threshold counts become (0, 0, 0, 1) for g1, because 72 no longer reaches 75, and stay
(0, 1, 1, 1) for g2. Two hours remain defined for each unit. A unit served by one station
gets that station's reading under any exponent, because a single weight cancels. In
floating point, $(v \cdot w)/w$ can differ from $v$ by one rounding step; that matters only
for a reading exactly at a threshold, which is then counted or not depending on $w$ (see
the threshold-ties tables of the specification-sensitivity guide).
`tests/testthat/test-idw-exposure-golden.R` checks these values (October 2026).

## 7. From exposure to group gaps: the tables

**Question.** IDW estimates exposure for places, but the paper compares people. Which
tables connect the two, and where does each grouping come from?

`run_idw_city()` writes two files for each city and buffer and assigns no group:

| File | One row per | Columns |
|---|---|---|
| `<city>_<b>km_idw_exposure.parquet` | unit and year | `geo_id`, `year`, `avg_*`, `total_hrs_*`, `hrs_d_*_it1` … `it4` |
| `<city>_indiv_groups.parquet` | adult (25+), in census order | every census column, including `edu_level` and `income` |

**Exposure file** of the toy above (PM2.5 columns omitted):

| geo_id | year | avg_pm10 | total_hrs_pm10 | hrs_d_pm10_it1 … it4 |
|---|---|---|---|---|
| g1 | 2023 | 60.00 | 2 | 0, 0, 1, 1 |
| g2 | 2023 | 89.33 | 2 | 0, 1, 1, 1 |

**Adults file**, six adults with person weight 1:

| person | geo_id | educ_years | edu_level | income |
|---|---|---|---|---|
| p1 | g1 | 0 | 1 | 300 |
| p2 | g1 | 12 | 3 | 100 |
| p3 | g1 | 17 | 5 | 900 |
| p4 | g2 | 9 | 2 | 200 |
| p5 | g2 | 12 | 3 | 1200 |
| p6 | g2 | 19 | 6 | 400 |

**Groups are formed by the recipe that uses them.** `estimate_exposure.R` maps the levels
to the five groups with `education_group5_of_level`, which merges levels 5 and 6: p1–p6
fall in groups 1, 3, 5, 2, 3, 5. Income has no census level, so the recipe ranks it with
`assign_socio_group()`. In income order (p2, p4, p1, p6, p3, p5) the cumulative shares are
1/6 … 6/6, so the income quintiles of p1–p6 are 3, 1, 5, 2, 5, 4. The legacy validation and
the specification exercise cut the schooling quintile `edu_quintile` from `educ_years` in
the same way: 1, 3, 5, 2, 4, 5. p2 and p5 both have 12 years but fall in quintiles 3 and 4,
split by `geo_id`; a level has no such tie.

**Cells and weights.** `run_city_exposure()` joins the exposure by `geo_id`, collapses the
adults to unit-by-group cells and weights each cell by its share of its group:

| geo_id | edu_group5 | geo_population | avg_pm10 | weight |
|---|---|---|---|---|
| g1 | 1 None | 1 | 60.00 | 1 |
| g1 | 3 Secondary | 1 | 60.00 | 0.5 |
| g1 | 5 Bachelor's or more | 1 | 60.00 | 0.5 |
| g2 | 2 Below secondary | 1 | 89.33 | 1 |
| g2 | 3 Secondary | 1 | 89.33 | 0.5 |
| g2 | 5 Bachelor's or more | 1 | 89.33 | 0.5 |

**Expected result.** The group means are 60.00 (None), 89.33 (Below secondary) and
(60.00 + 89.33) / 2 = 74.67 (Secondary, and Bachelor's or more). With Bachelor's or more as
the reference, the None gap is 60.00 − 74.67 = −14.67 µg/m³. Everyone in a unit shares its
exposure, so a gap comes only from where each group lives.

**Row order decides ties at a cut.** `assign_socio_group()` sorts by the value, then
`geo_id`, then the order of the rows it receives. The adults file keeps the census order,
so ranking it before any other sort reproduces the cut the IDW stage made until 29 November
2026. The last test of `tests/testthat/test-idw-exposure-golden.R` checks both: the groups
cut from the written adults equal the old cut, and ranking income after an education sort
moves two people tied at a cut.
