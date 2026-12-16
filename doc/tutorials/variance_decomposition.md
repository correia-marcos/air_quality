# Variance decomposition of specification sensitivity, worked by hand

*How `estimate_specification_variance_decomposition.R` attributes the spread of Design A
education gaps to each analytical choice, on an 8-specification toy grid small enough to
check every number with a pencil. If the procedure changes, this page and its test change
together.*

Navigation:

- Need the full specification-sensitivity study? Read the [specification-sensitivity guide](../guides/specification-sensitivity.md)
- Want the other worked-by-hand method checks? See [IDW exposure](idw_golden_test.md) and [outlier cleaning](outlier_cleaning.md)
- Unsure about a repository term? Check the [glossary](../reference/glossary.md)
- Feeling lost? Go back to the [documentation index](../README.md)

Date: December 2026 · Author: Marcos Paulo

---

## 1. The scientific question

In the optional specification-sensitivity study, Design A estimates the lowest-minus-highest
education exposure gap $g$ across every combination of four analytical choices within each
city and outcome:

1. **Geographic support (`level`)** — which census polygon level averages fine-unit exposure;
2. **Education grouping (`grouping`)** — how adults aged 25+ are grouped;
3. **IDW buffer (`buffer_km`)** — maximum station eligibility radius;
4. **IDW exponent (`distance_power`)** — inverse-distance weighting power $w = d^{-p}$.

Across 14,400 specifications in Bogotá, Santiago, and São Paulo, some gaps vary widely while
others barely move. Which choice drives that spread — and when does one choice matter only
in combination with another?

**How the variance decomposition measures each choice.**
[`specification_variance_decomposition()`](../../src/general_utilities/process_data/specification_sensitivity/specification_panel.R)
(called by
[`estimate_specification_variance_decomposition.R`](../../scripts/process_data/specification_sensitivity/estimate_specification_variance_decomposition.R))
works on one city-outcome's **complete grid**: every combination of the chosen values of
each factor $f$ (say $L_f$ values of choice $f$) appears exactly once, giving
$N = \prod_f L_f$ rows. Let $g_i$ be the gap in specification $i$ and
$\bar{g} = \frac{1}{N}\sum_{i=1}^{N} g_i$ be the grand mean across all $N$ rows.

The function fits a saturated factorial ANOVA (`stats::aov()` with all main effects and
interactions), which computes the exact functional-ANOVA (Sobol) split in four steps:

1. **Total spread ($SS_{\text{total}}$).** Measure how much the gap varies around the grand
   mean across all $N$ specifications:

   $$SS_{\text{total}} \;=\; \sum_{i=1}^{N} (g_i - \bar{g})^2.$$

   *(Dividing every sum of squares by $N$ gives variances instead of sums of squares; the
   $1/N$ cancels in every ratio, so variance shares and sum-of-squares shares are
   identical.)*

2. **Main effect of one choice ($SS_f$).** Hold choice $f$ fixed at one value $v$ (for
   example, `level = fine`) and average the gap over all $n_f = N / L_f$ rows that share
   $f = v$ to obtain the marginal mean $\bar{g}_{f=v}$. The **main effect** of value $v$ is
   how far that marginal mean sits from the grand mean, $\alpha_{f=v} = \bar{g}_{f=v} - \bar{g}$.
   Squaring and summing over all $N$ rows gives choice $f$'s main-effect sum of squares:

   $$SS_f \;=\; \sum_{v} n_f\,(\bar{g}_{f=v} - \bar{g})^2 \;=\; \sum_{v} n_f\,\alpha_{f=v}^2.$$

3. **Interactions between choices ($SS_{f:f'}$, and higher-order terms).** Two choices $f$
   and $f'$ interact when changing $f$ moves the gap differently depending on the value of
   $f'$. For each pair of values $(v, w)$ of $(f, f')$, average the gap over all
   $n_{f,f'} = N / (L_f L_{f'})$ rows in that cell to obtain the cell mean $\bar{g}_{v,w}$,
   then subtract what the grand mean plus the two separate main effects predict:

   $$\delta_{v,w} \;=\; \bar{g}_{v,w} - \bigl(\bar{g} + \alpha_{f=v} + \alpha_{f'=w}\bigr).$$

   Squaring and summing over all $N$ rows gives the two-way interaction sum of squares:

   $$SS_{f:f'} \;=\; \sum_{v, w} n_{f,f'}\,\delta_{v,w}^2.$$

   Three-way (and, with four choices, four-way) interactions follow the same rule: take the
   cell mean and subtract the grand mean plus every lower-order effect nested inside it.
   Because the grid is complete and balanced, all main effects and interactions are mutually
   orthogonal and sum back to $SS_{\text{total}}$ with zero residual:

   $$\sum_{T} SS_T \;=\; SS_{\text{total}}.$$

4. **First-order and total variance shares ($S_f$ and $S_{T,f}$).** Divide each term $T$ by
   $SS_{\text{total}}$ to obtain its variance share $s_T = SS_T / SS_{\text{total}}$, then
   summarize each choice $f$ with two indices:

   - **First-order share ($S_f = SS_f / SS_{\text{total}}$):** the fraction of total gap
     variance explained by choice $f$ acting alone (additively). Because interactions are
     omitted, $\sum_f S_f \le 1$.
   - **Total share ($S_{T,f} = \sum_{T \ni f} SS_T / SS_{\text{total}}$):** choice $f$'s
     main effect plus every interaction term $T$ that contains $f$. Because a shared
     interaction such as `buffer_km:distance_power` enters both factors' total shares,
     $\sum_f S_{T,f} \ge 1$ whenever interactions are nonzero, and the difference
     $S_{T,f} - S_f$ measures how much choice $f$'s effect depends on other choices.

**Three rules of interpretation:**

1. **No $p$-values or confidence intervals.** The rows are deterministic transformations of
   the same residents and monitoring stations, not independent draws from a population.
2. **Complete grid required.** If any cell is missing or non-finite, sequential sums of
   squares depend on factor order, so `specification_variance_decomposition()` refuses the
   grid with an error.
3. **Shares describe the chosen grid.** Every grid point carries equal weight. Adding more
   values in one region of a choice (for example, adding very small buffers where few
   stations fall in range) changes the shares — which is why the script reports both
   `all_buffers` (1–20 km) and `buffers_3km_or_more` (3–20 km).

---

## 2. The problem set

Consider a single city and outcome evaluated on a balanced $2 \times 2 \times 2$ grid of
**8 specifications** across three choices:

- `level`: `fine` or `coarse`;
- `buffer_km`: `3` or `10` km;
- `distance_power`: `1` or `2`.

Suppose `level` shifts the gap by $+3$ at `fine` and $-3$ at `coarse` regardless of buffer
or exponent (a pure main effect). Meanwhile, at `3` km each unit sees one station so the
exponent does nothing (baseline 10 under both `p = 1` and `p = 2`); at `10` km multiple
stations enter, so `p = 1` smooths the gap down to 6 while `p = 2` concentrates weight back
on the nearest station and restores 10 (an interaction between buffer and exponent):

| Spec | `level` | `buffer_km` | `distance_power` | Gap $g$ |
|---:|---|---:|---:|---:|
| 1 | `fine` | 3 | 1 | 13 |
| 2 | `fine` | 3 | 2 | 13 |
| 3 | `fine` | 10 | 1 | 9 |
| 4 | `fine` | 10 | 2 | 13 |
| 5 | `coarse` | 3 | 1 | 7 |
| 6 | `coarse` | 3 | 2 | 7 |
| 7 | `coarse` | 10 | 1 | 3 |
| 8 | `coarse` | 10 | 2 | 7 |

**Questions.**

- (a) Compute the grand mean $\bar{g}$ and total sum of squares $SS_{\text{total}}$.
- (b) Compute the main-effect sum of squares and first-order share $S_f$ for each of the
  three choices.
- (c) Compute every interaction sum of squares, verify that all terms sum to
  $SS_{\text{total}}$, and compute each choice's total share $S_{T,f}$. Why do first-order
  shares sum below 1 while total shares sum above 1?
- (d) What happens if row 8 is dropped, or if the factor order passed to the function is
  reversed?

---

## 3. Solutions

**(a) Grand mean and total sum of squares.**

$$\bar{g} \;=\; \frac{13 + 13 + 9 + 13 + 7 + 7 + 3 + 7}{8} \;=\; \frac{72}{8} \;=\; 9.$$

The eight deviations $g_i - \bar{g}$ are $(+4,\, +4,\, 0,\, +4,\, -2,\, -2,\, -6,\, -2)$, so

$$SS_{\text{total}} \;=\; 4^2 + 4^2 + 0^2 + 4^2 + (-2)^2 + (-2)^2 + (-6)^2 + (-2)^2
\;=\; 16 + 16 + 0 + 16 + 4 + 4 + 36 + 4 \;=\; 96.$$

**(b) Main effects and first-order shares.** Each level of a two-level factor averages over
$n_f = 8 / 2 = 4$ cells (Step 2):

- **`level`:** $\bar{g}_{\text{fine}} = (13 + 13 + 9 + 13)/4 = 12$ ($\alpha_{\text{level}=\text{fine}} = +3$);
  $\bar{g}_{\text{coarse}} = (7 + 7 + 3 + 7)/4 = 6$ ($\alpha_{\text{level}=\text{coarse}} = -3$).

  $$SS_{\text{level}} \;=\; 4\,(+3)^2 + 4\,(-3)^2 \;=\; 72,
  \qquad S_{\text{level}} \;=\; \frac{72}{96} \;=\; \frac{3}{4} \;=\; 0.750.$$

- **`buffer_km`:** $\bar{g}_{3} = (13 + 13 + 7 + 7)/4 = 10$ ($\alpha_{\text{buffer}=3} = +1$);
  $\bar{g}_{10} = (9 + 13 + 3 + 7)/4 = 8$ ($\alpha_{\text{buffer}=10} = -1$).

  $$SS_{\text{buffer}} \;=\; 4\,(+1)^2 + 4\,(-1)^2 \;=\; 8,
  \qquad S_{\text{buffer}} \;=\; \frac{8}{96} \;=\; \frac{1}{12} \;\approx\; 0.0833.$$

- **`distance_power`:** $\bar{g}_{p=1} = (13 + 9 + 7 + 3)/4 = 8$ ($\alpha_{\text{power}=1} = -1$);
  $\bar{g}_{p=2} = (13 + 13 + 7 + 7)/4 = 10$ ($\alpha_{\text{power}=2} = +1$).

  $$SS_{\text{power}} \;=\; 4\,(-1)^2 + 4\,(+1)^2 \;=\; 8,
  \qquad S_{\text{power}} \;=\; \frac{8}{96} \;=\; \frac{1}{12} \;\approx\; 0.0833.$$

**(c) Interactions and total shares.** For each `(buffer_km, distance_power)` pair, average
over `level` ($n_{\text{buffer},\text{power}} = 8 / (2 \times 2) = 2$ cells each) and
subtract the additive prediction $\bar{g} + \alpha_{\text{buffer}=b} + \alpha_{\text{power}=p}$
(Step 3):

| `(buffer_km, distance_power)` | Cell mean $\bar{g}_{b,p}$ | Additive $\bar{g} + \alpha_{\text{buffer}=b} + \alpha_{\text{power}=p}$ | Interaction $\delta_{b,p}$ |
|---|---:|---:|---:|
| `(3, 1)` | 10 | $9 + 1 - 1 = 9$ | $+1$ |
| `(3, 2)` | 10 | $9 + 1 + 1 = 11$ | $-1$ |
| `(10, 1)` | 6 | $9 - 1 - 1 = 7$ | $-1$ |
| `(10, 2)` | 10 | $9 - 1 + 1 = 9$ | $+1$ |

With 2 cells (`fine`, `coarse`) per pair,

$$SS_{\text{buffer:power}} \;=\; 2\,\bigl((+1)^2 + (-1)^2 + (-1)^2 + (+1)^2\bigr) \;=\; 8,
\qquad s_{\text{buffer:power}} \;=\; \frac{8}{96} \;=\; \frac{1}{12} \;\approx\; 0.0833.$$

Because `level` adds $+3$ to `fine` and $-3$ to `coarse` identically in every
`(buffer_km, distance_power)` cell, the remaining three interactions
(`level:buffer_km`, `level:distance_power`, and `level:buffer_km:distance_power`) all have
sum of squares $0$.

Checking the orthogonality identity:

$$SS_{\text{level}} + SS_{\text{buffer}} + SS_{\text{power}} + SS_{\text{buffer:power}}
\;=\; 72 + 8 + 8 + 8 \;=\; 96 \;=\; SS_{\text{total}}, \qquad \text{residual} = 0.$$

Collecting first-order and total shares per choice:

| Choice | First-order share $S_f$ | Interaction share ($S_{T,f} - S_f$) | Total share $S_{T,f}$ |
|---|---:|---:|---:|
| `level` | $3/4 = 0.7500$ | $0$ | $3/4 = 0.7500$ |
| `buffer_km` | $1/12 \approx 0.0833$ | $1/12 \approx 0.0833$ | $1/6 \approx 0.1667$ |
| `distance_power` | $1/12 \approx 0.0833$ | $1/12 \approx 0.0833$ | $1/6 \approx 0.1667$ |
| **Sum across choices** | **$11/12 \approx 0.9167$** | — | **$13/12 \approx 1.0833$** |

The first-order shares sum to $11/12 < 1$ because the $1/12$ `buffer_km:distance_power`
interaction belongs to neither choice alone. The total shares sum to $13/12 > 1$ because that
same $1/12$ interaction is counted in both `buffer_km` and `distance_power`: the gap between
$S_{T,f}$ and $S_f$ immediately flags choices whose effect depends on another choice.

**(d) Missing cell and factor order.** Dropping row 8 leaves 7 of 8 cells;
`specification_variance_decomposition()` stops with `"The grid is incomplete; the
decomposition needs every cell once."` On the complete 8-row grid, reversing the factor order
to `c("distance_power", "buffer_km", "level")` returns the exact same sums of squares and
indices because balanced factorial terms are mutually orthogonal.

---

## 4. In the real data

The 7 December 2026 specification run builds a complete 4-exponent (`{1, 2, 3, 5}`) panel of
**14,400 specifications** across three cities and six outcomes (`avg_pm10`, `avg_pm25`, and
annual hours at or above WHO IT1/IT2 for both pollutants): 1,200 rows per outcome in Bogotá
(5 supports × 6 groupings × 10 buffers × 4 exponents), 720 in Santiago (3 supports), and 480
in São Paulo (2 supports), with 0 dropped buffers and maximum absolute ANOVA residual below
$2 \times 10^{-8}$.

### Equal-weighted cross-city summary (`all_buffers`, 1–20 km)

From `results/tables/specification_sensitivity/panel/specification_descriptives_cross_city.csv`
(18 city-outcome cells, equal weight per cell):

| Choice | Mean first-order share | Median first-order share | Mean total share | Median total share | Mean OAT range (exposure SDs) | Mean conditional median range (exposure SDs) |
|---|---:|---:|---:|---:|---:|---:|
| Geographic support (`level`) | 35.7% | 32.7% | 42.7% | 49.4% | 0.15 | 0.17 |
| Education grouping (`grouping`) | 24.0% | 5.9% | 26.8% | 9.2% | 0.28 | 0.23 |
| IDW buffer (`buffer_km`) | 21.0% | 19.2% | 32.9% | 33.1% | 0.29 | 0.22 |
| IDW exponent (`distance_power`) | 6.2% | 1.9% | 11.3% | 5.7% | 0.01 | 0.06 |

Notice the same interaction mechanism from Section 2: holding the other choices at the 3 km
paper baseline, changing the IDW exponent across $\{1, 2, 3, 5\}$ moves the gap by only
0.01 exposure SDs on average (`OAT`), because few fine units have multiple stations within
3 km. Across the full grid, its conditional median range rises sixfold to 0.06 SDs (0.10 SDs
on IT1 hours) and its mean total share (11.3%) is nearly double its first-order share (6.2%).

### Why cities differ (annual mean PM10, `all_buffers`)

From `results/tables/specification_sensitivity/panel/variance_decomposition_indices.csv`:

| City (rows per outcome) | `level` ($S_1$ / $S_T$) | `grouping` ($S_1$ / $S_T$) | `buffer_km` ($S_1$ / $S_T$) | `distance_power` ($S_1$ / $S_T$) |
|---|---:|---:|---:|---:|
| Bogotá (1,200) | 73.5% / 77.4% | 9.4% / 12.6% | 8.3% / 12.5% | 2.0% / 4.7% |
| Santiago (720) | 0.0% / 0.0% | 64.5% / 67.8% | 26.7% / 33.4% | 1.9% / 6.0% |
| São Paulo (480) | 89.2% / 93.2% | 2.2% / 3.6% | 4.0% / 7.6% | 0.0% / 0.3% |

Geographic support dominates in Bogotá and São Paulo (where coarsening to municipalities
averages away within-city gradients), whereas in Santiago moving from zona to distrito to
comuna barely changes the gap, leaving education grouping and buffer radius to drive almost
all variation. On Bogotá PM10 IT1 exceedance hours, restricting the grid to
`buffers_3km_or_more` (3–20 km) raises `distance_power` from 31.6% / 49.1% (`all_buffers`)
to **44.6% / 55.4%**, illustrating directly why the shares depend on the chosen buffer grid.

---

## 5. The test

[`tests/testthat/test-variance-decomposition-worked-example.R`](../../tests/testthat/test-variance-decomposition-worked-example.R)
runs `specification_variance_decomposition()` on the exact 8-row grid in Section 2 and
checks every hand-computed answer:

- every main-effect and interaction sum of squares ($72, 8, 8, 8$, and $0$ for the three
  interactions involving `level`);
- every first-order share ($3/4, 1/12, 1/12$) and total share ($3/4, 1/6, 1/6$);
- $\sum S_f = 11/12$, $\sum S_{T,f} = 13/12$, and residual $= 0$;
- exact invariance to factor order on the balanced grid, and refusal when a row is dropped.

Run it alone with:

```sh
Rscript -e 'library(data.table); source("src/general_utilities/process_data/specification_sensitivity/specification_panel.R"); testthat::test_file("tests/testthat/test-variance-decomposition-worked-example.R")'
```

or as part of the full portable suite (`Rscript tests/testthat.R --mode=synthetic`).
