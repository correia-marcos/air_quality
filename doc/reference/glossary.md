# Glossary

Navigation:

- Feeling a bit lost? Go back to the [documentation index](../README.md)
- First time installing R, Docker, or data? Read [setup and data acquisition](../guides/setup-and-acquisition.md)
- Ready to run scripts, verify results, or export? Go to [run, verify, and export](../HOW_TO_RUN.md)
- Looking up dataset columns and education crosswalks? Open the [data dictionary](data_dictionary.md)

Use this reference page to look up the ten repository-specific terms used across the
README, how-to guides, and verification reports.

1. **Inputs of record:** The preserved original source files (`data/raw/`,
   `data/downloads/`, `data/_legacy/`) and R package lockfile (`renv.lock`) that the
   analysis reads but never modifies.
2. **Container (Docker image):** A self-contained Linux snapshot packaging the exact
   operating system, R version, spatial libraries (GDAL, GEOS, PROJ), and R packages so
   the analysis runs the same way on any machine.
3. **Targets graph:** The dependency map (`_targets.R` and `config/targets/`) that runs
   every manuscript step in order and rebuilds only the steps whose code, settings, or
   inputs changed.
4. **Isolated run:** A batch verification run (`Rscript tools/reproduction/verify.R --full`)
   inside the Docker container with inputs of record mounted read-only, empty output
   directories, and network access disabled.
5. **Baseline:** A human-reviewed snapshot of every registered table, dataset, and figure's
   plotted data from one isolated run, kept locally under `data/verification/baseline/`.
   Once manuscript checks and edits conclude, the installed baseline represents the vetted
   results reported in the paper, and later runs are evaluated against it.
6. **Revision-matched:** Tied to one exact Git commit and code checksum so the verifier
   confirms a run used the exact code that produced the reviewed baseline.
7. **Comparison registry & export manifest:** Two CSV maps in `config/`:
   [`verification_comparisons.csv`](../../config/verification_comparisons.csv) lists all
   330 verified products and their derived rounding bounds;
   [`paper_artifacts.csv`](../../config/paper_artifacts.csv) maps the 128 manuscript
   figures and tables to the scripts that produce them. *(Distinct from
   `src/city_specific/registry.R`, which registers the four city code modules.)*
8. **Plot layers:** The numbers, densities, fitted curves, and geometry hashes that
   `ggplot2` computes before drawing each PDF, saved as Parquet so figure data can be
   compared numerically across runs.
9. **Design A / B / C:** The three designs of the optional specification-sensitivity
   exercise ([guide](../guides/specification-sensitivity.md)): **A** aggregates fine-unit exposure
   onto coarser areas with people fixed; **B** re-interpolates IDW at coarser areas;
   **C** reclassifies residents by area-level education.
10. **Step 0–4:** The legacy validation ladder that starts from the coauthor's original
    inputs (**Step 0**) and replaces metro boundaries (**1**), ground stations (**2**),
    census microdata (**3**), and processing code (**4**) one layer at a time.
