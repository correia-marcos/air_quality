# ========================================================================================
# IDB: Air monitoring
# ========================================================================================
#' @Goal: Plot exposure gaps and levels between the six education levels at 3 km.
#
#' @Description: Read the tables of estimate_exposure_level6.R and draw the figures of
# scripts/tables_images/exposure/generate_exposure_plots.R for the six levels, Graduate
# as the reference: gaps in exceedance hours with confidence intervals, and mean
# concentrations. The figures are a robustness check and are not printed in the
# manuscript.
#
#' @Summary:
#   I.   Import data: source functions and settings, set paths and read the tables.
#   II.  Process data: plot level gaps and levels.
#   III. Save outputs: write the gap figures, then the level figures.
#
#' @Date: November 2026
#' @Author: Marcos
# ========================================================================================

# ========================================================================================
# I: Import data
# ========================================================================================
# Source the plotting functions and shared settings, then apply the paper's theme
source(here::here("src", "general_utilities", "tables_images", "exposure_figures.R"))
source(here::here("src", "general_utilities", "theme_paper.R"))
source(here::here("config", "analysis_settings.R"))
set_paper_theme()

# Set the input folder and the output folder
dir_reg     <- here::here("data", "processed", "idw_regressions")
dir_figures <- here::here("results", "figures", "robustness", "education_level6")

# Set the files containing group means and regression estimates of the six levels
file_ci      <- here::here(dir_reg,
  sprintf("exposure_ci_estimates_education_level6_%dkm_%d.parquet",
          level6_exposure_buffer_km, analysis_year))
file_summary <- here::here(dir_reg,
  sprintf("exposure_group_summaries_education_level6_%dkm_%d.parquet",
          level6_exposure_buffer_km, analysis_year))

# Read the estimates and level means
ci_level6      <- data.table::as.data.table(arrow::read_parquet(file_ci))
summary_level6 <- data.table::as.data.table(arrow::read_parquet(file_summary))

# ========================================================================================
# II: Process data
# ========================================================================================
# Plot the level gaps in exceedance hours relative to Graduate, with intervals
plots_ci_level6 <- build_exposure_ci_figures(ci_dt = ci_level6[outcome != "avg"],
  tag = "education_level6", city_labels = exposure_city_labels,
  city_files = exposure_city_files, group_labels = education_level_labels)

# Plot mean PM concentrations by education level
plots_levels_level6 <- build_exposure_level_figures(sum_dt = summary_level6,
  tag = "education_level6", city_labels = exposure_city_labels,
  city_files = exposure_city_files, group_labels = education_level_labels)

# ========================================================================================
# III: Save outputs
# ========================================================================================
# Save the gap figures, then the level figures, under their descriptive names
dir.create(dir_figures, recursive = TRUE, showWarnings = FALSE)
files_ci_level6     <- save_exposure_figures(plots_ci_level6, out_dir = dir_figures)
files_levels_level6 <- save_exposure_figures(plots_levels_level6, out_dir = dir_figures)
