# ========================================================================================
# IDB: Air monitoring
# ========================================================================================
#' @Goal: Plot exposure gaps and levels between three education groups at 3 km.
#
#' @Description: Read the tables of estimate_exposure_group3.R and draw the figures of
# scripts/tables_images/exposure/generate_exposure_plots.R for the three attainment
# groups: gaps in exceedance hours with confidence intervals, and mean concentrations.
# The figures are a robustness check and are not printed in the manuscript.
#
#' @Summary:
#   I.   Import data: source functions and settings, set paths and read the tables.
#   II.  Process data: plot group gaps and levels.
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
dir_figures <- here::here("results", "figures", "robustness", "education_group3")

# Set the files containing group means and regression estimates of the three groups
file_ci      <- here::here(dir_reg,
  sprintf("exposure_ci_estimates_education_group3_%dkm_%d.parquet",
          group3_exposure_buffer_km, analysis_year))
file_summary <- here::here(dir_reg,
  sprintf("exposure_group_summaries_education_group3_%dkm_%d.parquet",
          group3_exposure_buffer_km, analysis_year))

# Read the estimates and group means
ci_group3      <- data.table::as.data.table(arrow::read_parquet(file_ci))
summary_group3 <- data.table::as.data.table(arrow::read_parquet(file_summary))

# ========================================================================================
# II: Process data
# ========================================================================================
# Plot the group gaps in exceedance hours, with confidence intervals
plots_ci_group3 <- build_exposure_ci_figures(ci_dt = ci_group3[outcome != "avg"],
  tag = "education_group3", city_labels = exposure_city_labels,
  city_files = exposure_city_files, group_labels = education_group3_labels)

# Plot mean PM concentrations by group
plots_levels_group3 <- build_exposure_level_figures(sum_dt = summary_group3,
  tag = "education_group3", city_labels = exposure_city_labels,
  city_files = exposure_city_files, group_labels = education_group3_labels)

# ========================================================================================
# III: Save outputs
# ========================================================================================
# Save the gap figures, then the level figures, under their descriptive names
dir.create(dir_figures, recursive = TRUE, showWarnings = FALSE)
files_ci_group3     <- save_exposure_figures(plots_ci_group3, out_dir = dir_figures)
files_levels_group3 <- save_exposure_figures(plots_levels_group3, out_dir = dir_figures)
