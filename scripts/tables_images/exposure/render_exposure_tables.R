# ========================================================================================
# IDB: Air monitoring
# ========================================================================================
#' @Goal: Render the appendix exposure tables by socioeconomic group.
#
#' @Description: Format four tables from saved 3 km exposure summaries and regressions.
# Education uses the five groups, with each group's share of the adults; its p-value
# tests adults below a bachelor's degree against the rest;
# the income table accommodates CDMX quintiles and São Paulo deciles. The .tex files
# keep the manuscript's file names.
#
#' @Summary:
#   I.   Import data: source functions, set paths and read saved summaries.
#   II.  Process data: format mean concentrations and hours above thresholds by group.
#   III. Save outputs: write the education and income tables in that order.
#
#' @Date: November 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ========================================================================================
# I: Import data
# ========================================================================================
# Load the LaTeX table formatters and shared analytical settings
source(here::here("src", "general_utilities", "base_utils.R"))
source(here::here("src", "general_utilities", "tables_images", "latex_tables.R"))
source(here::here("config", "analysis_settings.R"))

# Set the buffer and input/output folders
buffer_km  <- exposure_buffers_km
dir_reg    <- here::here("data", "processed", "idw_regressions")
dir_tables <- here::here("results", "tables", "exposure")

# Declare the saved exposure-summary and regression-test Parquet files
file_summary_edu <- here::here(dir_reg,
  sprintf("exposure_group_summaries_education_%dkm_%d.parquet", buffer_km, analysis_year))
file_summary_inc <- here::here(dir_reg,
  sprintf("exposure_group_summaries_income_%dkm_%d.parquet", buffer_km, analysis_year))
file_ci_bachelor <- here::here(dir_reg,
  sprintf("exposure_ci_estimates_bachelor_%dkm_%d.parquet", buffer_km, analysis_year))
file_ci_inc      <- here::here(dir_reg,
  sprintf("exposure_ci_estimates_income_%dkm_%d.parquet", buffer_km, analysis_year))

# Declare the four appendix LaTeX table paths
out_means_edu <- here::here(dir_tables, "table_means_education_quintiles.tex")
out_means_inc <- here::here(dir_tables, "table_means_income_groups.tex")
out_hours_edu <- here::here(dir_tables, "table_hours_above_education_quintiles.tex")
out_hours_inc <- here::here(dir_tables, "table_hours_above_income_groups.tex")

# Read the exposure summaries and contrast estimates into memory
summary_edu <- data.table::as.data.table(arrow::read_parquet(file_summary_edu))
summary_inc <- data.table::as.data.table(arrow::read_parquet(file_summary_inc))
ci_bachelor <- data.table::as.data.table(arrow::read_parquet(file_ci_bachelor))
ci_inc      <- data.table::as.data.table(arrow::read_parquet(file_ci_inc))

# ========================================================================================
# II: Process data
# ========================================================================================
# Mean and median concentration and share of adults by education group; test adults
# below a bachelor's degree against the rest
tex_means_edu <- latex_exposure_means_by_group(summary_dt   = summary_edu,
                                               test_dt      = ci_bachelor,
                                               panel_cities = exposure_table_cities_edu,
                                               panel_labels = exposure_table_labels_edu,
                                               group_labels = education_group5_labels,
                                               test_label   = paste("below bachelor's vs.",
                                                                    "bachelor's or more"),
                                               share_rows   = TRUE)

# Mean and median concentration by income group; test the lowest against the top group
tex_means_inc <- latex_exposure_means_by_group(summary_dt   = summary_inc,
                                               test_dt      = ci_inc,
                                               panel_cities = exposure_table_cities_inc,
                                               panel_labels = exposure_table_labels_inc,
                                               group_labels = as.character(1:10),
                                               test_label   = "lowest vs. top group")

# Hours above the interim targets by education group, then by income group
tex_hours_edu <- latex_exposure_hours_by_group(summary_dt   = summary_edu,
                                               panel_cities = exposure_table_cities_edu,
                                               panel_labels = exposure_table_labels_edu,
                                               group_labels = education_group5_labels)

tex_hours_inc <- latex_exposure_hours_by_group(summary_dt   = summary_inc,
                                               panel_cities = exposure_table_cities_inc,
                                               panel_labels = exposure_table_labels_inc)

# ========================================================================================
# III: Save outputs
# ========================================================================================
# Write the four appendix exposure tables in the same order
write_latex_table(lines = tex_means_edu, out_file = out_means_edu, use_bytes = TRUE)
write_latex_table(lines = tex_means_inc, out_file = out_means_inc, use_bytes = TRUE)
write_latex_table(lines = tex_hours_edu, out_file = out_hours_edu, use_bytes = TRUE)
write_latex_table(lines = tex_hours_inc, out_file = out_hours_inc, use_bytes = TRUE)
