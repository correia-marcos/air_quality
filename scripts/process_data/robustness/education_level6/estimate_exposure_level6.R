# ========================================================================================
# IDB: Air monitoring
# ========================================================================================
#' @Goal: Estimate exposure differences by the six education levels, a robustness check.
#
#' @Description: Read the 3 km IDW estimates and the adults written by
# scripts/process_data/exposure/estimate_idw.R, whose census edu_level already holds the
# six harmonized levels (None to Graduate). The paper merges the top two into five
# groups; this check keeps them apart, with Graduate as the reference. run_city_exposure()
# returns the weighted summaries and regression estimates of estimate_exposure.R for the
# levels; coverage is that run's. Save the combined tables to
# data/processed/idw_regressions/.
#
#' @Summary:
#   I.   Import data: source functions, set paths and read estimates and populations.
#   II.  Process data: estimate each city's differences by education level.
#   III. Save outputs: write the combined tables.
#
#' @Date: November 2026
#' @Author: Marcos
# ========================================================================================

# ========================================================================================
# I: Import data
# ========================================================================================
# Load the functions and their required packages
source(here::here("src", "general_utilities", "base_utils.R"))
source(here::here("src", "general_utilities", "process_data", "geo_ids.R"))
source(here::here("src", "general_utilities", "process_data", "exposure_regressions.R"))
source(here::here("config", "analysis_settings.R"))

# Set input folders and the output folder
dir_idw  <- here::here("data", "processed", "idw_estimates")
dir_dist <- here::here("data", "processed", "distances_matrices")
dir_out  <- here::here("data", "processed", "idw_regressions")

# Set the geographic-unit-to-station distances used to measure coverage
dist_bogota   <- here::here(dir_dist, "bogota_2018",
                            "matrix_geo_station_distances.parquet")
dist_cdmx     <- here::here(dir_dist, "cdmx_2020",
                            "matrix_geo_station_distances.parquet")
dist_santiago <- here::here(dir_dist, "santiago_2017",
                            "matrix_geo_station_distances.parquet")
dist_sp       <- here::here(dir_dist, "sao_paulo_2010",
                            "matrix_geo_station_distances.parquet")

# Read the adults of each census; edu_level comes from the census files
individual_bogota   <- read_idw_artifact(dir_idw, "bogota_2018", "indiv_groups")
individual_cdmx     <- read_idw_artifact(dir_idw, "cdmx_2020", "indiv_groups")
individual_santiago <- read_idw_artifact(dir_idw, "santiago_2017", "indiv_groups")
individual_sp       <- read_idw_artifact(dir_idw, "sao_paulo_2010", "indiv_groups")

# Read the exposure at the paper's 3 km buffer
exposure_bogota   <- read_idw_artifact(dir_idw, "bogota_2018", "idw_exposure",
                                       level6_exposure_buffer_km)
exposure_cdmx     <- read_idw_artifact(dir_idw, "cdmx_2020", "idw_exposure",
                                       level6_exposure_buffer_km)
exposure_santiago <- read_idw_artifact(dir_idw, "santiago_2017", "idw_exposure",
                                       level6_exposure_buffer_km)
exposure_sp       <- read_idw_artifact(dir_idw, "sao_paulo_2010", "idw_exposure",
                                       level6_exposure_buffer_km)

# ========================================================================================
# II: Process data
# ========================================================================================
# Bogotá: six education levels, Graduate as the reference
bogota_level6 <- run_city_exposure(city           = "Bogota",
                                   city_id        = "bogota_2018",
                                   exposure_dt    = exposure_bogota,
                                   individual_dt  = individual_bogota,
                                   geo_station_pq = dist_bogota,
                                   socio_var      = "education",
                                   group_col      = "edu_level",
                                   group_values   = seq_along(education_level_labels),
                                   group_type     = "level",
                                   year           = analysis_year,
                                   buffer_km      = level6_exposure_buffer_km)

# CDMX: six education levels
cdmx_level6 <- run_city_exposure(city           = "CDMX",
                                 city_id        = "cdmx_2020",
                                 exposure_dt    = exposure_cdmx,
                                 individual_dt  = individual_cdmx,
                                 geo_station_pq = dist_cdmx,
                                 socio_var      = "education",
                                 group_col      = "edu_level",
                                 group_values   = seq_along(education_level_labels),
                                 group_type     = "level",
                                 year           = analysis_year,
                                 buffer_km      = level6_exposure_buffer_km)

# Santiago: six education levels, zonas censales 2017
santiago_level6 <- run_city_exposure(city           = "Santiago",
                                     city_id        = "santiago_2017",
                                     exposure_dt    = exposure_santiago,
                                     individual_dt  = individual_santiago,
                                     geo_station_pq = dist_santiago,
                                     socio_var      = "education",
                                     group_col      = "edu_level",
                                     group_values   = seq_along(education_level_labels),
                                     group_type     = "level",
                                     year           = analysis_year,
                                     buffer_km      = level6_exposure_buffer_km)

# São Paulo: six education levels
sao_paulo_level6 <- run_city_exposure(city           = "Sao Paulo",
                                      city_id        = "sao_paulo_2010",
                                      exposure_dt    = exposure_sp,
                                      individual_dt  = individual_sp,
                                      geo_station_pq = dist_sp,
                                      socio_var      = "education",
                                      group_col      = "edu_level",
                                      group_values   = seq_along(education_level_labels),
                                      group_type     = "level",
                                      year           = analysis_year,
                                      buffer_km      = level6_exposure_buffer_km)

# Combine the regression estimates and the group summaries across cities
runs_level6   <- list(bogota_level6, cdmx_level6, santiago_level6, sao_paulo_level6)
tables_level6 <- list(
  ci_estimates_education_level6    = stack_city_tables(runs_level6, "ci"),
  group_summaries_education_level6 = stack_city_tables(runs_level6, "summary"))

# ========================================================================================
# III: Save outputs
# ========================================================================================
# Save the two tables as Parquet with CSV copies
files_level6 <- save_exposure_tables(tables    = tables_level6,
                                     out_dir   = dir_out,
                                     buffer_km = level6_exposure_buffer_km,
                                     year      = analysis_year)
