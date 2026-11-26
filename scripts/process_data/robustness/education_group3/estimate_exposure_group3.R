# ========================================================================================
# IDB: Air monitoring
# ========================================================================================
#' @Goal: Estimate exposure differences by three education groups, a robustness check.
#
#' @Description: Read the 3 km IDW estimates and the adults written by
# scripts/process_data/exposure/estimate_idw.R, assign the six education levels and merge
# them into three attainment groups (below secondary; secondary to some tertiary;
# bachelor's or more). run_city_exposure() returns the weighted summaries and regression
# estimates of estimate_exposure.R for these groups; coverage is that run's. Save the
# combined tables to data/processed/idw_regressions/.
#
#' @Summary:
#   I.   Import data: source functions, set paths and read estimates and populations.
#   II.  Process data: assign the three groups, then estimate each city's differences.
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
source(here::here("src", "general_utilities", "process", "geo_ids.R"))
source(here::here("src", "general_utilities", "process", "exposure_regressions.R"))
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

# Read the adults of each census
individual_bogota   <- read_idw_artifact(dir_idw, "bogota_2018", "indiv_groups")
individual_cdmx     <- read_idw_artifact(dir_idw, "cdmx_2020", "indiv_groups")
individual_santiago <- read_idw_artifact(dir_idw, "santiago_2017", "indiv_groups")
individual_sp       <- read_idw_artifact(dir_idw, "sao_paulo_2010", "indiv_groups")

# Read the exposure at the paper's 3 km buffer
exposure_bogota   <- read_idw_artifact(dir_idw, "bogota_2018", "idw_exposure",
                                       group3_exposure_buffer_km)
exposure_cdmx     <- read_idw_artifact(dir_idw, "cdmx_2020", "idw_exposure",
                                       group3_exposure_buffer_km)
exposure_santiago <- read_idw_artifact(dir_idw, "santiago_2017", "idw_exposure",
                                       group3_exposure_buffer_km)
exposure_sp       <- read_idw_artifact(dir_idw, "sao_paulo_2010", "idw_exposure",
                                       group3_exposure_buffer_km)

# ========================================================================================
# II: Process data
# ========================================================================================
# Assign each adult's education level from the census bands, in place
assign_education_level(individual_bogota,   education_level_bands)
assign_education_level(individual_cdmx,     education_level_bands)
assign_education_level(individual_santiago, education_level_bands)
assign_education_level(individual_sp,       education_level_bands)

# Merge the six levels into the three groups: levels 1-2, 3-4 and 5-6
individual_bogota[,   edu_group3 := education_group3_of_level[edu_level]]
individual_cdmx[,     edu_group3 := education_group3_of_level[edu_level]]
individual_santiago[, edu_group3 := education_group3_of_level[edu_level]]
individual_sp[,       edu_group3 := education_group3_of_level[edu_level]]

# Bogotá: three education groups, Bachelor's or more as the reference
bogota_group3 <- run_city_exposure(city           = "Bogota",
                                   city_id        = "bogota_2018",
                                   exposure_dt    = exposure_bogota,
                                   individual_dt  = individual_bogota,
                                   geo_station_pq = dist_bogota,
                                   socio_var      = "education",
                                   group_col      = "edu_group3",
                                   group_values   = 1:3,
                                   group_type     = "group",
                                   year           = analysis_year,
                                   buffer_km      = group3_exposure_buffer_km)

# CDMX: three education groups
cdmx_group3 <- run_city_exposure(city           = "CDMX",
                                 city_id        = "cdmx_2020",
                                 exposure_dt    = exposure_cdmx,
                                 individual_dt  = individual_cdmx,
                                 geo_station_pq = dist_cdmx,
                                 socio_var      = "education",
                                 group_col      = "edu_group3",
                                 group_values   = 1:3,
                                 group_type     = "group",
                                 year           = analysis_year,
                                 buffer_km      = group3_exposure_buffer_km)

# Santiago: three education groups, zonas censales 2017
santiago_group3 <- run_city_exposure(city           = "Santiago",
                                     city_id        = "santiago_2017",
                                     exposure_dt    = exposure_santiago,
                                     individual_dt  = individual_santiago,
                                     geo_station_pq = dist_santiago,
                                     socio_var      = "education",
                                     group_col      = "edu_group3",
                                     group_values   = 1:3,
                                     group_type     = "group",
                                     year           = analysis_year,
                                     buffer_km      = group3_exposure_buffer_km)

# São Paulo: three education groups
sao_paulo_group3 <- run_city_exposure(city           = "Sao Paulo",
                                      city_id        = "sao_paulo_2010",
                                      exposure_dt    = exposure_sp,
                                      individual_dt  = individual_sp,
                                      geo_station_pq = dist_sp,
                                      socio_var      = "education",
                                      group_col      = "edu_group3",
                                      group_values   = 1:3,
                                      group_type     = "group",
                                      year           = analysis_year,
                                      buffer_km      = group3_exposure_buffer_km)

# Combine the regression estimates and the group summaries across cities
runs_group3   <- list(bogota_group3, cdmx_group3, santiago_group3, sao_paulo_group3)
tables_group3 <- list(
  ci_estimates_education_group3    = stack_city_tables(runs_group3, "ci"),
  group_summaries_education_group3 = stack_city_tables(runs_group3, "summary"))

# ========================================================================================
# III: Save outputs
# ========================================================================================
# Save the two tables as Parquet with CSV copies
files_group3 <- save_exposure_tables(tables    = tables_group3,
                                     out_dir   = dir_out,
                                     buffer_km = group3_exposure_buffer_km,
                                     year      = analysis_year)
