# ==========================================================================================
# IDB: Air monitoring
# ==========================================================================================
#' @Goal: Estimate geographic exposure with IDW and keep the adults of each census.
#
#' @Description: Use cleaned 2023 station data, distances and census records.
# Compute exposure at idw_buffers_km: 3 km for the exposure analysis, 20 km for the
# density figures and the specification sensitivity. For each city and buffer,
# run_idw_city() writes the exposure of every geographic unit and the adults (25+) of
# the census with all their columns, including edu_level. No group is assigned here:
# estimate_exposure.R maps edu_level to the paper's education groups and ranks income.
# The 5 km robustness buffer runs in
# scripts/process_data/robustness/buffer_5km/estimate_idw_5km.R. Each city retains the
# returned file paths for every buffer in a named list.
#
#' @Summary:
#   I.  Import data: source functions, declare paths and read census data.
#   II. Process and save data: estimate each city and retain the returned file paths.
#
#' @Date: September 2026
#' @Author: Marcos
# ==========================================================================================

# ==========================================================================================
# I: Import data
# ==========================================================================================
# Load the functions and their required packages
source(here::here("src", "general_utilities", "base_utils.R"))
source(here::here("src", "general_utilities", "process_data", "geo_ids.R"))
source(here::here("src", "general_utilities", "process_data", "idw_exposure.R"))
source(here::here("config", "analysis_settings.R"))

# Set input folders and the output folder
dir_cleaned   <- here::here("data", "processed", "monitoring_stations_outliers")
dir_distances <- here::here("data", "processed", "distances_matrices")
dir_census    <- here::here("data", "interim", "census")
dir_idw       <- here::here("data", "processed", "idw_estimates")

# The hourly station datasets remain on disk.
# Set the Bogotá input paths
panel_bogota         <- here::here(dir_cleaned, "bogota_metro_clean",
                                   paste0("year=", analysis_year))
distances_bogota     <- here::here(dir_distances, "bogota_2018",
                                   "matrix_geo_station_distances.parquet")
file_micro_bogota    <- here::here(dir_census, "bogota_2018",
                                   "census_2018_metro_individual.parquet")

# Set the CDMX input paths
panel_cdmx           <- here::here(dir_cleaned, "cdmx_metro_clean",
                                   paste0("year=", analysis_year))
distances_cdmx       <- here::here(dir_distances, "cdmx_2020",
                                   "matrix_geo_station_distances.parquet")
file_micro_cdmx      <- here::here(dir_census, "cdmx_extended_2020",
                                   "census_metro_individual_2020.parquet")

# Set the Santiago 2017 input paths
panel_santiago       <- here::here(dir_cleaned, "santiago_metro_clean",
                                   paste0("year=", analysis_year))
distances_santiago   <- here::here(dir_distances, "santiago_2017",
                                   "matrix_geo_station_distances.parquet")
file_micro_santiago  <- here::here(dir_census, "santiago_2017",
                                   "census_individual_2017.parquet")

# Set the São Paulo input paths
panel_sao_paulo      <- here::here(dir_cleaned, "sao_paulo_metro_clean",
                                   paste0("year=", analysis_year))
distances_sao_paulo  <- here::here(dir_distances, "sao_paulo_2010",
                                   "matrix_geo_station_distances.parquet")
file_micro_sao_paulo <- here::here(dir_census, "sao_paulo_2010",
                                   "census_sp_individual_2010.parquet")

# Read the individual census records
micro_bogota    <- arrow::read_parquet(file_micro_bogota)
micro_cdmx      <- arrow::read_parquet(file_micro_cdmx)
micro_santiago  <- arrow::read_parquet(file_micro_santiago)
micro_sao_paulo <- arrow::read_parquet(file_micro_sao_paulo)

# ==========================================================================================
# II: Process and save data
# ==========================================================================================
# Keep buffers serial: every buffer of a city writes the same adults file.
idw_bogota <- list()
idw_cdmx <- list()
idw_santiago <- list()
idw_sao_paulo <- list()

for (buffer_km in idw_buffers_km) {

  # Bogotá: exposure of each manzana and the adults of the 2018 census
  idw_bogota[[as.character(buffer_km)]] <- run_idw_city(city_label = "Bogota",
      city_id              = "bogota_2018",
      arrow_dir            = panel_bogota,
      geo_sta_pq           = distances_bogota,
      micro_census         = micro_bogota,
      buffer_km            = buffer_km,
      distance_power       = idw_distance_power,
      mem_gb               = idw_duckdb_mem_gb,
      outdir_exp           = dir_idw,
      return_data          = FALSE)

  # CDMX: exposure of each municipality and the adults of the 2020 census
  idw_cdmx[[as.character(buffer_km)]] <- run_idw_city(city_label = "CDMX",
      city_id              = "cdmx_2020",
      arrow_dir            = panel_cdmx,
      geo_sta_pq           = distances_cdmx,
      micro_census         = micro_cdmx,
      buffer_km            = buffer_km,
      distance_power       = idw_distance_power,
      mem_gb               = idw_duckdb_mem_gb,
      outdir_exp           = dir_idw,
      return_data          = FALSE)

  # Santiago: exposure of each zona censal and the adults of the 2017 census
  idw_santiago[[as.character(buffer_km)]] <- run_idw_city(
      city_label           = "Santiago (zona 2017)",
      city_id              = "santiago_2017",
      arrow_dir            = panel_santiago,
      geo_sta_pq           = distances_santiago,
      micro_census         = micro_santiago,
      buffer_km            = buffer_km,
      distance_power       = idw_distance_power,
      mem_gb               = idw_duckdb_mem_gb,
      outdir_exp           = dir_idw,
      return_data          = FALSE)

  # São Paulo: exposure of each área de ponderação and the adults of the 2010 census
  idw_sao_paulo[[as.character(buffer_km)]] <- run_idw_city(city_label = "Sao Paulo",
      city_id              = "sao_paulo_2010",
      arrow_dir            = panel_sao_paulo,
      geo_sta_pq           = distances_sao_paulo,
      micro_census         = micro_sao_paulo,
      buffer_km            = buffer_km,
      distance_power       = idw_distance_power,
      mem_gb               = idw_duckdb_mem_gb,
      outdir_exp           = dir_idw,
      return_data          = FALSE)
}
