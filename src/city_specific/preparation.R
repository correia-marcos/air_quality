# ========================================================================================
# IDB: Air monitoring — offline city preparation stage adapters
# ========================================================================================
#' @Goal: Adapt each city's four offline processing stages to the common target contract.
#
#' @Description: Provides thin stage adapters for geography, station filtering, hourly
#   pollution Parquet building, and census harmonization across Bogotá, Mexico City,
#   Santiago, and São Paulo. Each adapter validates inputs, delegates scientific logic to
#   src/city_specific/<city>.R, writes canonical interim checkpoints, and returns verified
#   output paths.
#
#' @Summary:
#   1.  bogota_prepare_geography        9.  bogota_prepare_pollution
#   2.  cdmx_prepare_geography          10. cdmx_prepare_pollution
#   3.  santiago_prepare_geography      11. santiago_prepare_pollution
#   4.  sao_paulo_prepare_geography     12. sao_paulo_prepare_pollution
#   5.  bogota_prepare_stations         13. bogota_prepare_census
#   6.  cdmx_prepare_stations           14. cdmx_prepare_census
#   7.  santiago_prepare_stations       15. santiago_prepare_census
#   8.  sao_paulo_prepare_stations      16. sao_paulo_prepare_census
#
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ----------------------------------------------------------------------------------------
# Function: bogota_prepare_geography
#
#' @param cfg    list; Bogotá configuration.
#' @param inputs named character; preserved 2018 geographic archives and locality layer.
#' @param quiet  logical; suppress progress messages.
#' @return Named paths to the 2018 metropolitan area and census-tract GeoPackages.
#' @details Prepares Bogotá's 2018 metro area and urban/rural tract layers offline via
#   bogota_prepare_metro_area() and writes them with write_geopackage().
# ----------------------------------------------------------------------------------------
bogota_prepare_geography <- function(cfg, inputs, quiet = FALSE) {
  expected <- basename(city_processing_inputs("bogota", cfg)$geography)
  processing_files(inputs, "Bogotá geography sources")
  if (!all(expected %in% basename(inputs))) stop("Missing Bogotá geographic source files")
  files <- city_geographic_outputs("bogota", cfg)
  levels <- c("mpio_localidad", "manzana")
  years <- c(2018, 2018)
  archives <- list("SHP_MGN2018_INTGRD_MPIO.zip",
    c("SHP_MGN2018_INTGRD_MANZ.zip", "SHP_MGN2018_INTGRD_SECCR.zip"))
  for (i in seq_along(files)) {
    geography <- bogota_prepare_metro_area(
        source_zips = inputs[basename(inputs) %in% archives[[i]]],
        level = levels[i], mgn_year = years[i],
        municipality_codes = cfg$city_code_metro,
        localities_file = inputs[basename(inputs) == "bogota_loca.gpkg"],
        quiet = quiet)
    write_geopackage(x = geography, path = files[i])
  }
  processing_files(files)
}

# ----------------------------------------------------------------------------------------
# Function: cdmx_prepare_geography
#
#' @param cfg    list; Mexico City configuration.
#' @param inputs named character; preserved INEGI 2024 geographic archive.
#' @param quiet  logical; suppress progress messages.
#' @return Named paths to the municipality and AGEB GeoPackages.
#' @details Extracts Mexico City's metropolitan municipalities and AGEBs offline via
#   cdmx_prepare_metro_area() and saves both GeoPackages.
# ----------------------------------------------------------------------------------------
cdmx_prepare_geography <- function(cfg, inputs, quiet = FALSE) {
  processing_files(inputs, "CDMX geographic sources")
  files <- city_geographic_outputs("cdmx", cfg)
  for (i in seq_along(files)) {
    geography <- cdmx_prepare_metro_area(source_zip = unname(inputs["zip"]),
        level = c("municipality", "ageb")[i], keep_municipality = cfg$cities_in_metro,
        quiet = quiet)
    write_geopackage(x = geography, path = files[i])
  }
  processing_files(files)
}

# ----------------------------------------------------------------------------------------
# Function: santiago_prepare_geography
#
#' @param cfg    list; Santiago configuration.
#' @param inputs named character; preserved 2017 ArcGIS GeoJSON and count files.
#' @param quiet  logical; suppress progress messages.
#' @return Named path to the 2017 Gran Santiago census-zone GeoPackage.
#' @details Builds Gran Santiago's 2017 census zones offline via
#   santiago_prepare_metro_area_2017() and saves the GeoPackage.
# ----------------------------------------------------------------------------------------
santiago_prepare_geography <- function(cfg, inputs, quiet = FALSE) {
  processing_files(inputs, "Santiago geographic sources")
  files <- city_geographic_outputs("santiago", cfg)
  zones <- santiago_prepare_metro_area_2017(metro_file = unname(inputs["metro_2017"]),
      zones_file = unname(inputs["zones_2017"]), count_file = unname(inputs["count_2017"]),
      quiet = quiet)
  write_geopackage(x = zones, path = files["zones_2017"])
  processing_files(files)
}

# ----------------------------------------------------------------------------------------
# Function: sao_paulo_prepare_geography
#
#' @param cfg    list; São Paulo configuration.
#' @param inputs named character; preserved 2010 municipality ZIP and weighting-area RDS.
#' @param quiet  logical; suppress progress messages.
#' @return Named paths to the 2010 municipality and weighting-area GeoPackages.
#' @details Prepares São Paulo's 2010 municipalities and weighting areas offline via
#   sao_paulo_prepare_metro_area() and sao_paulo_prepare_weighting_areas().
# ----------------------------------------------------------------------------------------
sao_paulo_prepare_geography <- function(cfg, inputs, quiet = FALSE) {
  processing_files(inputs, "São Paulo geographic sources")
  files <- city_geographic_outputs("sao_paulo", cfg)
  municipalities <- sao_paulo_prepare_metro_area(
      source_zip = unname(inputs["municipalities"]), level = "mpio",
      keep_municipality = cfg$cities_in_metro, quiet = quiet)
  write_geopackage(x = municipalities, path = files["municipalities"])
  weights <- sao_paulo_prepare_weighting_areas(source_file = unname(inputs["weights"]),
      keep_municipality = cfg$cities_in_metro, quiet = quiet)
  write_geopackage(x = weights, path = files["weights"])
  processing_files(files)
}

# ----------------------------------------------------------------------------------------
# Function: bogota_prepare_stations
#
#' @param cfg       list; Bogotá configuration.
#' @param inputs    named character; station locations CSV and metadata folder.
#' @param geography named character; upstream geographic GeoPackage paths.
#' @param quiet     logical; suppress progress messages.
#' @return Named path to the 2018 buffered-station GeoPackage.
#' @details Filters RMCAB/SISAIRE stations within cfg$station_buffer_km of the 2018 metro
#   boundary using bogota_filter_stations_in_metro().
# ----------------------------------------------------------------------------------------
bogota_prepare_stations <- function(cfg, inputs, geography, quiet = FALSE) {
  processing_files(inputs, "station sources")
  processing_files(geography, "geography")
  locations <- read.csv(inputs["locations"])
  files <- city_station_outputs("bogota", cfg)
  metro <- sf::st_read(geography["metro_2018"], quiet = quiet)
  stations <- bogota_filter_stations_in_metro(
    rmcab_df = locations, metadata_dir = inputs["metadata"],
    radius_km = cfg$station_buffer_km,
    metro_area = metro, out_file = files["stations_2018"])
  processing_files(files)
}

# ----------------------------------------------------------------------------------------
# Function: cdmx_prepare_stations
#
#' @param cfg       list; Mexico City configuration, including station-name corrections.
#' @param inputs    named character; station location CSV source.
#' @param geography named character; upstream AGEB and municipality GeoPackage paths.
#' @param quiet     logical; suppress progress messages.
#' @return Named path to the filtered-station GeoPackage.
#' @details Applies cdmx_correct_station_names() and selects stations within
#   cfg$station_buffer_km of the dissolved metropolitan boundary.
# ----------------------------------------------------------------------------------------
cdmx_prepare_stations <- function(cfg, inputs, geography, quiet = FALSE) {
  processing_files(inputs, "station sources")
  processing_files(geography, "geography")
  locations <- read.csv(inputs["locations"])
  locations <- cdmx_correct_station_names(locations, cfg$station_nme_map)
  metro <- sf::st_read(geography["metro"], quiet = quiet)
  files <- city_station_outputs("cdmx", cfg)
  stations <- cdmx_filter_stations_in_metro(station_location = locations,
    metro_area = metro, radius_km = cfg$station_buffer_km,
    dissolve = TRUE, verbose = !quiet,
    out_file = files["stations"])
  processing_files(files)
}

# ----------------------------------------------------------------------------------------
# Function: santiago_prepare_stations
#
#' @param cfg       list; Santiago configuration.
#' @param inputs    named character; SINCA station metadata CSV.
#' @param geography named character; upstream 2017 census-zone GeoPackage.
#' @param quiet     logical; suppress progress messages.
#' @return Named path to the filtered 2017 station GeoPackage.
#' @details Selects SINCA monitoring stations within cfg$station_buffer_km of the 2017
#   Gran Santiago zones via santiago_filter_stations_in_metro().
# ----------------------------------------------------------------------------------------
santiago_prepare_stations <- function(cfg, inputs, geography, quiet = FALSE) {
  processing_files(inputs, "station sources")
  processing_files(geography, "geography")
  locations <- read.csv(inputs["locations"])
  metro <- sf::st_read(geography["zones_2017"], quiet = quiet)
  files <- city_station_outputs("santiago", cfg)
  stations <- santiago_filter_stations_in_metro(stations_df = locations,
    radius_km = cfg$station_buffer_km, metro_area = metro,
    out_file = files["stations"], quiet = quiet)
  processing_files(files)
}

# ----------------------------------------------------------------------------------------
# Function: sao_paulo_prepare_stations
#
#' @param cfg       list; São Paulo configuration.
#' @param inputs    named character; CETESB station metadata CSV.
#' @param geography named character; upstream 2010 municipality GeoPackage.
#' @param quiet     logical; suppress progress messages.
#' @return Named path to the filtered 2010 station GeoPackage.
#' @details Selects CETESB monitoring stations within cfg$station_buffer_km of the 2010
#   metropolitan municipalities via sp_filter_stations_in_metro().
# ----------------------------------------------------------------------------------------
sao_paulo_prepare_stations <- function(cfg, inputs, geography, quiet = FALSE) {
  processing_files(inputs, "station sources")
  processing_files(geography, "geography")
  locations <- read.csv(inputs["locations"])
  metro <- sf::st_read(geography["municipalities"], quiet = quiet)
  files <- city_station_outputs("sao_paulo", cfg)
  stations <- sp_filter_stations_in_metro(stations_sp = locations,
    radius_km = cfg$station_buffer_km,
    metro_area = metro, out_file = files["stations"])
  processing_files(files)
}

# ----------------------------------------------------------------------------------------
# Function: bogota_prepare_pollution
#
#' @param cfg      list; Bogotá configuration.
#' @param inputs   named character; RMCAB and SISAIRE source directories.
#' @param stations named character; upstream filtered-station GeoPackage.
#' @param quiet    logical; suppress progress messages.
#' @return Validated paths to the year-partitioned dataset and RMCAB/SISAIRE sidecar.
#' @details Builds Bogotá's harmonized hourly Parquet dataset via
#   bogota_process_stations_data_to_parquet() and checks output completeness.
# ----------------------------------------------------------------------------------------
bogota_prepare_pollution <- function(cfg, inputs, stations, quiet = FALSE) {
  processing_files(inputs, "pollution sources")
  processing_files(stations, "filtered stations")
  station_data <- sf::st_read(stations["stations_2018"], quiet = quiet)
  dataset <- bogota_process_stations_data_to_parquet(
    rmcab_folder = inputs["primary"], sisaire_folder = inputs["secondary"],
    stations_sf = station_data, tz = cfg$processing_tz,
    years = cfg$years, verbose = !quiet,
    out_dir = here::here(cfg$out_dir, "monitoring_stations"), out_name = "bogota_metro")
  city_pollution_outputs("bogota", cfg)
}

# ----------------------------------------------------------------------------------------
# Function: cdmx_prepare_pollution
#
#' @param cfg      list; Mexico City configuration, including processing years.
#' @param inputs   named character; primary and supplementary pollution directories.
#' @param stations named character; upstream filtered-station GeoPackage.
#' @param quiet    logical; suppress progress messages.
#' @return Validated paths to the year-partitioned dataset and source-manifest CSVs.
#' @details Merges primary and supplementary SINAICA sources via
#   cdmx_merge_pollution_data() with source metadata retained.
# ----------------------------------------------------------------------------------------
cdmx_prepare_pollution <- function(cfg, inputs, stations, quiet = FALSE) {
  processing_files(inputs, "pollution sources")
  processing_files(stations, "filtered stations")
  station_data <- sf::st_read(stations["stations"], quiet = quiet)
  dataset <- cdmx_merge_pollution_data(primary_data_dir = inputs["primary"],
    secondary_data_dir = inputs["secondary"], stations_sf = station_data,
    tz = cfg$processing_tz, years = cfg$years, verbose = !quiet, cleanup = FALSE,
    include_source_metadata = TRUE,
    out_dir = here::here(cfg$out_dir, "monitoring_stations"), out_name = "cdmx_metro")
  city_pollution_outputs("cdmx", cfg)
}

# ----------------------------------------------------------------------------------------
# Function: santiago_prepare_pollution
#
#' @param cfg      list; Santiago configuration, including processing years.
#' @param inputs   named character; SINCA pollution source directory.
#' @param stations named character; upstream filtered-station GeoPackage.
#' @param quiet    logical; suppress progress messages.
#' @return Validated path to the year-partitioned hourly Parquet dataset.
#' @details Builds Santiago's harmonized hourly Parquet dataset via
#   santiago_process_stations_data_to_parquet() and checks output completeness.
# ----------------------------------------------------------------------------------------
santiago_prepare_pollution <- function(cfg, inputs, stations, quiet = FALSE) {
  processing_files(inputs, "pollution sources")
  processing_files(stations, "filtered stations")
  station_data <- sf::st_read(stations["stations"], quiet = quiet)
  dataset <- santiago_process_stations_data_to_parquet(
    data_folder = inputs["primary"], stations_sf = station_data, tz = cfg$processing_tz,
    years = cfg$years, out_dir = here::here(cfg$out_dir, "monitoring_stations"),
    out_name = "santiago_metro", verbose = !quiet)
  city_pollution_outputs("santiago", cfg)
}

# ----------------------------------------------------------------------------------------
# Function: sao_paulo_prepare_pollution
#
#' @param cfg      list; São Paulo configuration, including processing years.
#' @param inputs   named character; CETESB pollution source directory.
#' @param stations named character; upstream filtered-station GeoPackage.
#' @param quiet    logical; suppress progress messages.
#' @return Validated path to the year-partitioned hourly Parquet dataset.
#' @details Builds São Paulo's harmonized hourly Parquet dataset via
#   sp_process_stations_data_to_parquet() and checks output completeness.
# ----------------------------------------------------------------------------------------
sao_paulo_prepare_pollution <- function(cfg, inputs, stations, quiet = FALSE) {
  processing_files(inputs, "pollution sources")
  processing_files(stations, "filtered stations")
  station_data <- sf::st_read(stations["stations"], quiet = quiet)
  dataset <- sp_process_stations_data_to_parquet(
    data_folder = inputs["primary"], stations_sf = station_data, tz = cfg$processing_tz,
    years = cfg$years, out_dir = here::here(cfg$out_dir, "monitoring_stations"),
    out_name = "sao_paulo_metro", verbose = !quiet)
  city_pollution_outputs("sao_paulo", cfg)
}

# ----------------------------------------------------------------------------------------
# Function: bogota_prepare_census
#
#' @param cfg       list; Bogotá configuration.
#' @param inputs    named character; preserved 2018 census directory.
#' @param geography unused; Bogotá census preparation selects municipality codes directly.
#' @param quiet     logical; suppress progress messages.
#' @return Validated paths to extracted 2018 files and individual/collapsed Parquets.
#' @details Extracts and harmonizes DANE CNPV 2018 microdata via
#   bogota_filter_census_2018() and bogota_harmonize_census_2018_data().
# ----------------------------------------------------------------------------------------
bogota_prepare_census <- function(cfg, inputs, geography = NULL, quiet = FALSE) {
  preflight_census_inputs("bogota", inputs)
  extracted_dir <- here::here(cfg$out_dir, "census_extracted", "bogota", "CNPV_2018")
  extracted <- bogota_filter_census_2018(census_folder = inputs["census_2018"],
    out_dir = extracted_dir, overwrite = TRUE, quiet = quiet)
  out_dir <- here::here(cfg$out_dir, "census", "bogota_2018")
  census <- bogota_harmonize_census_2018_data(extract_paths = extracted,
    metro_codes = cfg$city_code_metro, out_dir = out_dir, quiet = quiet,
    return_data = FALSE)
  processing_files(c(census_2018_extracted = extracted_dir,
    census_2018_individual = here::here(out_dir, "census_2018_metro_individual.parquet"),
    census_2018_collapsed = here::here(out_dir, "census_2018_metro_collapsed.parquet")))
}

# ----------------------------------------------------------------------------------------
# Function: cdmx_prepare_census
#
#' @param cfg       list; Mexico City configuration.
#' @param inputs    named character; preserved extended 2020 census directory.
#' @param geography unused; census preparation selects municipality codes directly.
#' @param quiet     logical; suppress progress messages.
#' @return Validated paths to extracted checkpoints and individual/collapsed Parquets.
#' @details Extracts and harmonizes INEGI 2020 extended census microdata via
#   mexico_filter_census() and mexico_harmonize_census_data(), verifying archive counts.
# ----------------------------------------------------------------------------------------
cdmx_prepare_census <- function(cfg, inputs, geography = NULL, quiet = FALSE) {
  preflight_census_inputs("cdmx", inputs)
  extracted_dir <- here::here(cfg$out_dir, "census_extracted", "cdmx", "CPV2020_EXTENDED")
  extracted <- mexico_filter_census(census_dir = inputs["census_2020"],
    out_dir = extracted_dir, overwrite = TRUE, quiet = quiet)
  archives <- list.files(inputs["census_2020"],
    pattern = "Censo2020_CA_.*_csv\\.zip$", ignore.case = TRUE)
  if (nrow(extracted) != length(archives) || !all(file.exists(extracted$file))) {
    stop("Incomplete extended census extraction")
  }
  out_dir <- here::here(cfg$out_dir, "census", "cdmx_extended_2020")
  census <- mexico_harmonize_census_data(extract_index = extracted,
    metro_codes = cfg$cities_in_metro, out_dir = out_dir, quiet = quiet,
    return_data = FALSE)
  processing_files(c(extracted = extracted_dir,
    individual = here::here(out_dir, "census_metro_individual_2020.parquet"),
    collapsed = here::here(out_dir, "collapse_metro_area_2020.parquet")))
}

# ----------------------------------------------------------------------------------------
# Function: santiago_prepare_census
#
#' @param cfg       list; Santiago configuration.
#' @param inputs    named character; preserved 2017 census DuckDB path.
#' @param geography named character; upstream 2017 census-zone GeoPackage.
#' @param quiet     logical; suppress progress messages.
#' @return Validated paths to the database working copy and individual/collapsed Parquets.
#' @details Copies the preserved censo2017 database into work_dir and harmonizes 2017
#   census microdata matched to Gran Santiago zones via santiago_process_census_2017().
# ----------------------------------------------------------------------------------------
santiago_prepare_census <- function(cfg, inputs, geography, quiet = FALSE) {
  preflight_census_inputs("santiago", inputs)
  processing_files(geography, "geography")
  zones <- sf::st_read(geography["zones_2017"], quiet = quiet)
  out_2017 <- here::here(cfg$out_dir, "census", "santiago_2017")
  work_dir <- here::here(cfg$out_dir, "census_extracted", "santiago", "2017")
  census_2017 <- santiago_process_census_2017(sf_data = zones, match_col = "zona_id",
    out_dir = out_2017, source_db = inputs["census_2017"], work_dir = work_dir,
    quiet = quiet,
    return_data = FALSE)
  processing_files(c(working_copy = here::here(work_dir, "censo2017.duckdb"),
    individual_2017 = here::here(out_2017, "census_individual_2017.parquet"),
    collapsed_2017 = here::here(out_2017, "census_collapsed_2017.parquet")))
}

# ----------------------------------------------------------------------------------------
# Function: sao_paulo_prepare_census
#
#' @param cfg       list; São Paulo configuration.
#' @param inputs    named character; preserved 2010 population Parquet.
#' @param geography named character; upstream 2010 weighting-area GeoPackage.
#' @param quiet     logical; suppress progress messages.
#' @return Validated paths to individual and collapsed 2010 census Parquets.
#' @details Harmonizes IBGE 2010 population microdata matched to São Paulo weighting areas
#   via sp_process_census_2010(), returning file paths without holding records in RAM.
# ----------------------------------------------------------------------------------------
sao_paulo_prepare_census <- function(cfg, inputs, geography, quiet = FALSE) {
  processing_files(inputs, "census sources")
  processing_files(geography, "geography")
  weights <- sf::st_read(geography["weights"], quiet = quiet)
  out_dir <- here::here(cfg$out_dir, "census", "sao_paulo_2010")
  census <- sp_process_census_2010(sf_data = weights, out_dir = out_dir,
    source_file = inputs["census_2010"], quiet = quiet,
    return_data = FALSE)
  processing_files(c(individual = here::here(out_dir,
    "census_sp_individual_2010.parquet"),
    collapsed = here::here(out_dir, "census_sp_collapsed_2010.parquet")))
}
