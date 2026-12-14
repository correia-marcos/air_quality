# ========================================================================================
# IDB: Air monitoring — city processing input/output contracts
# ========================================================================================
#' @Goal: Define and validate the offline input/output contracts for city processing.
#
#' @Description: Maps each city's preserved source files and canonical interim outputs,
#   checks required files and census archives before execution, orders stage
#   prerequisites, and dispatches the four city preparation stages. Shared by manual
#   recipes in scripts/process_data/inputs/ and target modules in config/targets/inputs/.
#
#' @Summary:
#   1.  processing_file_roles
#   2.  processing_files
#   3.  city_processing_inputs
#   4.  resolve_city_inputs
#   5.  city_processing_steps
#   6.  preflight_census_inputs
#   7.  city_geographic_outputs
#   8.  city_station_outputs
#   9.  city_pollution_outputs
#   10. run_city_processing
#   11. manuscript_city_config
#
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ----------------------------------------------------------------------------------------
# Function: processing_file_roles
#
#' @param paths    character; cached file paths returned by a file target.
#' @param contract named character; expected paths declaring each file's role.
#' @return Named character vector of paths in contract order; stops on any mismatch.
#' @details Targets strips vector names from file targets; this helper restores canonical
#   names by normalized path while rejecting missing, extra, or unexpected files.
# ----------------------------------------------------------------------------------------
processing_file_roles <- function(paths, contract) {
  index <- match(normalizePath(contract, mustWork = TRUE),
                 normalizePath(paths, mustWork = TRUE))
  if (anyNA(index) || length(paths) != length(contract)) {
    stop("Cached files do not match the declared processing contract")
  }
  setNames(unname(paths[index]), names(contract))
}

# ----------------------------------------------------------------------------------------
# Function: processing_files
#
#' @param paths character; required file or directory paths for a processing stage.
#' @param label character; stage or input description used in error messages.
#' @return The same character vector of paths after existence and non-empty checks.
#' @details Checks both individual files and recursive directory contents so offline
#   stages fail fast when preserved inputs or expected outputs are missing or empty.
# ----------------------------------------------------------------------------------------
processing_files <- function(paths, label = "processing outputs") {
  if (!is.character(paths) || !length(paths) || anyNA(paths)) {
    stop("No files declared for ", label)
  }
  missing <- !file.exists(paths)
  directories <- which(dir.exists(paths))
  for (i in directories) {
    missing[i] <- !length(list.files(paths[i], recursive = TRUE, all.files = TRUE,
                                    no.. = TRUE))
  }
  if (any(missing)) {
    stop("Missing or empty ", label, ": ", paste(paths[missing], collapse = ", "),
         ". Supply preserved inputs; processing does not acquire data.")
  }
  paths
}

# ----------------------------------------------------------------------------------------
# Function: city_processing_inputs
#
#' @param id  character; stable city slug ("bogota", "cdmx", "santiago", "sao_paulo").
#' @param cfg list; city paths and scientific configuration from src/city_specific/.
#' @return Named list of preserved source paths grouped by stage; creates no files.
#' @details Declares every preserved file or directory under cfg$dl_dir required by each
#   city's geography, stations_filter, pollution_parquet, and census stages.
# ----------------------------------------------------------------------------------------
city_processing_inputs <- function(id, cfg) {
  root <- cfg$dl_dir
  metro <- here::here(root, "metro_area")
  census <- here::here(root, "census")
  locations <- here::here(root, "ground_stations_geolocation")
  metadata <- here::here(root, "stations_metadata")
  primary <- here::here(root, "ground_stations")
  switch(id,
    bogota = list(
      geography = c(zip_mpio = here::here(metro, "SHP_MGN2018_INTGRD_MPIO.zip"),
        zip_manz = here::here(metro, "SHP_MGN2018_INTGRD_MANZ.zip"),
        zip_seccr = here::here(metro, "SHP_MGN2018_INTGRD_SECCR.zip"),
        localities = here::here(metro, "bogota_loca.gpkg")),
      stations_filter = c(locations = here::here(locations,
        "bogota_stations_location.csv"), metadata = metadata),
      pollution_parquet = c(primary = primary,
        secondary = here::here(root, "metro_ground_stations_hourly")),
      census = c(census_2018 = census)),
    cdmx = list(
      geography = c(zip = here::here(metro, "mg_2024_integrado.zip")),
      stations_filter = c(locations = here::here(locations,
        "all_station_location.csv")),
      pollution_parquet = c(primary = primary,
        secondary = here::here(root, "ground_stations_raw_missing_data")),
      census = c(census_2020 = census)),
    santiago = list(
      geography = c(metro_2017 = here::here(metro, "2017",
          "GRAN_SANTIAGO_13_metro.geojson"),
        zones_2017 = here::here(metro, "2017", "GRAN_SANTIAGO_13_zonas.geojson"),
        count_2017 = here::here(metro, "2017", "GRAN_SANTIAGO_13_count.json")),
      stations_filter = c(locations = here::here(metadata,
        "SINCA_metadata_stations_20260113_1616.csv")),
      pollution_parquet = c(primary = primary),
      census = c(census_2017 = here::here(census, "2017", "censo2017.duckdb"))),
    sao_paulo = list(
      geography = c(municipalities = here::here(metro, "sp_municipios.zip"),
        weights = here::here(metro, "sp_weighting_areas_2010.rds")),
      stations_filter = c(locations = here::here(metadata, "stations_metadata.csv")),
      pollution_parquet = c(primary = primary),
      census = c(census_2010 = here::here(census, "2010_population.parquet"))),
    stop("Unknown city: ", id))
}

# ----------------------------------------------------------------------------------------
# Function: resolve_city_inputs
#
#' @param id     character; city slug.
#' @param cfg    list; city configuration.
#' @param inputs optional named list of stage path overrides, or NULL for defaults.
#' @return Complete named input contract with any supplied stage overrides applied.
#' @details Validates that every overridden stage exists and supplies the exact named
#   source keys required by city_processing_inputs(), reordering them to canonical order.
# ----------------------------------------------------------------------------------------
resolve_city_inputs <- function(id, cfg, inputs = NULL) {
  defaults <- city_processing_inputs(id, cfg)
  if (is.null(inputs)) return(defaults)
  if (!is.list(inputs) || is.null(names(inputs)) || anyDuplicated(names(inputs)) ||
      any(!names(inputs) %in% names(defaults))) stop("Unknown input stage")
  for (stage in names(inputs)) {
    paths <- inputs[[stage]]
    if (!is.character(paths) || is.null(names(paths)) || anyDuplicated(names(paths)) ||
        !setequal(names(paths), names(defaults[[stage]]))) {
      stop("Supply every named source for stage: ", stage)
    }
    defaults[[stage]] <- paths[names(defaults[[stage]])]
  }
  defaults
}

# ----------------------------------------------------------------------------------------
# Function: city_processing_steps
#
#' @param id    character; city slug.
#' @param steps character; requested stage names.
#' @return List with element `stages`: ordered prerequisite closure of `steps`.
#' @details Enforces stage dependencies: pollution_parquet requires stations_filter;
#   stations_filter (and Santiago/São Paulo census joins) require geography first.
# ----------------------------------------------------------------------------------------
city_processing_steps <- function(id, steps) {
  order <- c("geography", "stations_filter", "pollution_parquet", "census")
  if (!is.character(steps) || !length(steps) || anyNA(steps) ||
      any(!steps %in% order)) stop("Unknown or empty processing steps")
  if ("pollution_parquet" %in% steps) steps <- c(steps, "stations_filter")
  if ("stations_filter" %in% steps ||
      ("census" %in% steps && id %in% c("santiago", "sao_paulo"))) {
    steps <- c(steps, "geography")
  }
  list(stages = order[order %in% steps])
}

# ----------------------------------------------------------------------------------------
# Function: preflight_census_inputs
#
#' @param id     character; city slug.
#' @param inputs named character; declared census files or directories for the city.
#' @return The validated `inputs` vector; stops on missing or malformed archives.
#' @details Verifies archive presence and required CSV members inside Bogotá, CDMX, and
#   Santiago 2024 ZIP archives before any extraction or disk write occurs.
# ----------------------------------------------------------------------------------------
preflight_census_inputs <- function(id, inputs) {
  # Verify declared paths exist before inspecting city-specific census archive members.
  processing_files(inputs, "census sources")
  if (id == "bogota" && "census_2018" %in% names(inputs)) {
    for (department in c("Bogot", "Cundinamarca")) {
      files <- list.files(inputs["census_2018"],
        pattern = paste0("2018.*", department, ".*\\.zip$"), ignore.case = TRUE)
      if (!length(files)) stop("Missing preserved 2018 census archive: ", department)
    }
  }
  if (id == "cdmx") {
    archives <- list.files(inputs["census_2020"],
      pattern = "Censo2020_CA_.*_csv\\.zip$", ignore.case = TRUE, full.names = TRUE)
    if (!length(archives)) stop("Missing preserved Censo2020_CA_*_csv.zip archives")
    for (archive in archives) {
      members <- utils::unzip(archive, list = TRUE)$Name
      if (!any(grepl("Personas[0-9]+\\.[Cc][Ss][Vv]$", members))) {
        stop("Census archive has no Personas CSV: ", archive)
      }
    }
  }
  if (id == "santiago" && "census_2024" %in% names(inputs)) {
    archive <- here::here(unname(inputs["census_2024"]), "chile_census_2024_people.zip")
    processing_files(archive, "2024 census archive")
    if (!any(grepl("\\.csv$", utils::unzip(archive, list = TRUE)$Name,
                   ignore.case = TRUE))) stop("2024 census archive has no CSV")
  }
  inputs
}

# ----------------------------------------------------------------------------------------
# Function: city_geographic_outputs
#
#' @param id  character; city slug.
#' @param cfg list; city configuration containing `out_dir`.
#' @return Named character vector of canonical GeoPackage paths; creates no files.
#' @details Returns the exact manuscript metropolitan-area and census-unit GeoPackage
#   destinations under data/interim/geospatial_data/<id>/.
# ----------------------------------------------------------------------------------------
city_geographic_outputs <- function(id, cfg) {
  names <- switch(id,
    bogota = c(metro_2018 = "bogota_area_metro_2018.gpkg",
      tracts_2018 = "bogota_area_metro_census_tracts_2018.gpkg"),
    cdmx = c(municipalities = "cdmx_area_metro_municipalities_2024.gpkg",
      metro = "cdmx_area_metro_2024.gpkg"),
    santiago = c(zones_2017 = "gran_santiago_zonas_2017.gpkg"),
    sao_paulo = c(municipalities = "sao_paulo_metro_2010.gpkg",
      weights = "sao_paulo_metro_2010_weighting_areas.gpkg"))
  setNames(here::here(cfg$out_dir, "geospatial_data", id, unname(names)), names(names))
}

# ----------------------------------------------------------------------------------------
# Function: city_station_outputs
#
#' @param id  character; city slug.
#' @param cfg list; city configuration containing `out_dir`.
#' @return Named character vector of filtered-station GeoPackage paths; creates no files.
#' @details Maps each city to its buffered monitoring-station GeoPackage path under
#   data/interim/geospatial_data/<id>/.
# ----------------------------------------------------------------------------------------
city_station_outputs <- function(id, cfg) {
  files <- switch(id,
    bogota = c(stations_2018 = "bogota_2018_stations_buffer_metro.gpkg"),
    cdmx = c(stations = "cdmx_stations_buffer_metro.gpkg"),
    santiago = c(stations = "gran_santiago_stations_buffer_metro_2017.gpkg"),
    sao_paulo = c(stations = "sao_paulo_stations_buffer_metro_2010.gpkg"))
  setNames(here::here(cfg$out_dir, "geospatial_data", id, unname(files)), names(files))
}

# ----------------------------------------------------------------------------------------
# Function: city_pollution_outputs
#
#' @param id  character; city slug.
#' @param cfg list; city configuration containing `out_dir`.
#' @return Validated named paths to the year-partitioned dataset and diagnostic sidecars.
#' @details Checks that the interim monitoring dataset contains non-empty `year=YYYY/`
#   Parquet partitions plus Bogotá/CDMX provenance sidecars before returning paths.
# ----------------------------------------------------------------------------------------
city_pollution_outputs <- function(id, cfg) {
  root <- here::here(cfg$out_dir, "monitoring_stations")
  dataset <- here::here(root, paste0(id, "_metro_dataset"))
  paths <- c(dataset = dataset)
  if (id == "bogota") paths <- c(paths,
    comparison = here::here(root, "bogota_rmcab_sisaire_comparison"))
  if (id == "cdmx") paths <- c(paths,
    source_manifest = here::here(root, "cdmx_metro_source_manifest.csv"),
    source_coverage = here::here(root, "cdmx_metro_source_coverage.csv"),
    station_columns = here::here(root, "cdmx_metro_station_columns.csv"))
  processing_files(paths)
  partitions <- list.files(dataset, pattern = "\\.parquet$", recursive = TRUE)
  if (!length(partitions) || any(!grepl("^year=[0-9]{4}/", partitions))) {
    stop("Expected nonempty year-partitioned Parquet dataset: ", dataset)
  }
  paths
}

# ----------------------------------------------------------------------------------------
# Function: run_city_processing
#
#' @param id     character; city slug.
#' @param cfg    list; city configuration.
#' @param steps  character; selected stage names (prerequisites added automatically).
#' @param inputs optional named list of explicit source overrides, or NULL for defaults.
#' @param quiet  logical; suppress progress messages.
#' @return Named list of stage-owned output path vectors; errors propagate immediately.
#' @details Preflights every required stage input before dispatching the city's four
#   preparation adapters in order, passing upstream geography and station paths forward.
# ----------------------------------------------------------------------------------------
run_city_processing <- function(id, cfg, steps, inputs = NULL, quiet = FALSE) {
  # Resolve prerequisite order, input overrides, and preflight checks before running.
  selection <- city_processing_steps(id, steps)
  inputs <- resolve_city_inputs(id, cfg, inputs)
  for (stage in selection$stages) {
    processing_files(inputs[[stage]], paste(id, stage, "inputs"))
    if (stage == "census") preflight_census_inputs(id, inputs$census)
  }

  # Dispatch each selected stage adapter in dependency order.
  functions <- switch(id,
    bogota = list(bogota_prepare_geography, bogota_prepare_stations,
                  bogota_prepare_pollution, bogota_prepare_census),
    cdmx = list(cdmx_prepare_geography, cdmx_prepare_stations,
                cdmx_prepare_pollution, cdmx_prepare_census),
    santiago = list(santiago_prepare_geography, santiago_prepare_stations,
                    santiago_prepare_pollution, santiago_prepare_census),
    sao_paulo = list(sao_paulo_prepare_geography, sao_paulo_prepare_stations,
                     sao_paulo_prepare_pollution, sao_paulo_prepare_census))
  names(functions) <- c("geography", "stations_filter", "pollution_parquet", "census")
  outputs <- list()
  for (stage in selection$stages) {
    if (!quiet) message("[", id, "] ", stage)
    args <- list(cfg = cfg, inputs = inputs[[stage]], quiet = quiet)
    if (stage %in% c("stations_filter", "census")) {
      args$geography <- outputs$geography
    }
    if (stage == "pollution_parquet") args$stations <- outputs$stations_filter
    outputs[[stage]] <- if (quiet) suppressMessages(do.call(functions[[stage]], args)) else
      do.call(functions[[stage]], args)
  }
  outputs
}

# ----------------------------------------------------------------------------------------
# Function: manuscript_city_config
#
#' @param cfg list; city configuration used by the manuscript targets graph.
#' @return Configuration with the canonical interim root required by downstream readers.
#' @details Manual city wrappers support separate output roots. The manuscript graph uses
#   the repository layout, isolated through Compose mounts during verification.
# ----------------------------------------------------------------------------------------
manuscript_city_config <- function(cfg) {
  root <- normalizePath(here::here("data", "interim"), mustWork = FALSE)
  if (!identical(normalizePath(cfg$out_dir, mustWork = FALSE), root)) {
    stop("The manuscript graph requires the canonical data/interim root. ",
         "Use isolated verification mounts, or a manual city wrapper for custom outputs.")
  }
  cfg
}
