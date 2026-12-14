# ============================================================================================
# IDB: Air monitoring
# ============================================================================================
#' @Goal: Configuration file for setup of packages and functions used in the project
# 
#' @Description: Attaches installed packages, pins the s2 geometry engine, and sources
#   shared processing modules for all `scripts/process_data/` recipes. Sourcing never
#   installs packages or runs analysis.
# 
#' @Date: Nov 2024
#' @Author: Marcos Paulo
# ============================================================================================
# List of required packages
pkgs <- c("archive", "arrow", "censobr", "data.table", "DBI", "doParallel",
    "dplyr", "duckdb", "exactextractr", "foreach", "geosphere", "here", "janitor",
    "lubridate", "memuse", "readr", "rio", "rlang", "rnaturalearth",
    "rnaturalearthdata", "sandwich", "sf", "stringi", "terra", "tibble", "tidyr",
    "tools", "XLConnect", "XML")

# Shared setup mechanism and leaf helpers (one copy for the whole project).
source(here::here("src", "general_utilities", "setup_packages.R"))
source(here::here("src", "general_utilities", "base_utils.R"))
source(here::here("src", "general_utilities", "source_provenance.R"))

attach_packages(pkgs)
rm(pkgs)

# Pin the geometry engine.
suppressMessages(sf::sf_use_s2(TRUE))

# Function definitions, split by theme. Nothing below runs; each file only defines.
source(here::here("src", "general_utilities", "process_data", "distances.R"))
source(here::here("src", "general_utilities", "process_data", "pollution_quality.R"))
source(here::here("src", "general_utilities", "process_data", "outliers.R"))
source(here::here("src", "general_utilities", "process_data", "idw_exposure.R"))
source(here::here("src", "general_utilities", "process_data", "geo_ids.R"))
source(here::here("src", "general_utilities", "process_data", "station_socio.R"))
source(here::here("src", "general_utilities", "process_data", "imputation.R"))
source(here::here("src", "general_utilities", "process_data", "diagnostics.R"))
source(here::here("src", "general_utilities", "process_data", "exposure_regressions.R"))


source(here::here("src", "general_utilities", "process_data", "specification_sensitivity",
                  "resolution_sensitivity.R"))

# Print a success message for when running inside Docker Container
cat("Config script parsed successfully!\n")
