# ============================================================================================
# IDB: Air monitoring
# ============================================================================================
#' @Goal: Configuration file for setup of packages and functions used in the project
# 
#' @Description: Attaches installed packages, loads the paper theme, and sources shared
#   plotting and table modules for all `scripts/tables_images/` recipes. Sourcing never
#   installs packages or runs analysis.
# 
#' @Date: Nov 2024
#' @Author: Marcos Paulo
# ============================================================================================

# List of required packages
pkgs <- c("arrow", "cowplot", "data.table", "dplyr", "ggmap", "ggplot2", "ggspatial",
    "ggridges", "haven", "here", "htmltools", "kableExtra", "leaflet", "lubridate",
    "rlang", "rnaturalearth", "rnaturalearthdata", "rnaturalearthhires", "sp", "sf",
    "showtext", "terra", "tidyr", "viridisLite", "viridis", "zoo")

# Shared setup mechanism, leaf helpers and the paper theme (one copy project-wide).
source(here::here("src", "general_utilities", "setup_packages.R"))
source(here::here("src", "general_utilities", "base_utils.R"))
source(here::here("src", "general_utilities", "theme_paper.R"))

attach_packages(pkgs)
rm(pkgs)

# Function definitions, split by theme. Nothing below runs; each file only defines.
# Two process modules come first. geo_ids.R because the map figures reconcile ids against
# the census the same way the process stage does, so a width mismatch leaves no unit
# unshaded; exposure_regressions.R because the exposure figures locate their inputs with
# idw_artifact_path(), rather than rebuilding the artifact naming a second time.
source(here::here("src", "general_utilities", "process_data", "geo_ids.R"))
source(here::here("src", "general_utilities", "process_data", "exposure_regressions.R"))
source(here::here("src", "general_utilities", "tables_images", "maps.R"))
source(here::here("src", "general_utilities", "tables_images", "timeseries_hourly.R"))
source(here::here("src", "general_utilities", "tables_images", "exposure_figures.R"))
source(here::here("src", "general_utilities", "tables_images", "latex_tables.R"))
source(here::here("src", "general_utilities", "tables_images", "station_monitoring.R"))
source(here::here("src", "general_utilities", "tables_images", "imputation_diagnostics.R"))
source(here::here("src", "general_utilities", "tables_images",
                  "concentration_distributions.R"))


# Print a success message for when running inside Docker Container
cat("Config script parsed successfully!\n")
