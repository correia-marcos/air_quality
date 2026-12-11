# ============================================================================================
# IDB: Air monitoring — optional resolution analysis dependencies
# ============================================================================================
#' @Goal: Load only installed dependencies for the optional methodological workflow.
#' @Description: No installation, source acquisition, or manuscript execution occurs here.
#' @Summary: Load packages, shared analytical functions, and the paper theme.
#' @Date: September 2026
#' @Author: Marcos Paulo
# ============================================================================================
resolution_packages <- c("arrow", "data.table", "DBI", "duckdb", "dplyr", "sf",
                         "stringi", "sandwich", "ggplot2", "here")
for (package in resolution_packages) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Missing installed dependency: ", package, ". Restore the project environment.")
  }
}
suppressPackageStartupMessages(library(data.table))
suppressPackageStartupMessages(library(ggplot2))
suppressMessages(sf::sf_use_s2(TRUE))
source(here::here("src", "general_utilities", "base_utils.R"))
source(here::here("src", "general_utilities", "theme_paper.R"))
for (file in c("geo_ids.R", "distances.R", "idw_exposure.R",
               "exposure_regressions.R")) {
  source(here::here("src", "general_utilities", "process_data", file))
}
# Specification-sensitivity modules: shared primitives, the declared A/B/C variants and
# their workflow, review summaries, then Design A, the IDW grid, the specification panel
# and the station sets.
for (file in c("resolution_sensitivity.R", "resolution_specification.R",
               "resolution_workflow.R", "resolution_review.R", "design_a.R",
               "idw_grid.R", "specification_panel.R", "station_sets.R")) {
  source(here::here("src", "general_utilities", "process_data", "specification_sensitivity",
                    file))
}
rm(resolution_packages, package, file)
