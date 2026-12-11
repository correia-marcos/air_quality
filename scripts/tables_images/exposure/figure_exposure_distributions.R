# ========================================================================================
# IDB: Air monitoring
# ========================================================================================
#' @Goal: Plot the population-weighted exposure distribution of each education group.
#
#' @Description: Use the interpolation stage's adults, grouped into the paper's five
# education groups, and geographic exposure estimates at 3 and 20 km. Sum each group's
# adults within geographic units, then draw one raincloud per group: a half-violin of
# the weighted density above a box of weighted quantiles, with the existing upper-tail
# trimming rule. Individual records stay on disk; retain the smaller weight tables and
# plots in memory. Files are named distribution_<radius>km_<city>_<pollutant>.pdf.
#
#' @Summary:
#   I.   Import data: source functions and settings, set paths and read inputs.
#   II.  Process data: sum group weights and build the raincloud plots.
#   III. Save outputs: save the results in the same order.
#
#' @Date: November 2026
#' @Author: Marcos
# ========================================================================================

# ========================================================================================
# I: Import data
# ========================================================================================
# Source the scientific functions and their shared helpers
source(here::here("src", "general_utilities", "base_utils.R"))
source(here::here("src", "general_utilities", "process_data", "geo_ids.R"))
source(here::here("src", "general_utilities", "tables_images", "exposure_figures.R"))
source(here::here("src", "general_utilities", "theme_paper.R"))
source(here::here("config", "analysis_settings.R"))

# Use the manuscript font and theme
set_paper_theme()

# Set the IDW checkpoints and the figure destination
dir_idw    <- here::here("data", "processed", "idw_estimates")
outdir_fig <- here::here("results", "figures", "exposure")

# Define individual-group files; each file is shared by both interpolation radii
groups_bogota   <- here::here(dir_idw, "bogota_2018", "bogota_2018_indiv_groups.parquet")
groups_cdmx     <- here::here(dir_idw, "cdmx_2020", "cdmx_2020_indiv_groups.parquet")
groups_santiago <- here::here(dir_idw, "santiago_2017",
                              "santiago_2017_indiv_groups.parquet")
groups_sp <- here::here(dir_idw, "sao_paulo_2010", "sao_paulo_2010_indiv_groups.parquet")

# Read the geographic exposure tables for both radii
exposure_bogota   <- list()
exposure_cdmx     <- list()
exposure_santiago <- list()
exposure_sp       <- list()
for (radius_km in exposure_density_radii_km) {
  key <- as.character(radius_km)
  exposure_bogota[[key]] <- arrow::read_parquet(here::here(dir_idw,
    "bogota_2018", sprintf("bogota_2018_%dkm_idw_exposure.parquet", radius_km)))
  exposure_cdmx[[key]] <- arrow::read_parquet(here::here(dir_idw,
    "cdmx_2020", sprintf("cdmx_2020_%dkm_idw_exposure.parquet", radius_km)))
  exposure_santiago[[key]] <- arrow::read_parquet(here::here(dir_idw,
    "santiago_2017", sprintf("santiago_2017_%dkm_idw_exposure.parquet", radius_km)))
  exposure_sp[[key]] <- arrow::read_parquet(here::here(dir_idw,
    "sao_paulo_2010", sprintf("sao_paulo_2010_%dkm_idw_exposure.parquet", radius_km)))
}

# ========================================================================================
# II: Process data
# ========================================================================================
# Sum adult weights within each geographic unit and education group
weights_bogota   <- compute_exposure_group_weights(
  groups_file    = groups_bogota,
  group_of_level = education_group5_of_level)
weights_cdmx     <- compute_exposure_group_weights(
  groups_file    = groups_cdmx,
  group_of_level = education_group5_of_level)
weights_santiago <- compute_exposure_group_weights(
  groups_file    = groups_santiago,
  group_of_level = education_group5_of_level)
weights_sp       <- compute_exposure_group_weights(
  groups_file    = groups_sp,
  group_of_level = education_group5_of_level)

# Keep each radius and pollutant in a named plot collection
raincloud_bogota   <- list()
raincloud_cdmx     <- list()
raincloud_santiago <- list()
raincloud_sp       <- list()
for (radius_km in exposure_density_radii_km) {
  for (pollutant in summary_pollutants) {
    key <- paste(radius_km, pollutant, sep = "_")

    raincloud_bogota[[key]] <- plot_exposure_raincloud(
      exposure      = exposure_bogota[[as.character(radius_km)]],
      group_weights = weights_bogota,
      group_labels  = education_group5_labels,
      group_colours = exposure_group_colours,
      city_id       = "bogota_2018",
      buffer_km     = radius_km,
      pollutant     = pollutant,
      city_label    = "Bogotá",
      year_filter   = analysis_year)

    raincloud_cdmx[[key]] <- plot_exposure_raincloud(
      exposure      = exposure_cdmx[[as.character(radius_km)]],
      group_weights = weights_cdmx,
      group_labels  = education_group5_labels,
      group_colours = exposure_group_colours,
      city_id       = "cdmx_2020",
      buffer_km     = radius_km,
      pollutant     = pollutant,
      city_label    = "Mexico City",
      year_filter   = analysis_year)

    raincloud_santiago[[key]] <- plot_exposure_raincloud(
      exposure      = exposure_santiago[[as.character(radius_km)]],
      group_weights = weights_santiago,
      group_labels  = education_group5_labels,
      group_colours = exposure_group_colours,
      city_id       = "santiago_2017",
      buffer_km     = radius_km,
      pollutant     = pollutant,
      city_label    = "Santiago",
      year_filter   = analysis_year)

    raincloud_sp[[key]] <- plot_exposure_raincloud(
      exposure      = exposure_sp[[as.character(radius_km)]],
      group_weights = weights_sp,
      group_labels  = education_group5_labels,
      group_colours = exposure_group_colours,
      city_id       = "sao_paulo_2010",
      buffer_km     = radius_km,
      pollutant     = pollutant,
      city_label    = "São Paulo",
      year_filter   = analysis_year)

  }
}

# ========================================================================================
# III: Save outputs
# ========================================================================================
# Save one PDF per radius, city and pollutant, named by its radius
dir.create(outdir_fig, recursive = TRUE, showWarnings = FALSE)
for (radius_km in exposure_density_radii_km) {
  for (pollutant in summary_pollutants) {
    key  <- paste(radius_km, pollutant, sep = "_")
    stem <- paste0("distribution_", radius_km, "km_")
    ggplot2::ggsave(
      filename  = here::here(outdir_fig, paste0(stem, "bogota_", pollutant, ".pdf")),
      plot      = raincloud_bogota[[key]],
      device    = grDevices::cairo_pdf,
      width     = 8, height = 5.5, dpi = 300,
      bg        = "white", limitsize = FALSE)

    ggplot2::ggsave(
      filename  = here::here(outdir_fig, paste0(stem, "mexico_", pollutant, ".pdf")),
      plot      = raincloud_cdmx[[key]],
      device    = grDevices::cairo_pdf,
      width     = 8, height = 5.5, dpi = 300,
      bg        = "white", limitsize = FALSE)

    ggplot2::ggsave(
      filename  = here::here(outdir_fig, paste0(stem, "santiago_", pollutant, ".pdf")),
      plot      = raincloud_santiago[[key]],
      device    = grDevices::cairo_pdf,
      width     = 8, height = 5.5, dpi = 300,
      bg        = "white", limitsize = FALSE)

    ggplot2::ggsave(
      filename  = here::here(outdir_fig, paste0(stem, "saopaulo_", pollutant, ".pdf")),
      plot      = raincloud_sp[[key]],
      device    = grDevices::cairo_pdf,
      width     = 8, height = 5.5, dpi = 300,
      bg        = "white", limitsize = FALSE)

  }
}
