# Manuscript dependencies: scientific objects and their saved checkpoints.
# Source reusable definitions only; none of these calls installs packages or runs analysis.
source(here::here("src", "general_utilities", "base_utils.R"), local = TRUE)
source(here::here("src", "general_utilities", "source_provenance.R"), local = TRUE)
source(here::here("src", "general_utilities", "paper_export.R"), local = TRUE)
source(here::here("src", "general_utilities", "theme_paper.R"), local = TRUE)
source(here::here("src", "general_utilities", "process_data", "geo_ids.R"), local = TRUE)
source(here::here("src", "general_utilities", "process_data", "education_levels.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "process_data", "station_temporal.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "process_data", "distances.R"), local = TRUE)
source(here::here("src", "general_utilities", "process_data", "outliers.R"), local = TRUE)
source(here::here("src", "general_utilities", "process_data", "pollution_quality.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "process_data", "idw_exposure.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "process_data", "station_socio.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "process_data", "imputation.R"), local = TRUE)
source(here::here("src", "general_utilities", "process_data", "diagnostics.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "process_data", "exposure_regressions.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "tables_images", "plot_layers.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "tables_images", "maps.R"), local = TRUE)
source(here::here("src", "general_utilities", "tables_images", "timeseries_hourly.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "tables_images", "exposure_figures.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "tables_images", "latex_tables.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "tables_images", "station_monitoring.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "tables_images", "imputation_diagnostics.R"),
       local = TRUE)
source(here::here("src", "general_utilities", "tables_images",
                  "concentration_distributions.R"),
       local = TRUE)
source(here::here("src", "city_specific", "registry.R"), local = TRUE)
load_city_modules()
source(here::here("config", "analysis_settings.R"), local = TRUE)
targets::tar_option_set(error = "stop", seed = manuscript_seed,
  packages = c("dplyr", "data.table", "lubridate", "ggplot2", "tidyr", "ggridges"))

# Each module returns ordinary declarations; no scientific recipe is executed here.
c(
  source(here::here("config", "targets", "inputs", "bogota.R"), local = TRUE)$value,
  source(here::here("config", "targets", "inputs", "cdmx.R"), local = TRUE)$value,
  source(here::here("config", "targets", "inputs", "santiago.R"), local = TRUE)$value,
  source(here::here("config", "targets", "inputs", "sao_paulo.R"), local = TRUE)$value,
  source(here::here("config", "targets", "inputs", "all_cities.R"), local = TRUE)$value,
  source(here::here("config", "targets", "inputs", "distances.R"), local = TRUE)$value,
  source(here::here("config", "targets", "inputs", "outliers.R"), local = TRUE)$value,
  source(here::here("config", "targets", "descriptives.R"), local = TRUE)$value,
  source(here::here("config", "targets", "monitoring.R"), local = TRUE)$value,
  source(here::here("config", "targets", "exposure.R"), local = TRUE)$value,
  source(here::here("config", "targets", "imputation.R"), local = TRUE)$value,
  source(here::here("config", "targets", "temporal.R"), local = TRUE)$value,
  source(here::here("config", "targets", "robustness.R"), local = TRUE)$value,
  source(here::here("config", "targets", "export.R"), local = TRUE)$value
)
