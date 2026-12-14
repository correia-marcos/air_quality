# ========================================================================================
# IDB: Air monitoring
# ========================================================================================
#' @Goal: Descriptive summary tables of the Design A specification-sensitivity panel.
#
#' @Description: Reads the Design A specification panel (build_specification_panel.R) and
# its variance shares (estimate_specification_variance_decomposition.R). Summarizes how
# much the education gap varies across the full specification grid and how much each
# choice dimension (geographic support, education grouping, IDW buffer and IDW exponent)
# moves the gap: city-by-outcome tables in native outcome units alongside an
# equal-weighted cross-city summary on dimensionless scales (baseline exposure SDs and
# ANOVA variance shares). Writes CSV and LaTeX tabular files to
# results/tables/specification_sensitivity/panel/. Estimates nothing new.
#
#' @Summary:
#   I.   Import data: functions, labels and the saved specification panel and shares.
#   II.  Process data: overall, by-choice, by-level and cross-city tables and LaTeX.
#   III. Save outputs: CSV tables and LaTeX tabulars in the same order.
#
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ========================================================================================
# I: Import data
# ========================================================================================
# Load the specification-sensitivity functions and the LaTeX table formatters
source(here::here("src", "general_utilities", "config_utils_resolution.R"))
source(here::here("src", "general_utilities", "tables_images", "latex_tables.R"))
source(here::here("src", "general_utilities", "tables_images", "specification_sensitivity",
                  "specification_tables.R"))

# Settings: analytical choices and publication display labels
choices        <- c("level", "grouping", "buffer_km", "distance_power")
city_labels    <- c(bogota_2018 = "Bogotá", santiago_2017 = "Santiago",
                    sao_paulo_2010 = "São Paulo")
choice_labels  <- c(level = "Geographic support", grouping = "Education grouping",
                    buffer_km = "IDW buffer", distance_power = "IDW exponent")
outcome_labels <- c(avg_pm10 = "PM10 mean", hrs_d_pm10_it1 = "PM10 IT1 hours",
                    hrs_d_pm10_it2 = "PM10 IT2 hours", avg_pm25 = "PM2.5 mean",
                    hrs_d_pm25_it1 = "PM2.5 IT1 hours", hrs_d_pm25_it2 = "PM2.5 IT2 hours")
metric_labels  <- c(all_metrics = "All outcomes", annual_mean = "Annual mean",
                    hours_it1 = "IT1 hours", hours_it2 = "IT2 hours")

# Set the input and output folders
dir_panel  <- here::here("data", "processed", "resolution_sensitivity",
                         "specification_panel")
dir_tables <- here::here("results", "tables", "specification_sensitivity", "panel")

# Read the specification panel and the ANOVA variance shares
panel            <- as.data.table(arrow::read_parquet(file.path(
  dir_panel, "specification_panel.parquet")))
variance_indices <- as.data.table(arrow::read_parquet(file.path(
  dir_panel, "variance_decomposition_indices.parquet")))

# Set the output files
csv_overall    <- file.path(dir_tables, "specification_descriptives_overall.csv")
tex_overall    <- file.path(dir_tables, "specification_descriptives_overall.tex")
csv_by_choice  <- file.path(dir_tables, "specification_descriptives_by_choice.csv")
tex_by_choice  <- file.path(dir_tables, "specification_descriptives_by_choice.tex")
csv_by_level   <- file.path(dir_tables, "specification_descriptives_by_level.csv")
csv_cross_city <- file.path(dir_tables, "specification_descriptives_cross_city.csv")
tex_cross_city <- file.path(dir_tables, "specification_descriptives_cross_city.tex")

# ========================================================================================
# II: Process data
# ========================================================================================
# 1. Overall spread across all specifications within each city and outcome
overall_summary <- specification_overall_summary(panel = panel)

# 2. Spread attributable to each choice dimension (OAT, conditional slices and ANOVA)
choice_summary <- specification_choice_summary(panel            = panel,
                                               choices          = choices,
                                               variance_indices = variance_indices)

# 3. Marginal distribution for every individual value of each choice
level_summary <- specification_level_summary(panel   = panel,
                                             choices = choices)

# 4. Equal-weighted cross-city summary on dimensionless scales
cross_city_summary <- specification_cross_city_summary(choice_summary = choice_summary)

# 5. Format the overall, by-choice and cross-city summaries as bare LaTeX tabulars
overall_latex <- latex_specification_overall(overall_dt     = overall_summary,
                                             city_labels    = city_labels,
                                             outcome_labels = outcome_labels)

choice_latex <- latex_specification_by_choice(choice_dt      = choice_summary,
                                              city_labels    = city_labels,
                                              outcome_labels = outcome_labels,
                                              choice_labels  = choice_labels)

cross_city_latex <- latex_specification_cross_city(cross_city_dt = cross_city_summary,
                                                   metric_labels = metric_labels,
                                                   choice_labels = choice_labels)

# ========================================================================================
# III: Save outputs
# ========================================================================================
# Save the descriptive CSVs and LaTeX tabulars in the same order
dir.create(dir_tables, recursive = TRUE, showWarnings = FALSE)
fwrite(overall_summary, csv_overall)
write_latex_table(overall_latex, tex_overall)
fwrite(choice_summary, csv_by_choice)
write_latex_table(choice_latex, tex_by_choice)
fwrite(level_summary, csv_by_level)
fwrite(cross_city_summary, csv_cross_city)
write_latex_table(cross_city_latex, tex_cross_city)
