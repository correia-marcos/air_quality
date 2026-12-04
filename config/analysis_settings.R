# Shared analytical choices. Source this file explicitly in scripts and _targets.R.
# City definitions and source locations remain in src/city_specific/. Sections follow the
# analysis folders of scripts/ and config/targets/, in pipeline order.

# ========================================================================================
# Shared
# ========================================================================================
# The year analysed, the seed of the manuscript targets graph and the pollutants reported
# by the descriptive, monitoring and density summaries.
analysis_year <- 2023L
manuscript_seed <- 20230901L
summary_pollutants <- c("pm10", "pm25")

# Education levels: the six harmonized levels of adults (25+) by completed schooling,
# lowest first. Each census file carries edu_level and its six 0/1 bands
# (assign_education_levels(): 0; under 12; 12; 13-16; 17; 18 or more years).
education_level_bands <- c("no_education", "high_school_incomplete",
                           "high_school_complete", "college_incomplete",
                           "college_complete", "graduate_educ")
education_level_labels <- c("None", "Below secondary", "Secondary", "Some tertiary",
                            "Bachelor's", "Graduate")

# Socioeconomic groups of the paper: five groups that merge bachelor's and graduate
# degrees, the group of each level. Bachelor's or more is the reference group; the
# tables test adults below a bachelor's degree (levels 1-4) against the rest (5-6).
education_group5_of_level <- c(1L, 2L, 3L, 4L, 5L, 5L)
education_group5_labels <- c("None", "Below secondary", "Secondary", "Some tertiary",
                             "Bachelor's or more")
education_bachelor_of_level <- c(1L, 1L, 1L, 1L, 2L, 2L)
education_bachelor_labels <- c("Below bachelor's", "Bachelor's or more")

# The robustness groups: three attainment groups that merge the six levels, the group of
# each level, lowest level first. The six levels themselves, Graduate as the reference,
# are a second robustness check.
education_group3_of_level <- c(1L, 1L, 2L, 2L, 3L, 3L)
education_group3_labels <- c("Below secondary", "Secondary to some tertiary",
                             "Bachelor's or more")

# ========================================================================================
# Inputs
# ========================================================================================
# Distances use the metro-centred AEQD projection and an internal polygon point.
distance_metric <- "aeqd"
distance_representative_point <- "point_on_surface"

# Gross-value screening precedes statistical cleaning; NULL disables bounds.
pollution_upper_bounds <- c(pm25 = 2000, pm10 = 6000) # Equality passes

# Outliers (doc/reference/outlier_cleaning.md): test the readings above the station-month
# quantile; keep those within the SD band of their adjacent hours or nearest station.
# A reading without adjacent hours still gets the spatial check ("continue"), the
# second-nearest station replaces a nearest one without a reading ("second"), and a
# neighbour must report the pollutant during the year ("with_data").
outlier_quantile <- 0.99
outlier_sd_band <- 2
outlier_missing_temporal <- "continue"
outlier_missing_neighbor <- "second"
outlier_neighbor_eligibility <- "with_data"

# ========================================================================================
# Descriptives
# ========================================================================================
# Missingness uses the cleaned panels, which hold every calendar hour. Proportions are
# computed for every dimension; the station, month and hour tables are rendered, outside
# the manuscript.
missing_dimensions <- c("station", "month", "hour", "day_of_week")
missing_table_dimensions <- c("station", "month", "hour")

# Readings by education level, reported as available shares. "idw" follows the paper:
# each station's share is averaged into the census units within the buffer with
# inverse-distance weights (idw_distance_power), then into adults and their education
# levels. "nearest_unit", the earlier table, gives each station the education quintile of
# its nearest census unit. Both use only the stations reporting each pollutant in
# analysis_year, as in the station table.
availability_report     <- "available"
missing_group_method    <- "idw"
missing_group_buffer_km <- 3

# Distance-band descriptions (Tables A and B) use cumulative radii. The shares and means
# below cover residents of all ages with a recorded value; São Paulo keeps its formal and
# informal employees.
distance_band_radii_km <- c(1, 3, 5, 10, 20)

band_shares_bogota   <- c("Share of adults" = "adult")
band_shares_cdmx     <- c("Share of adults" = "adult")
band_shares_santiago <- c("Share of adults" = "adult")
band_shares_sp       <- c("Share of adults" = "adult",
                          "Share of formal employees" = "formal_emp",
                          "Share of informal employees" = "informal_emp")

# Age is stored in raw_p09 in Santiago 2017, which supplies no income measure.
band_means_bogota   <- c("Mean age" = "age",
                         "Mean years of schooling" = "educ_years")
band_means_cdmx     <- c("Mean age" = "age",
                         "Mean years of schooling" = "educ_years",
                         "Mean income" = "income")
band_means_santiago <- c("Mean age" = "raw_p09",
                         "Mean years of schooling" = "educ_years")
band_means_sp       <- c("Mean age" = "age",
                         "Mean years of schooling" = "educ_years",
                         "Mean income" = "income")

# The six education levels as shares of the adults (25+) who report schooling, the
# population of the socioeconomic groups; the six shares sum to 1 in every band.
band_education_shares <- stats::setNames(education_level_bands,
                                         paste("Adults 25+ by education:",
                                               education_level_labels))

# ========================================================================================
# Monitoring
# ========================================================================================
# Station context and coverage figures: buffer radii and the WHO interim targets IT1, IT2.
station_context_buffer_km <- 3
monitoring_radii_km <- c(3, 5, 10)
station_who_thresholds <- list(pm10 = c(it1 = 150, it2 = 100),
                               pm25 = c(it1 = 75, it2 = 50))

# Scatter outcomes, with the filename suffixes the manuscript uses.
station_scatter_labels <- c(
  hrs_d_pm10_it1 = "Hours above PM10 IT1 in 2023",
  hrs_d_pm25_it1 = "Hours above PM2.5 IT1 in 2023",
  hrs_d_pm10_it2 = "Hours above PM10 IT2 in 2023",
  hrs_d_pm25_it2 = "Hours above PM2.5 IT2 in 2023",
  avg_pm10 = "Mean annual PM10 concentration in 2023",
  avg_pm25 = "Mean annual PM2.5 concentration in 2023")
station_scatter_tags <- c(
  hrs_d_pm10_it1 = "2023",
  hrs_d_pm25_it1 = "pm25_2023",
  hrs_d_pm10_it2 = "IT2_2023",
  hrs_d_pm25_it2 = "IT2_pm25_2023",
  avg_pm10 = "2023_pm10mean",
  avg_pm25 = "2023_pm25mean")

# ========================================================================================
# Exposure
# ========================================================================================
# IDW runs 3 km for the exposure analysis and 20 km for the density figures and the
# specification sensitivity; the regressions use exposure_buffers_km.
idw_buffers_km <- c(3, 20)
idw_distance_power <- 1
exposure_buffers_km <- 3L
exposure_density_radii_km <- c(3, 20)

# Fill of each education group in the exposure distribution figures, lowest first: one
# blue hue from light to dark, so the order reads in colour and in greyscale.
exposure_group_colours <- c("#84b9f3", "#519ced", "#257de0", "#1b64be", "#0e3d7e")

# City labels, panel order and file names of the exposure figures and tables. The
# Santiago (comuna, 2024) entries serve figure_santiago_2024_exposure.R.
exposure_city_labels <- c(Bogota = "Bogotá", CDMX = "Mexico City", 
                          Santiago = "Santiago", `Sao Paulo` = "São Paulo",
                          `Santiago (comuna, 2024)` = "Santiago (commune, 2024 census)")
exposure_city_files   <- c(Bogota = "bogota", CDMX = "mexico_city",
                          Santiago = "santiago", `Sao Paulo` = "sao_paulo",
                          `Santiago (comuna, 2024)` = "santiago_comuna_2024")
exposure_paper_files  <- c(bogota = "bogota", mexico_city = "mexico",
                          santiago = "santiago", sao_paulo = "saopaulo")
exposure_table_cities_edu <- c("Bogota", "CDMX", "Santiago", "Sao Paulo")
exposure_table_cities_inc <- c("CDMX", "Sao Paulo")
exposure_table_labels_edu <- c(Bogota = "Bogotá", CDMX = "Mexico City",
                               Santiago = "Santiago", `Sao Paulo` = "São Paulo")
exposure_table_labels_inc <- c(CDMX = "Mexico City (income quintiles)",
                               `Sao Paulo` = "São Paulo (income deciles)")

# DuckDB memory limit (GB) of every IDW run. "auto" uses this machine's or container's
# memory minus 8 GB left for R; change it with a number. Above the limit DuckDB spills to
# disk instead of failing (this is a machine resource, not a shared analytical choice).
idw_duckdb_mem_gb <- "auto"

# ========================================================================================
# Imputation
# ========================================================================================
# Exposure by education level with imputed hourly readings.
imputation_year <- 2023L
imputed_exposure_buffer_km <- 3
imputation_pollutants <- c("pm10", "pm25")

# ========================================================================================
# Temporal
# ========================================================================================
# Density evaluation limits and styling; bandwidths retain all finite observations.
kernel_reference_years <- c(2019L, 2022L)
kernel_pm10_limit <- 500
kernel_pm25_limit <- 100
kernel_pm25_reference_limit <- 250
kernel_city_colours <- c("Bogotá" = "black", "Mexico City" = "black",
                         "São Paulo" = "black", "Santiago" = "red")
kernel_city_linetypes <- c("Bogotá" = "solid", "Mexico City" = "dashed",
                           "São Paulo" = "dotdash", "Santiago" = "solid")

# ========================================================================================
# Robustness
# ========================================================================================
# The 5 km buffer repeats IDW and the group regressions. Individual-level regressions use
# the exposure at individual_exposure_buffer_km. The three attainment groups
# (education_group3_of_level) and the six education levels repeat the group regressions
# at group3_exposure_buffer_km and level6_exposure_buffer_km.
robustness_buffer_km <- 5L
individual_exposure_buffer_km <- 3L
group3_exposure_buffer_km <- 3L
level6_exposure_buffer_km <- 3L

# ========================================================================================
# Specification sensitivity
# ========================================================================================
# Designs A/B/C run for three cities on each declared variant: one IDW buffer and one
# individual education grouping. Each id names its target and fixes its output folder
# and file prefix (resolution_specification()). The paper baseline is the comparison of
# adults below a bachelor's degree with the rest (edu_bachelor) at 3 km. Other groupings
# reuse the quintile run's Design B exposure at the same buffer, so the quintile runs
# come first.
resolution_cities <- c("bogota_2018", "santiago_2017", "sao_paulo_2010")
resolution_specifications <- list(
  quintile_3km          = list(buffer_km = 3,  grouping = "edu_quintile"),
  quintile_20km         = list(buffer_km = 20, grouping = "edu_quintile"),
  quintile_split_3km    = list(buffer_km = 3,  grouping = "edu_quintile_split"),
  quintile_split_20km   = list(buffer_km = 20, grouping = "edu_quintile_split"),
  education_group3_3km  = list(buffer_km = 3,  grouping = "edu_group3"),
  education_group3_20km = list(buffer_km = 20, grouping = "edu_group3"),
  education_group5_3km  = list(buffer_km = 3,  grouping = "edu_group5"),
  education_group5_20km = list(buffer_km = 20, grouping = "edu_group5"),
  education_level_3km   = list(buffer_km = 3,  grouping = "edu_level"),
  education_level_20km  = list(buffer_km = 20, grouping = "edu_level"),
  bachelor_3km          = list(buffer_km = 3,  grouping = "edu_bachelor"),
  bachelor_20km         = list(buffer_km = 20, grouping = "edu_bachelor"))
# Review figures are drawn for the 3 km variants, the paper baseline first.
resolution_figure_specifications <- c("bachelor_3km", "education_group5_3km",
                                      "education_level_3km", "quintile_3km",
                                      "quintile_split_3km", "education_group3_3km")
# DuckDB memory limit (GB) of the Design B rebuild. Choose based on your machine's limits.
resolution_duckdb_mem_gb <- 32

# IDW buffer x exponent grid on which Design A is estimated.
resolution_grid_buffers_km      <- c(1, 2, 3, 5, 8, 10, 12, 15, 17, 20)
resolution_grid_distance_powers <- c(1, 2)
# Exponent 2 runs on a subset of the buffers, a reduction for the runtime budget of the
# 14 October 2026 run; exponent 1 runs on every buffer.
resolution_grid_power2_buffers_km <- c(1, 2, 3, 5, 8, 10, 12, 15, 17, 20)

# Station sets keep stations with valid hours in analysis_year. A station enters a set
# for a pollutant when that pollutant and every pollutant in `require` have valid hours
# in at least `min_months` months; a month counts when it has at least one valid hour.
# Sets run with exponent 1.
resolution_station_sets <- list(
  both_pollutants = list(require = c("pm10", "pm25"), min_months = 1L),
  three_months    = list(require = character(),       min_months = 3L),
  six_months      = list(require = character(),       min_months = 6L),
  nine_months     = list(require = character(),       min_months = 9L),
  twelve_months   = list(require = character(),       min_months = 12L))
resolution_station_set_buffers_km <- c(1, 2, 3, 5, 10, 20)

# The six education levels, the five groups, the bachelor's comparison and the three
# attainment groups are set under Shared above.
# Level-to-group maps of the merged groupings, passed to the Design runs by name.
education_group_maps <- list(edu_group3   = education_group3_of_level,
                             edu_group5   = education_group5_of_level,
                             edu_bachelor = education_bachelor_of_level)

# Figure labels, headline contrast and caption for each grouping.
resolution_grouping_labels <- list(
  edu_quintile = list(
    group_labels = paste0("Q", 1:5),
    group_name   = "quintiles",
    gap_label    = "Q1 - Q5",
    profile_note = paste("Group means use existing person weights;",
                         "consult coverage tables for each population.")),
  edu_quintile_split = list(
    group_labels = paste0("Q", 1:5),
    group_name   = "quintiles",
    gap_label    = "Q1 - Q5 (split ties)",
    profile_note = paste("Quintiles with tied schooling values split proportionally",
                         "across adjacent quintiles; group means use person weights.")),
  edu_group3 = list(
    group_labels = education_group3_labels,
    group_name   = "groups",
    gap_label    = "Below secondary - Bachelor's+",
    profile_note = paste("Three harmonized attainment groups; group means use person",
                         "weights. Bogota records the level reached, so adults who left",
                         "a level unfinished count as completing it.")),
  edu_group5 = list(
    group_labels = education_group5_labels,
    group_name   = "groups",
    gap_label    = "None - Bachelor's+",
    profile_note = paste("The paper's five education groups; group means use existing",
                         "person weights. Bogota's 'Some tertiary' includes completed",
                         "tecnica and normalista.")),
  edu_level = list(
    group_labels = education_level_labels,
    group_name   = "levels",
    gap_label    = "None - Graduate",
    profile_note = paste("Harmonized education levels; group means use existing person",
                         "weights. Bogota's 'Some tertiary' includes completed tecnica",
                         "and normalista.")),
  edu_bachelor = list(
    group_labels = education_bachelor_labels,
    group_name   = "groups",
    gap_label    = "Below bachelor's - Bachelor's+",
    profile_note = paste("Adults without a bachelor's degree (education levels 1-4)",
                         "against the rest; group means use existing person weights.")))

# ========================================================================================
# Not in the paper
# ========================================================================================
# Santiago 2024 groups residents by 2024 commune; IDW and exposure use these buffers.
santiago_2024_buffers_km <- c(3L, 5L)

# Satellite extraction choices live in config/merra2_settings.R.
