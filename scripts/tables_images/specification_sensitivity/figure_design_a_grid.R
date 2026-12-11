# ========================================================================================
# IDB: Air monitoring
# ========================================================================================
#' @Goal: Figures of the Design A buffer x exponent grid and its variance decomposition.
#
#' @Description: Reads the Design A grid tables (estimate_design_a_grid.R) and the
# variance shares (estimate_specification_variance_decomposition.R). Plots the
# lowest-minus-highest education gap against the IDW buffer by exponent (1, 2, 3, 5) at
# the finest support, by geographic support at exponent 1, the exponent 2 minus exponent 1
# difference by support, the samples and station weights behind each buffer, the
# fixed-sample exposure-versus-sample decomposition around the 3 km baseline (both as
# changes from 3 km and in unnormalized outcome levels), and the variance shares of each
# choice. The paper baseline only (below a bachelor's degree against the rest); other
# groupings are in the tables. Writes PDFs to
# results/figures/specification_sensitivity/design_a/. Estimates nothing.
#
#' @Summary:
#   I.   Import data: functions, settings and the saved grid tables.
#   II.  Process data: plotting tables and named plot objects.
#   III. Save outputs: the figures in the same order.
#
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ========================================================================================
# I: Import data
# ========================================================================================
# Load the functions, shared settings, the grid figures and the paper theme
source(here::here("src", "general_utilities", "config_utils_resolution.R"))
source(here::here("config", "analysis_settings.R"))
source(here::here("src", "general_utilities", "tables_images", "specification_sensitivity",
                  "design_a_grid.R"))
set_paper_theme(base_size = 10)

# Settings: cities, pollutants and the labels of choices and outcomes
cities             <- c("bogota_2018", "santiago_2017", "sao_paulo_2010")
city_labels        <- c(bogota_2018 = "Bogota", santiago_2017 = "Santiago",
                        sao_paulo_2010 = "Sao Paulo")
pollutant_names    <- c(pm10 = "PM10", pm25 = "PM2.5")
choice_labels      <- c(level = "Geographic support", grouping = "Education grouping",
                        buffer_km = "IDW buffer", distance_power = "IDW exponent")
outcome_labels     <- c(avg_pm10 = "PM10 mean", hrs_d_pm10_it1 = "PM10 h >= IT1",
                        hrs_d_pm10_it2 = "PM10 h >= IT2", avg_pm25 = "PM2.5 mean",
                        hrs_d_pm25_it1 = "PM2.5 h >= IT1",
                        hrs_d_pm25_it2 = "PM2.5 h >= IT2")
baseline_gap_label <- resolution_grouping_labels$edu_bachelor$gap_label

# Set the folders
dir_inputs  <- here::here("data", "interim", "resolution_sensitivity")
dir_grid    <- here::here("data", "processed", "resolution_sensitivity", "design_a_grid")
dir_panel   <- here::here("data", "processed", "resolution_sensitivity",
                          "specification_panel")
dir_figures <- here::here("results", "figures", "specification_sensitivity", "design_a")

# Read the grid tables, the variance shares and the support ladders
read_grid <- function(name) as.data.table(arrow::read_parquet(file.path(dir_grid,
  paste0("design_a_grid_", name, ".parquet"))))
contrasts        <- read_grid("contrasts")
samples          <- read_grid("samples")
station_weights  <- read_grid("station_weights")
decomposition    <- read_grid("decomposition")
variance_indices <- as.data.table(arrow::read_parquet(file.path(dir_panel,
  "variance_decomposition_indices.parquet")))
ladders <- rbindlist(lapply(cities, function(city) {
  fread(file.path(dir_inputs, city, "levels.csv"))[, city_id := city]
}))

# Set the output files
polls             <- names(pollutant_names)
pdf_by_exponent   <- file.path(dir_figures, paste0("design_a_grid_by_exponent_",
                                                   polls, ".pdf"))
pdf_by_support    <- file.path(dir_figures, paste0("design_a_grid_by_support_",
                                                   polls, ".pdf"))
pdf_exponent_diff <- file.path(dir_figures,
  paste0("design_a_grid_exponent2_vs_1_by_support_", polls, ".pdf"))
pdf_samples       <- file.path(dir_figures, "design_a_grid_samples.pdf")
pdf_decomp_change <- file.path(dir_figures, paste0("design_a_grid_decomposition_change_",
                                                   polls, ".pdf"))
pdf_decomp_levels <- file.path(dir_figures, paste0("design_a_grid_decomposition_levels_",
                                                   polls, ".pdf"))
pdf_variance      <- file.path(dir_figures, "variance_decomposition.pdf")
names(pdf_by_exponent) <- names(pdf_by_support) <- names(pdf_exponent_diff) <- polls
names(pdf_decomp_change) <- names(pdf_decomp_levels) <- polls

# ========================================================================================
# II: Process data
# ========================================================================================
# 1. Baseline gaps (below a bachelor's degree against the rest) with panel labels;
#    supports numbered from the finest (1)
baseline_gaps <- design_a_panel_labels(contrasts[grouping == "edu_bachelor"], city_labels)
baseline_gaps <- merge(baseline_gaps, ladders[, .(city_id, level, fine_to_coarse)],
                       by = c("city_id", "level"))
power_levels <- paste("Exponent", sort(unique(baseline_gaps$distance_power)))
baseline_gaps[, `:=`(
  pollutant = fifelse(grepl("pm25", outcome), "pm25", "pm10"),
  exponent  = factor(paste("Exponent", distance_power), levels = power_levels),
  support   = factor(fifelse(fine_to_coarse == 1, "1 (finest)",
                             as.character(fine_to_coarse))))]
support_caption <- paste("Supports, finest (1) to coarsest:",
  "Bogota fine unit, seccion, sector, localidad/municipio, municipio;",
  "Santiago zona, distrito, comuna; Sao Paulo area de ponderacao, municipio.",
  "\nDesign A (exposure aggregation): people at each buffer are fixed across supports;",
  "samples grow with the buffer. Dashed line: 3 km, the paper's buffer.")

plots_by_exponent <- lapply(polls, function(poll) {
  plot_design_a_gap_by_buffer(
    x         = baseline_gaps[pollutant == poll & fine_to_coarse == 1],
    series    = "exponent",
    title     = paste0(pollutant_names[[poll]],
                       ": exposure gap by IDW buffer and distance exponent ",
                       "(finest support)"),
    gap_label = baseline_gap_label,
    caption   = paste("Finest support, Design A (below a bachelor's degree against the",
                      "rest). Each buffer has its own sample, which does not depend on",
                      "the exponent. Dashed line: 3 km, the paper's buffer."))
})
plots_by_support <- lapply(polls, function(poll) {
  plot_design_a_gap_by_buffer(
    x         = baseline_gaps[pollutant == poll & distance_power == 1],
    series    = "support",
    title     = paste0(pollutant_names[[poll]],
                       ": exposure gap by IDW buffer and geographic support (exponent 1)"),
    gap_label = baseline_gap_label,
    legend    = "Support",
    caption   = support_caption)
})

# 2. Exponent effect by support: gap at exponent 2 minus exponent 1, same people
power_effect <- dcast(baseline_gaps[pollutant %in% polls],
  city_id + outcome + panel + pollutant + support + buffer_km ~ distance_power,
  value.var = "gap")
power_effect[, gap := `2` - `1`]
power_effect <- power_effect[!is.na(gap)]
plots_exponent_diff <- lapply(polls, function(poll) {
  plot_design_a_gap_by_buffer(
    x         = power_effect[pollutant == poll],
    series    = "support",
    title     = paste0(pollutant_names[[poll]],
                       ": change in exposure gap from exponent 1 to exponent 2, ",
                       "by support"),
    gap_label = "Exponent 2 minus exponent 1",
    legend    = "Support",
    caption   = paste0("Same people at each buffer and support. The exponent matters only ",
                       "where two or more stations are within the buffer.\n",
                       support_caption))
})

# 3. Samples and station weights behind each buffer (exponent 1)
sample_measures <- rbind(
  samples[distance_power == 1, .(city_id, pollutant, buffer_km,
    measure = "Share of city adults", value = sample_share_city)],
  samples[distance_power == 1, .(city_id, pollutant, buffer_km,
    measure = "Q1 share of sample", value = share_q1)],
  samples[distance_power == 1, .(city_id, pollutant, buffer_km,
    measure = "Q5 share of sample", value = share_q5)],
  station_weights[distance_power == 1, .(city_id, pollutant, buffer_km,
    measure = "Eligible stations", value = mean_eligible_stations)],
  station_weights[distance_power == 1, .(city_id, pollutant, buffer_km,
    measure = "Effective stations", value = mean_static_neff)])
sample_measures[, `:=`(city = factor(city_labels[city_id], levels = city_labels),
  measure = factor(measure, levels = unique(measure)),
  pollutant = factor(pollutant_names[pollutant], levels = pollutant_names))]
plot_samples <- plot_design_a_samples(
  x     = sample_measures,
  title = "Sample coverage and IDW station weights by buffer radius (exponent 1)")

# 4. Fixed-sample decomposition around the 3 km baseline (finest support, exponent 1):
#    (a) normalized change from 3 km and (b) unnormalized levels anchored at the 3 km dot
decomp_base <- decomposition[grouping == "edu_bachelor" & level == "fine" &
                               distance_power == 1]

parts_change <- melt(
  decomp_base[, .(city_id, outcome, buffer_km,
                  `Total change`                 = total_change,
                  `Exposure change, same people` = exposure_change,
                  `Sample change`                = sample_expansion - sample_contraction)],
  id.vars = c("city_id", "outcome", "buffer_km"), variable.name = "component")
parts_change <- design_a_panel_labels(parts_change, city_labels)
parts_change[, pollutant := fifelse(grepl("pm25", outcome), "pm25", "pm10")]
plots_decomp_change <- lapply(polls, function(poll) {
  plot_design_a_decomposition(
    x         = parts_change[pollutant == poll],
    title     = paste0(pollutant_names[[poll]],
                       ": change in exposure gap from 3 km baseline, ",
                       "exposure versus sample"),
    gap_label = baseline_gap_label)
})

parts_levels <- melt(
  decomp_base[, .(city_id, outcome, buffer_km,
                  `Observed gap`                 = gap_own,
                  `Exposure change, same people` = gap_ref_own + exposure_change,
                  `Sample change`                = gap_ref_own + sample_expansion -
                                                   sample_contraction)],
  id.vars = c("city_id", "outcome", "buffer_km"), variable.name = "component")
parts_levels <- design_a_panel_labels(parts_levels, city_labels)
parts_levels[, pollutant := fifelse(grepl("pm25", outcome), "pm25", "pm10")]
plots_decomp_levels <- lapply(polls, function(poll) {
  plot_design_a_decomposition_levels(
    x                  = parts_levels[pollutant == poll],
    title              = paste0(pollutant_names[[poll]],
                                ": exposure versus sample decomposition across buffers ",
                                "(3 km baseline)"),
    gap_label          = baseline_gap_label,
    baseline_buffer_km = 3)
})

# 5. Variance shares of each choice over the full grid
shares <- melt(variance_indices[range == "all_buffers",
                                .(city_id, outcome, factor, first_order, total)],
               id.vars = c("city_id", "outcome", "factor"),
               variable.name = "share_type", value.name = "share")
shares[, `:=`(city = factor(city_labels[city_id], levels = city_labels),
  outcome_label = factor(outcome_labels[outcome], levels = outcome_labels),
  choice = factor(choice_labels[factor], levels = choice_labels),
  share_type = fifelse(share_type == "first_order", "First-order", "Total"))]
plot_variance <- plot_variance_shares(
  x     = shares,
  title = "Share of exposure-gap variance explained by each specification choice")

# ========================================================================================
# III: Save outputs
# ========================================================================================
# Save the figures in the same order
dir.create(dir_figures, recursive = TRUE, showWarnings = FALSE)
for (i in seq_along(polls)) {
  ggsave(pdf_by_exponent[[i]], plots_by_exponent[[i]], width = 10, height = 8)
}
for (i in seq_along(polls)) {
  ggsave(pdf_by_support[[i]], plots_by_support[[i]], width = 10, height = 8)
}
for (i in seq_along(polls)) {
  ggsave(pdf_exponent_diff[[i]], plots_exponent_diff[[i]], width = 10, height = 8)
}
ggsave(pdf_samples, plot_samples, width = 10, height = 9)
for (i in seq_along(polls)) {
  ggsave(pdf_decomp_change[[i]], plots_decomp_change[[i]], width = 10, height = 8)
}
for (i in seq_along(polls)) {
  ggsave(pdf_decomp_levels[[i]], plots_decomp_levels[[i]], width = 10, height = 8)
}
ggsave(pdf_variance, plot_variance, width = 9, height = 10)
