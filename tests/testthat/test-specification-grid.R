# Synthetic contracts for the Design A grid, its decomposition and the specification panel.

# Three fine units, two parents: f1 (pop 10, y 10) and f2 (pop 30, y 20) in P1, f3 (pop 20,
# y 40) in P2. Cells: f1 group 1 (5); f2 group 2 (10); f3 groups 1 and 2 (4 each).
design_a_toy <- function() {
  list(exposure = data.table::data.table(geo_id = c("f1", "f2", "f3"),
                                         y = c(10, 20, 40)),
       population = data.table::data.table(geo_id = c("f1", "f2", "f3"),
                                           pop = c(10, 30, 20)),
       cells = data.table::data.table(geo_id = c("f1", "f2", "f3", "f3"),
                                      edu_quintile = c(1L, 2L, 1L, 2L),
                                      person_weight = c(5, 10, 4, 4)),
       keys = data.table::data.table(geo_id = c("f1", "f2", "f3"),
                                     parent_id = c("P1", "P1", "P2")))
}

test_that("Design A averages over covered units and reproduces the hand values", {
  toy <- design_a_toy()
  e <- design_a_estimate(toy$exposure, c("f1", "f2", "f3"), toy$population, toy$cells,
                         toy$keys, "y", groups = 1:2)
  # P1 mean (10*10 + 20*30) / 40 = 17.5; group 1 (5*17.5 + 4*40) / 9; group 2 /14.
  expect_equal(e$contrast$low_mean, 247.5 / 9)
  expect_equal(e$contrast$high_mean, 335 / 14)
  expect_equal(e$contrast$gap, 247.5 / 9 - 335 / 14)
  # Variances 125 (fine) and 112.5 (supports), so 90% retained and within = 12.5.
  expect_equal(e$contrast$share_variance_retained, .9)
  expect_equal(e$contrast$variance_identity_error, 0)
  expect_equal(e$contrast$sd0, sqrt(125))

  # Restricting the sample to f1 and f3 re-averages P1 over f1 alone.
  r <- design_a_estimate(toy$exposure, c("f1", "f3"), toy$population, toy$cells,
                         toy$keys, "y", groups = 1:2)
  expect_equal(r$contrast$gap, (5 * 10 + 4 * 40) / 9 - 40)
  expect_setequal(r$assignment$geo_id, c("f1", "f3"))
})

test_that("the Design A sample needs finite exposure, adults and a full parent chain", {
  toy <- design_a_toy()
  toy$exposure[geo_id == "f2", y := NA]
  expect_equal(design_a_sample(toy$exposure, toy$population, c("f1", "f2", "f3"), "y"),
               c("f1", "f3"))
  expect_equal(design_a_sample(toy$exposure, toy$population, c("f1", "f2"), "y"), "f1")
  toy$population[geo_id == "f1", pop := 0]
  expect_equal(design_a_sample(toy$exposure, toy$population, c("f1", "f2", "f3"), "y"),
               "f3")
})

test_that("the fixed-sample decomposition adds up with one sample term zero", {
  # b < 3: the common sample is the specification's; b > 3: it is the reference's.
  smaller <- design_a_decomposition(1.8, 2.1, 1.8, 1.6)
  expect_equal(smaller$sample_expansion, 0)
  expect_equal(smaller$exposure_change, .2)
  expect_equal(smaller$sample_contraction, .5)
  larger <- design_a_decomposition(1.66, 2.11, 1.62, 2.11)
  expect_equal(larger$sample_contraction, 0)
  expect_equal(larger$exposure_change + larger$sample_expansion, larger$total_change)
  same <- design_a_decomposition(2.1, 2.1, 2.1, 2.1)
  expect_equal(unlist(same[, .(total_change, exposure_change, sample_expansion)]),
               c(total_change = 0, exposure_change = 0, sample_expansion = 0))
  expect_true(all(abs(rbind(smaller, larger, same)$identity_error) < 1e-12))
})

test_that("station weights: eligibility nests in the buffer and ignores the exponent", {
  d <- data.table::data.table(geo_id = c("g1", "g2", "g2", "g3", "g3", "g4", "g5"),
    station_id = c("s1", "s1", "s2", "s1", "s2", "s1", "s3"),
    distance_km = c(1, 1, 1, 1, 2, 5, 1))
  w1 <- idw_station_weights(d, active = c("s1", "s2"), buffer_km = 3, distance_power = 1)
  w2 <- idw_station_weights(d, active = c("s1", "s2"), buffer_km = 3, distance_power = 2)
  data.table::setkey(w1, geo_id); data.table::setkey(w2, geo_id)
  expect_equal(w1$geo_id, c("g1", "g2", "g3"))  # g4 beyond 3 km; s3 never reported
  expect_identical(w1$geo_id, w2$geo_id)
  expect_equal(w1["g1"]$static_neff, 1)
  expect_equal(w1["g2"]$static_neff, 2)
  expect_equal(w1["g3"]$static_neff, 1.5^2 / 1.25)
  expect_equal(w2["g3"]$static_neff, 1.25^2 / (1 + 1 / 16))
  expect_lt(w2["g3"]$static_neff, w1["g3"]$static_neff)
  near <- idw_station_weights(d, c("s1", "s2"), 1, 1)$geo_id
  far  <- idw_station_weights(d, c("s1", "s2"), 5, 1)$geo_id
  expect_true(all(near %in% w1$geo_id) && all(w1$geo_id %in% far))
})

test_that("the grid anchor flags value and coverage differences", {
  a <- data.table::data.table(geo_id = c("u1", "u2"), avg_pm10 = c(10, 20))
  expect_true(all(idw_grid_anchor(a, data.table::copy(a), "avg_pm10")$passed))
  b <- data.table::copy(a)[geo_id == "u2", avg_pm10 := 20.1]
  expect_false(idw_grid_anchor(a, b, "avg_pm10")$passed)
  expect_false(idw_grid_anchor(a, a[1], "avg_pm10")$passed)
})

test_that("the variance decomposition is exact on a complete grid", {
  additive <- data.table::CJ(a = 1:3, b = 1:2)
  additive[, y := c(1, 2, 3)[a] + c(0, 10)[b]]
  v <- specification_variance_decomposition(additive, c("a", "b"), "y")
  expect_equal(sum(v$indices$first_order), 1)
  expect_equal(v$indices$total, v$indices$first_order)
  expect_lt(abs(v$residual), 1e-10)

  interaction <- data.table::CJ(a = c(-1, 1), b = c(-1, 1))
  interaction[, y := a * b]
  v <- specification_variance_decomposition(interaction, c("a", "b"), "y")
  expect_equal(v$indices$first_order, c(0, 0))
  expect_equal(v$indices$total, c(1, 1))
  expect_error(specification_variance_decomposition(additive[-1], c("a", "b"), "y"),
               "incomplete")
})

test_that("baselines: one paper row per city and outcome, zero self-deltas", {
  panel <- data.table::CJ(city_id = "c", outcome = "avg_pm10",
                          grouping = c("edu_bachelor", "edu_quintile"),
                          buffer_km = c(3, 20), distance_power = 1, level_rank = 1:2)
  panel[, `:=`(gap = seq_len(.N), sd0 = 2)]
  x <- specification_add_baselines(panel, baseline_grouping = "edu_bachelor")
  expect_equal(x[n_choices_vs_paper == 0, grouping], "edu_bachelor")
  expect_equal(x[n_choices_vs_paper == 0, .N], 1L)
  expect_equal(x[n_choices_vs_paper == 0, delta_vs_paper], 0)
  expect_true(all(x[level_rank == 1, delta_resolution] == 0))
  expect_equal(x$gap_paper_sd, x$gap / 2)
  expect_equal(max(x$n_choices_vs_paper), 3)
})

test_that("the grid is comparison-only: the manuscript keeps exponent 1", {
  settings <- new.env()
  sys.source(here::here("config", "analysis_settings.R"), settings)
  expect_equal(settings$idw_distance_power, 1)
  expect_true(3 %in% settings$resolution_grid_buffers_km)
  expect_equal(settings$resolution_grid_distance_powers, c(1, 2, 3, 5))
  expect_equal(settings$resolution_grid_fixed_sample_buffers_km, c(1, 3))
  files <- c(list.files(here::here("config", "targets"), full.names = TRUE,
                        recursive = TRUE),
             here::here("_targets.R"),
             here::here("scripts", "process_data", "exposure", "estimate_idw.R"))
  used <- vapply(files, function(f) any(grepl("resolution_grid_", readLines(f))),
                 logical(1))
  expect_false(any(used))
})

test_that("descriptive summaries reproduce exact overall, choice, level and cross-city", {
  # Complete 2 x 2 x 2 x 2 factorial for one city and two metrics; additive gap makes
  # every conditional slice range identical to the one-at-a-time range.
  grid <- data.table::CJ(
    city_id        = "c1",
    outcome        = c("avg_pm10", "hrs_d_pm10_it1"),
    level          = c("fine", "coarse"),
    grouping       = c("edu_bachelor", "edu_quintile"),
    buffer_km      = c(3, 10),
    distance_power = c(1, 5))
  grid[, `:=`(
    pollutant    = "pm10",
    metric       = data.table::fifelse(outcome == "avg_pm10", "annual_mean", "hours_it1"),
    outcome_unit = data.table::fifelse(outcome == "avg_pm10", "concentration",
                                       "hours per year"),
    level_rank   = data.table::fifelse(level == "fine", 1L, 2L),
    sd0          = 2)]
  grid[, gap := 10 + (level == "coarse") * 2 + (grouping == "edu_quintile") * 4 +
    (buffer_km == 10) * 6 + (distance_power == 5) * 1 +
    (outcome == "hrs_d_pm10_it1") * 10]
  panel <- specification_add_baselines(grid, baseline_grouping = "edu_bachelor")

  overall <- specification_overall_summary(panel)
  expect_equal(nrow(overall), 2L)
  avg_row <- overall[outcome == "avg_pm10"]
  expect_equal(avg_row$n_specs, 16L)
  expect_equal(avg_row$baseline_gap, 10)
  expect_equal(avg_row$min_gap, 10)
  expect_equal(avg_row$max_gap, 23)
  expect_equal(avg_row$range_gap, 13)
  expect_equal(avg_row$range_over_exposure_sd, 13 / 2)
  expect_equal(avg_row$share_positive, 1)
  expect_equal(avg_row$share_same_sign, 1)

  choices <- c("level", "grouping", "buffer_km", "distance_power")
  vi <- data.table::rbindlist(lapply(unique(panel$outcome), function(oc) {
    v <- specification_variance_decomposition(panel[outcome == oc], choices, "gap")
    data.table::data.table(range = "all_buffers", city_id = "c1", outcome = oc, v$indices)
  }))
  by_choice <- specification_choice_summary(panel, choices, variance_indices = vi)
  expect_equal(by_choice[outcome == "avg_pm10" & choice == "buffer_km", oat_range], 6)
  expect_equal(by_choice[outcome == "avg_pm10" & choice == "buffer_km",
                         cond_median_range], 6)
  expect_equal(by_choice[outcome == "avg_pm10" & choice == "distance_power", oat_range], 1)
  expect_equal(by_choice[outcome == "avg_pm10" & choice == "grouping", oat_range], 4)
  expect_equal(by_choice[outcome == "avg_pm10" & choice == "level", oat_range], 2)
  expect_equal(by_choice[outcome == "avg_pm10", sum(first_order_share)], 1,
               tolerance = 1e-10)

  by_level <- specification_level_summary(panel, choices)
  p_vals <- by_level[outcome == "avg_pm10" & choice == "distance_power", choice_value]
  expect_equal(p_vals, c("1", "5"))
  expect_equal(by_level[outcome == "avg_pm10" & choice == "distance_power" &
                          choice_value == "5", mean_gap] -
               by_level[outcome == "avg_pm10" & choice == "distance_power" &
                          choice_value == "1", mean_gap], 1)

  cross <- specification_cross_city_summary(by_choice)
  expect_true(all(c("all_metrics", "annual_mean", "hours_it1") %in% cross$metric))
  expect_equal(cross[metric == "all_metrics" & choice == "buffer_km", n_city_outcomes], 2L)
  expect_equal(cross[metric == "all_metrics" & choice == "buffer_km",
                     median_cond_median_range_sd], 3)

  source(here::here("src", "general_utilities", "tables_images", "latex_tables.R"))
  source(here::here("src", "general_utilities", "tables_images",
                    "specification_sensitivity",
                    "specification_tables.R"))
  tex_o <- latex_specification_overall(overall, c(c1 = "City 1"),
                                       c(avg_pm10 = "PM10 mean",
                                         hrs_d_pm10_it1 = "PM10 h >= IT1"))
  tex_c <- latex_specification_by_choice(by_choice, c(c1 = "City 1"),
                                         c(avg_pm10 = "PM10 mean",
                                           hrs_d_pm10_it1 = "PM10 h >= IT1"),
                                         c(level = "Support", grouping = "Grouping",
                                           buffer_km = "Buffer",
                                           distance_power = "Exponent"))
  tex_x <- latex_specification_cross_city(cross,
                                          c(all_metrics = "All outcomes",
                                            annual_mean = "Annual mean",
                                            hours_it1 = "Hours >= IT1"),
                                          c(level = "Support", grouping = "Grouping",
                                            buffer_km = "Buffer",
                                            distance_power = "Exponent"))
  expect_true(any(grepl("$\\geq$", tex_o, fixed = TRUE)))
  expect_false(any(grepl("$\\\\geq$", tex_o, fixed = TRUE)))
  expect_true(any(grepl("$\\geq$", tex_c, fixed = TRUE)))
  expect_true(any(grepl("$\\geq$", tex_x, fixed = TRUE)))
})

test_that("plot_design_a_decomposition_levels returns a ggplot highlighting baseline", {
  source(here::here("src", "general_utilities", "tables_images",
                    "specification_sensitivity",
                    "design_a_grid.R"))
  d <- data.table::data.table(
    city_id   = "bogota_2018",
    outcome   = "avg_pm10",
    buffer_km = rep(c(1, 3, 5), 3L),
    component = factor(c(rep("Observed gap", 3L),
                         rep("Exposure change, same people", 3L),
                         rep("Sample change", 3L)),
                       levels = c("Observed gap",
                                  "Exposure change, same people",
                                  "Sample change")),
    value     = c(2.0, 2.5, 2.2, 2.4, 2.5, 2.3, 2.1, 2.5, 2.4))
  d <- design_a_panel_labels(d, c(bogota_2018 = "Bogota"))
  p <- plot_design_a_decomposition_levels(d, title = "Levels test",
                                          gap_label = "Below bachelor's - Bachelor's+")
  expect_s3_class(p, "ggplot")
  expect_true(grepl("Below bachelor's - Bachelor's+", p$labels$y, fixed = TRUE))
  expect_false(grepl("Change in", p$labels$y, fixed = TRUE))
})
