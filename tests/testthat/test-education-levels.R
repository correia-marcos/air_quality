# Education levels and groups: the shared cut points of the census, a city run on
# declared groups, the tables' labels, shares and bachelor's test, and the merged
# groupings in the specification cells.

test_that("completed years fall in exactly one of the six levels", {
  years <- c(0, 0.5, 4.5, 11, 12, 12.5, 13, 16, 17, 17.5, 18, 19, 23, NA)
  out <- assign_education_levels(data.frame(educ_years = years))

  expect_identical(out$edu_level,
                   c(1L, 2L, 2L, 2L, 3L, 3L, 4L, 4L, 5L, 5L, 6L, 6L, 6L, NA))
  bands <- c("no_education", "high_school_incomplete", "high_school_complete",
             "college_incomplete", "college_complete", "graduate_educ")
  expect_true(all(rowSums(out[1:13, bands]) == 1))
  expect_true(all(is.na(unlist(out[14, c(bands, "edu_level")]))))

  # A data.table gains the columns in place; negative years are refused.
  dt <- data.table::data.table(years = c(0, 17))
  assign_education_levels(dt, years_col = "years")
  expect_identical(dt$edu_level, c(1L, 5L))
  expect_error(assign_education_levels(data.frame(educ_years = -1)))
})

# Toy: four geo units with exposure 1, 2, 4 and 0.5. Groups 1, 2, 3 and 5 are present
# (group 4 is empty, as an absent group would be); group 5 is the reference.
make_group_run_toy <- function(root) {
  exposure <- data.table::data.table(geo_id = paste0("g", 1:4), year = 2023L,
    avg_pm10 = c(1, 2, 4, 0.5), hrs_d_pm10_it1 = c(1, 2, 4, 0.5))
  individual <- data.table::data.table(
    geo_id        = rep(paste0("g", 1:4), each = 5),
    edu_level     = rep(c(1L, 2L, 3L, 5L, 6L), times = 4),
    person_weight = c(10, 20, 30, 10, 20, 10, 40, 60, 5, 5,
                      20, 10, 10, 60, 30, 40, 5, 5, 20, 10))
  dist <- data.table::data.table(geo_id = paste0("g", 1:4), station_id = "s1",
                                 distance_km = 1)
  arrow::write_parquet(dist, file.path(root, "dist.parquet"))
  list(exposure = exposure, individual = individual,
       dist = file.path(root, "dist.parquet"))
}

test_that("a city run takes declared groups and stamps their type and reference", {
  root <- tempfile("group-run-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  toy <- make_group_run_toy(root)
  settings <- new.env()
  sys.source(here::here("config", "analysis_settings.R"), settings)
  toy$individual[, edu_group5 := settings$education_group5_of_level[edu_level]]

  run <- run_city_exposure(city = "Toy", city_id = "toy", exposure_dt = toy$exposure,
    individual_dt = toy$individual, geo_station_pq = toy$dist, socio_var = "education",
    group_col = "edu_group5", group_values = c(1L, 2L, 3L, 5L), group_type = "group",
    year = 2023L, buffer_km = 3, pollutants = "pm10", se_type = "classic")

  expect_identical(unique(run$summary$group_type), "group")
  expect_identical(sort(unique(run$summary$group)), c(1L, 2L, 3L, 5L))
  expect_identical(unique(run$ci$base_group), 5L)
  expect_equal(run$ci[group == 5L, unique(estimate)], 0)
  # Bachelor's and graduate adults pool into the reference group.
  expect_equal(run$summary[outcome == "avg" & group == 5L, weighted_population],
               sum(toy$individual[edu_level %in% 5:6, person_weight]))
})

test_that("education tables label the groups, print their shares and test bachelor's", {
  e <- new.env(parent = globalenv())
  sys.source(here::here("src/general_utilities/base_utils.R"), e)
  sys.source(here::here("src/general_utilities/tables_images/latex_tables.R"), e)
  labels <- c("None", "Below secondary", "Secondary", "Some tertiary",
              "Bachelor's or more")
  summary_dt <- data.table::CJ(city = "Toy", outcome = "avg", pollutant = c("pm10", "pm25"),
                               group = 1:5)
  summary_dt[, `:=`(weighted_mean = group, weighted_median = group,
                    weighted_population = c(10, 20, 30, 20, 20, 1, 1, 1, 1, 1))]
  test_dt <- data.table::data.table(city = "Toy", outcome = "avg",
    pollutant = c("pm10", "pm25"), group = 1L, estimate = c(0.2, 0.01),
    std_error = c(0.05, NA), n_clusters = c(30L, 6L))
  tex <- e$latex_exposure_means_by_group(summary_dt, test_dt, panel_cities = "Toy",
    group_labels = labels, test_label = "below bachelor's vs. bachelor's or more",
    share_rows = TRUE)

  expect_true(any(grepl("Group & None & Below secondary & Secondary & Some tertiary",
                        tex, fixed = TRUE)))
  p_pm10 <- formatC(2 * stats::pt(-4, df = 29), format = "f", digits = 2L)
  expect_true(any(grepl(paste0("P-value (below bachelor's vs. bachelor's or more, ",
                               "$PM_{10}$) & ", p_pm10), tex, fixed = TRUE)))
  # An unidentified test leaves the cell blank.
  expect_true(any(grepl("bachelor's or more, $PM_{2.5}$) &  &", tex, fixed = TRUE)))
  # Shares are each group's percent of the pollutant's sample.
  expect_true(any(grepl("Share of adults, $PM_{10}$ (\\%) & 10.0 & 20.0 & 30.0 & 20.0",
                        tex, fixed = TRUE)))
  expect_true(any(grepl("Share of adults, $PM_{2.5}$ (\\%) & 20.0 & 20.0", tex,
                        fixed = TRUE)))
  # Without share_rows the table keeps only its base rows.
  plain <- e$latex_exposure_means_by_group(summary_dt, test_dt, panel_cities = "Toy",
    group_labels = labels, test_label = "x")
  expect_false(any(grepl("Share of adults", plain, fixed = TRUE)))

  hours <- data.table::CJ(city = "Toy", outcome = c("hrs_d_it1", "hrs_d_it2"),
                          pollutant = c("pm10", "pm25"), group = 1:5)
  hours[, weighted_mean := group]
  tex_hours <- e$latex_exposure_hours_by_group(hours, panel_cities = "Toy",
                                             group_labels = labels)
  expect_true(any(grepl("^    Bachelor's or more & 5.00", tex_hours)))

  missing <- data.table::data.table(pollutant = "pm10", city_order = 1L, city = "Toy",
                                    group = c(1, 2, 5), value = c(0.5, 0.6, 0.9))
  tex_missing <- e$latex_missing_by_group(missing, group_labels = labels)
  expect_match(tex_missing, "Pollutant & City & None & Below secondary", fixed = TRUE)
  expect_match(tex_missing, "0.500 & 0.600 & -- & -- & 0.900", fixed = TRUE)
})

test_that("the five groups and the bachelor's comparison merge the six levels", {
  settings <- new.env()
  sys.source(here::here("config", "analysis_settings.R"), settings)
  expect_identical(settings$education_group5_of_level, c(1L, 2L, 3L, 4L, 5L, 5L))
  expect_identical(settings$education_bachelor_of_level, c(1L, 1L, 1L, 1L, 2L, 2L))
  expect_identical(settings$education_group_maps$edu_bachelor,
                   settings$education_bachelor_of_level)
  expect_identical(settings$resolution_specifications$bachelor_3km$grouping,
                   "edu_bachelor")
  expect_identical(settings$resolution_figure_specifications[1], "bachelor_3km")

  people <- data.table::data.table(geo_id = c("a", "a", "b", "b"), adult = 1,
    person_weight = c(1.5, 2, 3, 1), educ_years = c(0, 19, 12, 17),
    edu_level = c(1L, 6L, 3L, 5L))
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path), add = TRUE)
  arrow::write_parquet(people, path)
  quintile <- data.table::data.table(geo_id = c("a", "a", "b"),
    edu_quintile = c(1L, 5L, 3L), person_weight = c(1.5, 2, 4))
  out <- resolution_group_cells(path, quintile, "edu_bachelor",
                                settings$education_bachelor_of_level)
  data.table::setkey(out$cells, geo_id, edu_bachelor)
  expect_equal(out$cells$edu_bachelor, c(1L, 2L, 1L, 2L))
  expect_equal(out$cells$person_weight, c(1.5, 2, 3, 1))
  expect_equal(out$max_error, 0)
})
