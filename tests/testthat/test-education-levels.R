# Education levels as the paper's groups: a city run on declared levels, the tables'
# labels and graduate test, and the graduate comparison in the specification cells.

# Toy: four geo units with exposure 1, 2, 4 and 0.5. Levels 1, 2, 3, 5 and 6 are present
# (level 4 is empty, as an absent level would be); level 6 is the reference.
make_level_run_toy <- function(root) {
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

test_that("a city run takes declared levels and stamps their type and reference", {
  root <- tempfile("level-run-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  toy <- make_level_run_toy(root)

  run <- run_city_exposure(city = "Toy", city_id = "toy", exposure_dt = toy$exposure,
    individual_dt = toy$individual, geo_station_pq = toy$dist, socio_var = "education",
    group_col = "edu_level", group_values = c(1L, 2L, 3L, 5L, 6L), group_type = "level",
    year = 2023L, buffer_km = 3, pollutants = "pm10", se_type = "classic")

  expect_identical(unique(run$summary$group_type), "level")
  expect_identical(sort(unique(run$summary$group)), c(1L, 2L, 3L, 5L, 6L))
  expect_identical(unique(run$ci$base_group), 6L)
  expect_identical(sort(unique(run$ci$group)), c(1L, 2L, 3L, 5L, 6L))
  expect_equal(run$ci[group == 6L, unique(estimate)], 0)
})

test_that("education tables label the levels and test non-graduates", {
  e <- new.env(parent = globalenv())
  sys.source(here::here("src/general_utilities/base_utils.R"), e)
  sys.source(here::here("src/general_utilities/plot/latex_tables.R"), e)
  labels <- c("None", "Below secondary", "Secondary", "Some tertiary", "Bachelor's",
              "Graduate")
  summary_dt <- data.table::CJ(city = "Toy", outcome = "avg", pollutant = c("pm10", "pm25"),
                               group = 1:6)
  summary_dt[, `:=`(weighted_mean = group, weighted_median = group)]
  test_dt <- data.table::data.table(city = "Toy", outcome = "avg",
    pollutant = c("pm10", "pm25"), group = 1L, estimate = c(0.2, 0.01),
    std_error = c(0.05, NA), n_clusters = c(30L, 6L))
  tex <- e$latex_exposure_means_by_group(summary_dt, test_dt, panel_cities = "Toy",
    group_labels = labels, test_label = "non-graduate vs. graduate")

  expect_true(any(grepl("Group & None & Below secondary & Secondary & Some tertiary",
                        tex, fixed = TRUE)))
  p_pm10 <- formatC(2 * stats::pt(-4, df = 29), format = "f", digits = 2L)
  expect_true(any(grepl(paste0("P-value (non-graduate vs. graduate, $PM_{10}$) & ",
                               p_pm10), tex, fixed = TRUE)))
  # An unidentified test leaves the cell blank.
  expect_true(any(grepl("P-value (non-graduate vs. graduate, $PM_{2.5}$) &  &",
                        tex, fixed = TRUE)))

  hours <- data.table::CJ(city = "Toy", outcome = c("hrs_d_it1", "hrs_d_it2"),
                          pollutant = c("pm10", "pm25"), group = 1:6)
  hours[, weighted_mean := group]
  tex_hours <- e$latex_exposure_hours_by_group(hours, panel_cities = "Toy",
                                             group_labels = labels)
  expect_true(any(grepl("^    Graduate & 6.00", tex_hours)))

  missing <- data.table::data.table(pollutant = "pm10", city_order = 1L, city = "Toy",
                                    group = c(1, 2, 6), value = c(0.5, 0.6, 0.9))
  tex_missing <- e$latex_missing_by_group(missing, group_labels = labels)
  expect_match(tex_missing, "Pollutant & City & None & Below secondary", fixed = TRUE)
  expect_match(tex_missing, "0.500 & 0.600 & -- & -- & -- & 0.900", fixed = TRUE)
})

test_that("the graduate comparison pools levels 1-5 against level 6", {
  settings <- new.env()
  sys.source(here::here("config", "analysis_settings.R"), settings)
  expect_identical(settings$education_graduate_of_level, c(1L, 1L, 1L, 1L, 1L, 2L))
  expect_identical(settings$education_group_maps$edu_graduate,
                   settings$education_graduate_of_level)
  expect_identical(settings$resolution_specifications$graduate_3km$grouping,
                   "edu_graduate")

  bands <- settings$education_level_bands
  people <- data.table::data.table(geo_id = c("a", "a", "b", "b"), adult = 1,
    person_weight = c(1.5, 2, 3, 1), educ_years = c(0, 19, 12, 17))
  level <- c(1L, 6L, 3L, 5L)
  for (k in seq_along(bands)) data.table::set(people, j = bands[k],
                                              value = as.numeric(level == k))
  path <- tempfile(fileext = ".parquet")
  on.exit(unlink(path), add = TRUE)
  arrow::write_parquet(people, path)
  quintile <- data.table::data.table(geo_id = c("a", "a", "b"),
    edu_quintile = c(1L, 5L, 3L), person_weight = c(1.5, 2, 4))
  out <- resolution_group_cells(path, quintile, "edu_graduate", bands,
                                settings$education_graduate_of_level)
  data.table::setkey(out$cells, geo_id, edu_graduate)
  expect_equal(out$cells$edu_graduate, c(1L, 2L, 1L))
  expect_equal(out$cells$person_weight, c(1.5, 2, 4))
  expect_equal(out$max_error, 0)
})
