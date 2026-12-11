test_that("São Paulo education reads the never-schooled and current students", {
  env <- new.env(parent = globalenv())
  source(here::here("src/city_specific/registry.R"), local = env)
  source(here::here("src/city_specific/sao_paulo.R"), local = env)
  source(here::here("src/general_utilities/source_provenance.R"), local = env)
  source(here::here("src/general_utilities/process_data/geo_ids.R"), local = env)
  work <- tempfile("sp-census-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)

  # One adult per branch of the skip pattern, then two children (never schooled, in
  # school) and a last row outside the metro area.
  n <- 15L
  persons <- data.frame(
    V0011 = "3550308005001", V0010 = "1", V1004 = c(rep("20", n - 1L), "10"),
    V0601 = "1", V0606 = "1", V0648 = "1", V6400 = "1", V6525 = "100",
    V6036 = c(rep("30", 12), "2", "10", "30"),
    V0628 = c("4", "1", "1", "2", "1", "1", "1", "2", "1", "3", "3", "3", "4", "1", "4"),
    V0629 = c(NA, "04", "05", "07", "07", "09", "09", "11", "12", NA, NA, NA, NA, "05",
              NA),
    V0631 = c(NA, NA, NA, "4", "2", rep(NA, 10)),
    V0632 = c(rep(NA, 5), "1", "2", rep(NA, 8)),
    V0633 = c(rep(NA, 9), "11", "11", "10", NA, NA, NA),
    V0634 = c(rep(NA, 9), "2", "1", "1", NA, NA, NA))
  source_file <- file.path(work, "population.parquet")
  arrow::write_parquet(persons, source_file)
  area <- sf::st_sf(code_weighting = "3550308005001",
    geometry = sf::st_sfc(sf::st_point(c(0, 0)), crs = 4674))

  out <- env$sp_process_census_2010(sf_data = area, out_dir = file.path(work, "out"),
    source_file = source_file, quiet = TRUE)
  micro <- out$individual

  expect_equal(micro$educ_years,
               c(0, 0, 4.5, 12, 9, 17, 14, 17, 19, 14, 17, 12, NA, NA))
  expect_equal(micro$no_education[1:12], c(1, 1, rep(0, 10)))
  expect_equal(micro$college_incomplete[1:12], c(0, 0, 0, 0, 0, 0, 1, 0, 0, 1, 0, 0))
  expect_identical(micro$edu_level,
                   c(1L, 1L, 2L, 3L, 2L, 5L, 4L, 5L, 6L, 4L, 5L, 3L, NA, NA))

  # Every adult now reports schooling and lands in exactly one band.
  expect_equal(out$collapsed$pop_educ_known, 12)
  expect_equal(out$collapsed$share_col_inc_pop, 2 / 12)
})
