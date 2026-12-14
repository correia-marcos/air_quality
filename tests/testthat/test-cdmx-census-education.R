# Mexico City 2020 codes the level (NIVACAD) and grade (ESCOLARI) into completed years.

test_that("Mexico City codes every level and grade by completed level", {
  env <- new.env(parent = globalenv())
  sys.source(here::here("src", "city_specific", "registry.R"), env)
  sys.source(here::here("src", "city_specific", "cdmx.R"), env)
  root <- tempfile("cdmx-education-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  # Level, grade, INEGI's accumulated years and the expected completed years.
  cases <- data.frame(
    NIVACAD  = c(0, 1, 1, 2, 2, 3, 4, 4, 4, 5, 6, 7, 7, 7, 8, 8, 9, 10, 10, 10, 11,
                 11, 11, 11, 12, 12, 13, 13, 13, 14, 14, 14, 14, 11, 99),
    ESCOLARI = c(0, 2, 99, 3, 6, 3, 2, 3, 4, 3, 3, 3, 4, 5, 1, 4, 4, 3, 4, 6, 3,
                 4, 5, 8, 1, 2, 1, 2, 6, 1, 3, 4, 6, 99, 99),
    ESCOACUM = c(0, 0, 0, 3, 6, 9, 11, 12, 12, 12, 9, 12, 13, 13, 13, 15, 13, 15, 16,
                 18, 15, 16, 17, 20, 17, 18, 17, 18, 22, 19, 21, 22, 24, 99, 99),
    expected = c(0, 0, 0, 3, 6, 9, 11, 12, 12, 12, 9, 12, 12, 12, 13, 16, 12, 15, 17,
                 17, 15, 17, 17, 17, 19, 19, 17, 19, 19, 19, 19, 23, 23, NA, NA))
  persons <- data.frame(ENT = 9, MUN = 2, SEXO = 1, PARENTESCO = 101,
    PERTE_INDIGENA = 2, EDAD = 30, CONACT = 10, INGTRMEN = 100, FACTOR = 1,
    cases[, c("ESCOACUM", "NIVACAD", "ESCOLARI")])
  file <- file.path(root, "census.csv")
  write.csv(persons, file, row.names = FALSE)

  out <- env$mexico_harmonize_census_data(data.frame(file = file), metro_codes = 9002,
                                          out_dir = file.path(root, "out"), quiet = TRUE)
  micro <- out$individual

  expect_equal(micro$educ_years, cases$expected)
  level_of_years <- function(y) {
    as.integer(ifelse(y == 0, 1, ifelse(y < 12, 2, ifelse(y < 13, 3,
      ifelse(y < 17, 4, ifelse(y < 18, 5, 6))))))
  }
  expect_identical(micro$edu_level, level_of_years(cases$expected))
  expect_equal(as.numeric(micro$raw_NIVACAD), cases$NIVACAD)
  expect_equal(out$collapsed$pop_educ_known, sum(!is.na(cases$expected)))
})
