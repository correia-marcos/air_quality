# Bogotá 2018 codes the level reached at its completion, one step below for students.

test_that("Bogotá codes every level and attendance combination by completed level", {
  env <- new.env(parent = globalenv())
  for (file in c("registry", "bogota")) {
    sys.source(here::here("src", "city_specific", paste0(file, ".R")), env)
  }
  root <- tempfile("bogota-education-")
  dir.create(file.path(root, "bogota"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  # One adult per level (P_NIVEL_ANOSR) and attendance code (PA_ASISTENCIA), one block.
  grid <- expand.grid(level = c(1:10, 12, 99), attends = c("1", "2", "4", "9"),
                      stringsAsFactors = FALSE)
  persons <- data.frame(COD_ENCUESTAS = paste0("p", seq_len(nrow(grid))),
    P_SEXO = "1", P_EDADR = "6", P_NIVEL_ANOSR = as.character(grid$level),
    PA_ASISTENCIA = grid$attends, P_TRABAJO = "1")
  geography <- data.frame(COD_ENCUESTAS = persons$COD_ENCUESTAS,
                          COD_DANE_ANM = "1100100000000000000001")
  write.csv(persons, file.path(root, "bogota", "CNPV2018_5PER_fixture.CSV"),
            row.names = FALSE, quote = FALSE)
  write.csv(geography, file.path(root, "bogota", "CNPV2018_MGN_fixture.CSV"),
            row.names = FALSE, quote = FALSE)

  out <- env$bogota_harmonize_census_2018_data(list(bogota = file.path(root, "bogota")),
    out_dir = file.path(root, "out"), quiet = TRUE)
  micro <- out$individual

  # Completion values by level; a current student (attendance 1) is one step below.
  completed <- c(`1` = 0, `2` = 5, `3` = 9, `4` = 12, `5` = 12, `6` = 13, `7` = 14,
                 `8` = 17, `9` = 19, `10` = 0)
  student   <- c(`1` = 0, `2` = 5, `3` = 9, `4` = 11, `5` = 11, `6` = 13, `7` = 13,
                 `8` = 14, `9` = 17, `10` = 0)
  key <- as.character(grid$level)
  expected <- unname(ifelse(grid$attends == "1", student[key], completed[key]))
  expect_equal(micro$educ_years, expected)

  # Each reporting adult sits in one band and the level that band names.
  level_of_years <- c(`0` = 1L, `5` = 2L, `9` = 2L, `11` = 2L, `12` = 3L, `13` = 4L,
                      `14` = 4L, `17` = 5L, `19` = 6L)
  expect_identical(micro$edu_level, unname(level_of_years[as.character(expected)]))
  bands <- c("no_education", "high_school_incomplete", "high_school_complete",
             "college_incomplete", "college_complete", "graduate_educ")
  reporting <- !is.na(micro$educ_years)
  expect_true(all(rowSums(micro[reporting, ..bands]) == 1))
  expect_true(all(is.na(micro$edu_level[!reporting])))
  expect_identical(micro$raw_PA_ASISTENCIA, grid$attends)
  shares <- c("share_no_ed_pop", "share_hs_inc_pop", "share_hs_com_pop",
              "share_col_inc_pop", "share_col_com_pop", "share_grad_pop")
  expect_equal(sum(unlist(out$collapsed[, ..shares])), 1)
})
