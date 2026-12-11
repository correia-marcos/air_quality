# Santiago codes tertiary levels by completion: 2017 through p15a, 2024 through cine11.

level_of_years <- function(y) {
  as.integer(ifelse(y == 0, 1, ifelse(y < 12, 2, ifelse(y < 13, 3,
    ifelse(y < 17, 4, ifelse(y < 18, 5, 6))))))
}

test_that("Santiago 2017 codes the tertiary levels by their completion flag", {
  env <- new.env(parent = globalenv())
  sys.source(here::here("src", "city_specific", "registry.R"), env)
  sys.source(here::here("src", "city_specific", "santiago.R"), env)
  root <- tempfile("santiago-education-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  # Level (p15), completed (p15a), course (p14), INE's years and the expected years.
  cases <- data.frame(
    p15         = c(98, 5, 7, 7, 11, 12, 12, 12, 12, 12, 12, 12, 13, 13, 13, 13, 14,
                    14, 14, 99),
    p15a        = c(98, 1, 1, 2, 1, 1, 1, 1, 2, 2, 99, 2, 1, 1, 2, 99, 1, 1, 2, 99),
    p14         = c(98, 8, 4, 3, 3, 4, 5, 99, 4, 6, 5, 99, 1, 2, 1, 2, 4, 2, 1, 99),
    escolaridad = c(0, 8, 12, 11, 15, 16, 17, 99, 16, 17, 17, 99, 18, 19, 18, 19, 21,
                    21, 20, 99),
    expected    = c(0, 8, 12, 11, 15, 17, 17, 17, 16, 16, 16, NA, 19, 19, 17, 17, 23,
                    23, 19, NA))
  n <- nrow(cases)
  zone <- "13101011001"
  source_db <- file.path(root, "censo2017.duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(dbdir = source_db))
  DBI::dbWriteTable(con, "personas", data.frame(hogar_ref_id = seq_len(n),
    cases[, c("escolaridad", "p14", "p15", "p15a")], p17 = 1L, p08 = 1L, p09 = 30L,
    p07 = 1L, p16 = 2L))
  DBI::dbWriteTable(con, "hogares", data.frame(hogar_ref_id = seq_len(n),
                                               vivienda_ref_id = seq_len(n)))
  DBI::dbWriteTable(con, "viviendas", data.frame(vivienda_ref_id = seq_len(n),
                                                 zonaloc_ref_id = 1L))
  DBI::dbWriteTable(con, "zonas", data.frame(zonaloc_ref_id = 1L, geocodigo = zone))
  DBI::dbDisconnect(con, shutdown = TRUE)
  polygon <- sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0), ncol = 2,
                                        byrow = TRUE)))
  zones <- sf::st_sf(zona_id = zone, geometry = sf::st_sfc(polygon))

  out <- env$santiago_process_census_2017(zones, source_db = source_db,
    work_dir = file.path(root, "work"), out_dir = file.path(root, "out"), quiet = TRUE)
  micro <- out$individual[order(out$individual$raw_hogar_ref_id), ]

  expect_equal(micro$educ_years, cases$expected)
  expect_identical(micro$edu_level, level_of_years(cases$expected))
  expect_equal(micro$raw_p15a, cases$p15a)
})

test_that("Santiago 2024 codes completed degrees by cine11 and caps other years", {
  env <- new.env(parent = globalenv())
  sys.source(here::here("src", "city_specific", "registry.R"), env)
  sys.source(here::here("src", "city_specific", "santiago.R"), env)
  root <- tempfile("santiago-2024-education-")
  dir.create(file.path(root, "census"), recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  # ISCED attainment (cine11), INE's years and the expected completed years.
  cases <- data.frame(
    cine11      = c(1, 3, 5, 6, 6, 6, 8, 9, 9, 9, 10, 11, -99),
    escolaridad = c(0, 5, 10, 12, 15, 18, 14, 16, 19, -99, 18, 22, -99),
    expected    = c(0, 5, 10, 12, 15, 16, 14, 17, 17, 17, 19, 23, NA))
  persons <- data.frame(comuna = 13101, parentesco = 1, sexo = 1, edad = 30,
    cases[, c("escolaridad", "cine11")], sit_fuerza_trabajo = 1, p28_autoid_pueblo = 2)
  csv <- file.path(root, "personas_censo2024.csv")
  utils::write.table(persons, csv, sep = ";", row.names = FALSE, quote = FALSE)
  utils::zip(file.path(root, "census", "chile_census_2024_people.zip"), csv,
             flags = "-j -q")
  polygon <- sf::st_polygon(list(matrix(c(0, 0, 1, 0, 1, 1, 0, 1, 0, 0), ncol = 2,
                                        byrow = TRUE)))
  communes <- sf::st_sf(CUT = "13101", geometry = sf::st_sfc(polygon))

  out <- env$santiago_process_census_2024(census_dir = file.path(root, "census"),
    sf_data = communes, match_col = "CUT", out_dir = file.path(root, "out"),
    quiet = TRUE)
  micro <- out$individual

  expect_equal(micro$educ_years, cases$expected)
  expect_identical(micro$edu_level, level_of_years(cases$expected))
  expect_equal(micro$raw_cine11, ifelse(cases$cine11 < 0, NA, cases$cine11))
})
