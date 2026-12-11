test_that("Bogotá joins unique source-hours on the documented ending hour", {
  env <- new.env(parent = globalenv())
  for (path in c("src/general_utilities/base_utils.R", "src/city_specific/registry.R",
                 "src/city_specific/bogota.R")) {
    sys.source(here::here(path), env)
  }
  work <- tempfile("bogota-intervals-")
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  district <- file.path(work, "district")
  national <- file.path(work, "national")
  dir.create(district, recursive = TRUE)
  dir.create(national)

  # The first station has a district series with a gap. The second uses SISAIRE.
  sheet <- data.frame(a = c("metadata", "DateTime", "", "units", "31-12-2022 24:00",
                            "01-01-2023 01:00", "01-01-2023 02:00"),
                      b = c("", "USME", "PM10", "ug/m3", "7", "5", "----"))
  writexl::write_xlsx(sheet, file.path(district, "USME_2023.xlsx"))
  stations <- sf::st_sf(station_name = c("USME", "RURAL"),
                        geometry = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 0))))
  samples <- data.frame(
    Estacion = "RURAL",
    Fecha.inicial = c("2022-12-31 23:00", "2023-01-01 00:00", "2023-01-01 00:05",
                      "2023-01-01 00:10", "2023-01-01 01:00", "2023-01-01 04:00",
                      "2023-01-01 05:55", "2023-01-01 06:00", "2023-12-31 23:00"),
    Fecha.final = c("2022-12-31 23:59", "2023-01-01 00:04", "2023-01-01 00:09",
                    "2023-01-01 00:14", "2023-01-01 02:00", "2023-01-01 04:00",
                    "2023-01-01 06:05", NA, "2023-12-31 23:59"),
    PM10 = c(7, 2, 8, 8, 11, 14, 15, 16, 99))
  usme <- transform(samples[1:5, ], Estacion = "USME")
  write.csv(rbind(samples, usme), file.path(national, "one.csv"), row.names = FALSE)
  write.csv(samples[2, ], file.path(national, "repeat.csv"), row.names = FALSE)

  result <- env$bogota_process_stations_data_to_parquet(
    rmcab_folder = district, sisaire_folder = national, stations_sf = stations,
    out_dir = work, years = 2023L, tz = "UTC", verbose = FALSE)
  values <- as.data.frame(result)
  values$hour <- format(values$datetime, "%m-%d %H", tz = "UTC")
  rural <- values[values$station == "RURAL", ]
  expect_equal(rural$pm10[match(sprintf("01-01 %02d", c(0, 1, 2, 4, 5, 6)), rural$hour)],
               c(7, 6, 11, 14, 15, 16))
  expect_equal(nrow(rural), 6L)
  urban <- values[values$station == "USME", ]
  expect_equal(urban$pm10[match(c("01-01 00", "01-01 01", "01-01 02"), urban$hour)],
               c(7, 5, NA))
  folder <- file.path(work, "bogota_rmcab_sisaire_comparison")
  monthly <- read.csv(file.path(folder, "discrepancy_monthly.csv"))
  expect_equal(monthly$unresolved_intervals[monthly$station == "RURAL"], 3)
  comparison <- monthly[monthly$station == "USME", ]
  expect_equal(comparison$overlap_count, 2)
  expect_equal(comparison$unequal_hours, 1)
  expect_equal(comparison$sisaire_only, 1)
  expect_equal(comparison$mean_abs_diff, 0.5)
})
