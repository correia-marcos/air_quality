# ============================================================================================
# IDB: Air monitoring
# ============================================================================================
#' @Goal: Golden-value regression test for aggregate_idw_exposure() at geo level.
#
#' @Description: Runs the real estimator (DuckDB SQL and all) on the toy fixture from
#   helper-fixtures.R and compares every output column to hand-computed values:
#
#     hourly idw       g1: h0 = (60*1 + 120/2) / 1.5     = 80
#                      g1: h1 = 40 / 1                   = 40   (s2 missing: re-norm)
#                      g2: h0 = (60 + 120 + 300/2) / 2.5 = 132
#                      g2: h1 = (40 + 60/2) / 1.5        = 46.666...
#                      h2: all stations missing -> no geo-hour rows
#     annual avg_pm10  g1 = (80 + 40) / 2 = 60;  g2 = (132 + 46.666...) / 2 = 89.333...
#     total_hrs_pm10   2 for both units (h2 contributes nothing)
#     hrs_d_pm10_it*   WHO thresholds 150/100/75/50 counted with >=:
#                      g1: 0, 0, 1, 1   (80 crosses 75 and 50; 40 none)
#                      g2: 0, 1, 1, 1   (132 crosses 100/75/50; 46.67 none)
#     d = 0            g3's only pair is excluded (with a diagnostic), so g3 is
#                      absent from the exposure output.
#
#   First run needs network: DuckDB downloads its ICU extension. Any pipeline run in
#   the project container has already cached it.
#
#' @Date: August 2026
#' @Author: Marcos Paulo (initial draft by Claude Code)
# ============================================================================================

test_that("aggregate_idw_exposure reproduces the hand-computed toy values", {
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("duckdb", minimum_version = "0.9.2")

  root <- tempfile("idw_toy_")
  dir.create(root)
  fx <- make_toy_fixture(root)

  # The spec footnote requires d = 0 pairs to be reported, not silently dropped.
  expect_message(
    out <- aggregate_idw_exposure(
      arrow_dir      = fx$arrow,
      geo_sta_pq     = fx$dist_pq,
      census_col     = fx$census,
      pop_col        = "pop_total",
      group_var      = "education_mean",
      n_groups       = 2L,
      group_name     = "edu_half",
      quintile_level = "geo",
      buffer_km      = 3,
      distance_power = 1,
      target_years   = 2023,
      pollutants     = "pm10",
      mem_gb         = 1,
      n_threads      = 1,
      out_dir        = file.path(root, "out"),
      out_name       = "toy",
      chunk_by_month = FALSE,
      quiet          = FALSE,
      return_data    = TRUE
    ),
    "excluded"
  )

  res <- data.table::as.data.table(out$exposure_yearly)
  data.table::setkey(res, geo_id)

  # g3's only station pair had d = 0, so no exposure rows survive for it.
  expect_setequal(res$geo_id, c("g1", "g2"))

  expect_equal(res["g1"]$avg_pm10, 60)
  expect_equal(res["g2"]$avg_pm10, (132 + 70 / 1.5) / 2)

  # Count columns arrive as BIGINT; as.numeric() keeps this bit64-proof.
  expect_equal(as.numeric(res["g1"]$total_hrs_pm10), 2)
  expect_equal(as.numeric(res["g2"]$total_hrs_pm10), 2)

  expect_equal(as.numeric(res["g1"]$hrs_d_pm10_it1), 0)
  expect_equal(as.numeric(res["g1"]$hrs_d_pm10_it2), 0)
  expect_equal(as.numeric(res["g1"]$hrs_d_pm10_it3), 1)
  expect_equal(as.numeric(res["g1"]$hrs_d_pm10_it4), 1)
  expect_equal(as.numeric(res["g2"]$hrs_d_pm10_it1), 0)
  expect_equal(as.numeric(res["g2"]$hrs_d_pm10_it2), 1)
  expect_equal(as.numeric(res["g2"]$hrs_d_pm10_it3), 1)
  expect_equal(as.numeric(res["g2"]$hrs_d_pm10_it4), 1)

  # The Parquet checkpoint carries the same rows (referees open it directly).
  on_disk <- data.table::as.data.table(arrow::read_parquet(out$exposure_path))
  expect_setequal(on_disk$geo_id, c("g1", "g2"))
})

# Exponent 2 (specification sensitivity only) squares the weights, w = 1 / d^2:
#   g1: h0 = (60*1 + 120/4) / 1.25 = 72;  h1 = 40;  avg = 56;  IT counts 0, 0, 0, 1
#   g2: h0 = (60 + 120 + 300/4) / 2.25 = 113.33...;  h1 = (40 + 60/4) / 1.25 = 44
#       avg = (113.33... + 44) / 2;  IT counts 0, 1, 1, 1
# Eligibility and observed hours do not depend on the exponent.
test_that("exponent 2 squares the weights and leaves eligibility and hours unchanged", {
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("duckdb", minimum_version = "0.9.2")

  root <- tempfile("idw_toy_p2_")
  dir.create(root)
  fx <- make_toy_fixture(root)
  out <- suppressMessages(aggregate_idw_exposure(
    arrow_dir      = fx$arrow,
    geo_sta_pq     = fx$dist_pq,
    census_col     = fx$census,
    pop_col        = "pop_total",
    group_var      = "education_mean",
    n_groups       = 2L,
    group_name     = "edu_half",
    quintile_level = "geo",
    buffer_km      = 3,
    distance_power = 2,
    target_years   = 2023,
    pollutants     = "pm10",
    mem_gb         = 1,
    n_threads      = 1,
    out_dir        = file.path(root, "out"),
    out_name       = "toy_p2",
    chunk_by_month = FALSE,
    quiet          = TRUE,
    return_data    = TRUE))

  res <- data.table::as.data.table(out$exposure_yearly)
  data.table::setkey(res, geo_id)
  expect_setequal(res$geo_id, c("g1", "g2"))
  expect_equal(res["g1"]$avg_pm10, 56)
  expect_equal(res["g2"]$avg_pm10, (255 / 2.25 + 44) / 2)
  expect_equal(as.numeric(res$total_hrs_pm10), c(2, 2))
  expect_equal(as.numeric(unlist(res["g1", .(hrs_d_pm10_it1, hrs_d_pm10_it2,
                                              hrs_d_pm10_it3, hrs_d_pm10_it4)])),
               c(0, 0, 0, 1))
  expect_equal(as.numeric(unlist(res["g2", .(hrs_d_pm10_it1, hrs_d_pm10_it2,
                                              hrs_d_pm10_it3, hrs_d_pm10_it4)])),
               c(0, 1, 1, 1))
})

test_that("an hour exactly at a WHO target counts despite last-digit rounding", {
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("duckdb", minimum_version = "0.9.2")

  # One station 2.3 km from g1 reads exactly 50 (the PM10 IT4 target). With w = 1/2.3,
  # (50 * w) / w is 49.999999999999993 in floating point, so `idw >= 50` alone fails.
  w <- 1 / 2.3
  expect_lt((50 * w) / w, 50)

  root <- tempfile("idw_tie_")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  dist <- data.table::data.table(geo_id = c("g1", "g2"), station_id = c("s1", "s2"),
                                 distance_km = c(2.3, 1))
  arrow::write_parquet(dist, file.path(root, "dist.parquet"))
  poll <- data.table::data.table(station = c("s1", "s2"),
    datetime = as.POSIXct("2023-01-01 00:00:00", tz = "UTC"), pm10 = c(50, 10))
  dir.create(file.path(root, "arrow", "year=2023"), recursive = TRUE)
  arrow::write_parquet(poll, file.path(root, "arrow", "year=2023", "part-0.parquet"))
  census <- data.table::data.table(geo_id = c("g1", "g2"), pop_total = c(100, 200),
                                   education_mean = c(5, 15))

  out <- suppressMessages(aggregate_idw_exposure(
    arrow_dir      = file.path(root, "arrow"),
    geo_sta_pq     = file.path(root, "dist.parquet"),
    census_col     = census,
    pop_col        = "pop_total",
    group_var      = "education_mean",
    n_groups       = 2L,
    group_name     = "edu_half",
    quintile_level = "geo",
    buffer_km      = 3,
    distance_power = 1,
    target_years   = 2023,
    pollutants     = "pm10",
    mem_gb         = 1,
    n_threads      = 1,
    out_dir        = file.path(root, "out"),
    out_name       = "toy_tie",
    chunk_by_month = FALSE,
    quiet          = TRUE,
    return_data    = TRUE))

  res <- data.table::as.data.table(out$exposure_yearly)
  data.table::setkey(res, geo_id)
  expect_equal(as.numeric(unlist(res["g1", .(hrs_d_pm10_it3, hrs_d_pm10_it4)])), c(0, 1))
  expect_equal(as.numeric(res["g2"]$hrs_d_pm10_it4), 0)
})

test_that("run_idw_city writes ungrouped adults whose later groups match direct assignment", {
  testthat::skip_if_not_installed("arrow")
  testthat::skip_if_not_installed("duckdb", minimum_version = "0.9.2")

  root <- tempfile("idw_groups_")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  fx <- make_toy_fixture(root)

  # Census order. p1 and p2 share income and unit, and the first income cut (0.2 of ten
  # weights) falls between them; p12 has no schooling or income and p11 is under 25.
  adults <- data.table::data.table(person_id = 1:12,
    geo_id        = c("g1", "g1", "g2", "g2", "g3", "g1",
                      "g2", "g1", "g2", "g3", "g1", "g3"),
    adult         = c(1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 0, 1),
    person_weight = 1,
    educ_years    = c(17, 0, 12, 9, 12, 19, 12, 9, 17, 0, 12, NA),
    income        = c(100, 100, 50, 300, 300, 500, 200, 200, 900, 700, 0, NA))

  # Cut the groups inside aggregate_idw_exposure(), from the census it reads.
  old <- function(var, n, col) suppressMessages(aggregate_idw_exposure(
    arrow_dir = fx$arrow, geo_sta_pq = fx$dist_pq, census_col = adults,
    group_var = var, n_groups = n, group_name = col, quintile_level = "individual",
    buffer_km = 3, target_years = 2023, pollutants = "pm10", mem_gb = 1,
    n_threads = 1, out_dir = file.path(root, "old"), out_name = col,
    chunk_by_month = FALSE, quiet = TRUE, return_data = TRUE))
  old_edu <- old("educ_years", 5L, "edu_quintile")
  old_inc <- old("income", 5L, "income_quintile")

  new <- suppressMessages(run_idw_city(city_label = "Toy", city_id = "toy",
    arrow_dir = fx$arrow, distance_power = 1, geo_sta_pq = fx$dist_pq,
    micro_census = adults, buffer_km = 3, outdir_exp = file.path(root, "new"),
    mem_gb = 1, n_threads = 1))

  # Two files, no geo-level file, and the adults in census order without groups.
  expect_setequal(list.files(file.path(root, "new", "toy")),
                  c("toy_3km_idw_exposure.parquet", "toy_indiv_groups.parquet"))
  written <- function() data.table::as.data.table(arrow::read_parquet(new$individual_path))
  expect_equal(written()$person_id, adults[adult == 1, person_id])
  expect_false(any(c("edu_quintile", "income_quintile") %in% names(written())))

  # The same exposure, and the same groups cut from the written adults afterwards.
  exposure <- data.table::as.data.table(arrow::read_parquet(new$exposure_path))
  expect_equal(exposure[order(geo_id), avg_pm10],
               old_edu$exposure_yearly[order(geo_id), avg_pm10])
  edu <- assign_socio_group(written(), "educ_years", "person_weight", 5L, "edu_quintile")
  inc <- assign_socio_group(written(), "income", "person_weight", 5L, "income_quintile")
  expect_equal(edu[order(person_id), edu_quintile],
               old_edu$individual_quintiles[order(person_id), edu_quintile])
  expect_equal(inc[order(person_id), income_quintile],
               old_inc$individual_quintiles[order(person_id), income_quintile])
  expect_equal(inc[order(person_id), income_quintile][1:2], c(1L, 2L))

  # Ranking income after an education sort swaps p1 and p2: why census order matters.
  sorted <- assign_socio_group(written(), "educ_years", "person_weight", 5L, "e")
  moved  <- assign_socio_group(sorted, "income", "person_weight", 5L, "income_quintile")
  expect_equal(moved[order(person_id), income_quintile][1:2], c(2L, 1L))
})
