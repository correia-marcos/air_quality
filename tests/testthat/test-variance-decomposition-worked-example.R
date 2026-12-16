# ========================================================================================
# IDB: Air monitoring
# ========================================================================================
#' @Goal: Check the worked variance-decomposition example in
#   doc/tutorials/variance_decomposition.md.
#
#' @Description: Runs specification_variance_decomposition() on the 2 x 2 x 2 toy grid
#   from doc/tutorials/variance_decomposition.md and verifies every hand-computed sum of
#   squares, first-order share, total share, orthogonality residual, factor-order
#   invariance, and incomplete-grid refusal.
#
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

test_that("the worked variance-decomposition example reproduces hand-computed shares", {
  toy <- data.table::data.table(
    level          = rep(c("fine", "coarse"), each = 4L),
    buffer_km      = rep(c(3, 3, 10, 10), times = 2L),
    distance_power = rep(c(1, 2), times = 4L),
    gap            = c(13, 13, 9, 13, 7, 7, 3, 7))
  factors <- c("level", "buffer_km", "distance_power")

  # Section 3(a): grand mean 9 and total sum of squares 96.
  expect_equal(mean(toy$gap), 9)
  expect_equal(sum((toy$gap - mean(toy$gap))^2), 96)

  out <- specification_variance_decomposition(
    x        = toy,
    factors  = factors,
    response = "gap")

  # Section 3(b)-(c): exact term sums of squares and shares.
  expected_ss <- c(
    "level"                           = 72,
    "buffer_km"                       = 8,
    "distance_power"                  = 8,
    "level:buffer_km"                 = 0,
    "level:distance_power"            = 0,
    "buffer_km:distance_power"        = 8,
    "level:buffer_km:distance_power"  = 0)
  got_ss <- stats::setNames(out$terms$sum_sq, out$terms$term)
  expect_equal(got_ss[names(expected_ss)], expected_ss, tolerance = 1e-12)
  expect_equal(out$terms$share, out$terms$sum_sq / 96, tolerance = 1e-12)
  expect_true(out$balanced)
  expect_lt(abs(out$residual), 1e-12)

  # Section 3(c): first-order shares sum to 11/12; total shares sum to 13/12.
  expect_equal(out$indices$factor, factors)
  expect_equal(out$indices$first_order, c(3 / 4, 1 / 12, 1 / 12), tolerance = 1e-12)
  expect_equal(out$indices$total, c(3 / 4, 1 / 6, 1 / 6), tolerance = 1e-12)
  expect_equal(sum(out$indices$first_order), 11 / 12, tolerance = 1e-12)
  expect_equal(sum(out$indices$total), 13 / 12, tolerance = 1e-12)

  # Section 3(d): factor order does not change shares on a balanced grid; dropping a cell
  # is refused.
  rev_factors <- rev(factors)
  out_rev <- specification_variance_decomposition(
    x        = toy,
    factors  = rev_factors,
    response = "gap")
  expect_equal(
    out_rev$indices[match(factors, factor), first_order],
    out$indices$first_order,
    tolerance = 1e-12)
  expect_equal(
    out_rev$indices[match(factors, factor), total],
    out$indices$total,
    tolerance = 1e-12)
  expect_error(
    specification_variance_decomposition(toy[-8L], factors = factors, response = "gap"),
    "incomplete")
})
