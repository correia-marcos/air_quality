# ========================================================================================
# IDB: Air monitoring — numerical and artifact baseline comparisons
# ========================================================================================
#' @Goal: Compare generated analytical products against a reviewed baseline.
#
#' @Description: Implements the derived rounding-step rule for keyed tables and exact
#   comparison rules for keyless tables, GeoPackages, and LaTeX files registered in
#   `config/verification_comparisons.csv`.
#
#' @Summary:
#   1. compare_numerical_tables
#   2. compare_registered_artifact
#
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ----------------------------------------------------------------------------------------
# Function: compare_numerical_tables
#
#' @param actual,expected Data frames with the same columns; `expected` is the baseline.
#' @param keys Unique row identifiers; compared exactly.
#' @param rounding_steps Integer m: rounding steps on the longest chain from the declared
#   inputs to any column, counted as in `doc/guides/verification-baseline.md`. 0 requires
#   equality.
#' @param bound_scale `"value"` scales each difference by its baseline value; `"column"`
#   by the column's largest baseline magnitude.
#' @return Data frame, invisibly: one row per compared double column with its largest
#   absolute difference, its largest scaled difference and the bound 2 gamma_m. Stops on
#   any schema, class, key, missingness or non-double difference, or a bound exceeded.
#' @details A double passes when |actual - expected| <= 2 gamma_m S, with
#   gamma_m = m u / (1 - m u) and u = 2^-53. A sum of k terms, added in any order, lies
#   within gamma_(k-1) of its exact value relative to the sum of the magnitudes, and
#   relative errors along a chain add (Higham 2002, Accuracy and Stability of Numerical
#   Algorithms, sec. 3.1 and ch. 4); two computations that differ only in rounding
#   (summation order, threads, accumulator width) therefore differ by at most twice that.
#   For chains of nonnegative terms the sum of magnitudes is the value itself, so
#   S = |baseline value| and the bound is proven. Signed or model-based outputs, where
#   values near zero come from cancellation, use S = the column's largest baseline
#   magnitude; their count covers only their sums, so the bound is a strict screen.
#   Integers, dates, identifiers, counts and missingness are exact.
# ----------------------------------------------------------------------------------------
compare_numerical_tables <- function(actual, expected, keys, rounding_steps = 0L,
                                     bound_scale = c("value", "column")) {
  bound_scale <- match.arg(bound_scale)
  if (!identical(names(actual), names(expected)) || nrow(actual) != nrow(expected)) {
    stop("Schema names or row count differ.")
  }
  if (!length(keys) || !all(keys %in% names(actual))) {
    stop("Declare valid comparison keys.")
  }
  if (!identical(lapply(actual, class), lapply(expected, class))) {
    stop("Column classes differ.")
  }
  if (anyDuplicated(actual[keys]) || anyDuplicated(expected[keys])) {
    stop("Comparison keys are not unique.")
  }
  a <- actual[do.call(order, actual[keys]), , drop = FALSE]
  b <- expected[do.call(order, expected[keys]), , drop = FALSE]
  rownames(a) <- rownames(b) <- NULL
  u <- 2^-53
  bound <- 2 * rounding_steps * u / (1 - rounding_steps * u)
  differences <- data.frame(column = character(), max_abs_diff = numeric(),
                            max_scaled_diff = numeric(), bound = numeric())
  failures <- character()
  for (col in names(a)) {
    x <- a[[col]]
    y <- b[[col]]
    if (!identical(is.na(x), is.na(y))) {
      failures <- c(failures, col)
      next
    }
    if (is.double(x) && !is.object(x) && !col %in% keys) {
      finite <- is.finite(x) & is.finite(y)
      special <- (is.na(x) & is.na(y)) | (x == y)
      gap <- abs(x[finite] - y[finite])
      scale <- if (bound_scale == "value") abs(y[finite]) else max(abs(y[finite]), 0)
      # A zero scale admits no difference.
      scaled <- ifelse(gap == 0, 0, gap / scale)
      worst <- max(scaled, 0)
      differences[nrow(differences) + 1L, ] <- list(col, max(gap, 0), worst, bound)
      if (worst > bound || !all(special[!finite])) {
        failures <- c(failures,
                      sprintf("%s (scaled difference %.3g, bound %.3g)", col, worst, bound))
      }
    } else if (!identical(x, y)) {
      failures <- c(failures, col)
    }
  }
  if (length(failures)) {
    stop("Numerical/structural differences: ", paste(failures, collapse = ", "))
  }
  invisible(differences)
}

# ----------------------------------------------------------------------------------------
# Function: compare_registered_artifact
#
#' @param actual_path,baseline_path Generated product and reviewed baseline filenames.
#' @param keys Unique table identifiers. Empty for TeX, compared as literal lines, and for
#   tables without a unique key, compared as sorted multisets (`rounding_steps` 0).
#' @param rounding_steps,bound_scale Declared rounding steps and scale, as in
#   `compare_numerical_tables()`.
#' @return The observed differences from `compare_numerical_tables()`, invisibly (no rows
#   for TeX or keyless tables), or a comparison error. Does not modify either file.
#' @details CSV and Parquet compare keyed tables; TeX compares literal lines. GeoPackages
#   compare attributes and exact geometry/CRS. A table without a unique key, such as the
#   person-level census records where two people can share every recorded attribute, is
#   sorted on all its columns and must be identical, duplicates included. Figures are
#   compared through the data they draw (`write_plot_layers()`) and a separate pixel
#   review; byte equality is not a rendering criterion.
# ----------------------------------------------------------------------------------------
compare_registered_artifact <- function(actual_path, baseline_path, keys,
                                        rounding_steps = 0L, bound_scale = "value") {
  none <- data.frame(column = character(), max_abs_diff = numeric(),
                     max_scaled_diff = numeric(), bound = numeric())
  extension <- tolower(tools::file_ext(actual_path))
  if (!identical(extension, tolower(tools::file_ext(baseline_path)))) {
    stop("Comparison file formats differ.")
  }
  if (extension == "tex") {
    if (!identical(readLines(actual_path, warn = FALSE),
                   readLines(baseline_path, warn = FALSE))) {
      stop("TeX content differs.")
    }
    return(invisible(none))
  }
  read_table <- function(path) {
    if (extension == "parquet") return(as.data.frame(arrow::read_parquet(path)))
    if (extension == "csv") return(utils::read.csv(path, stringsAsFactors = FALSE))
    if (extension == "gpkg") {
      spatial <- sf::st_read(path, quiet = TRUE)
      table <- sf::st_drop_geometry(spatial)
      table$.geometry <- vapply(sf::st_as_binary(sf::st_geometry(spatial)),
        digest::digest, character(1), algo = "sha256", serialize = FALSE)
      attr(table, "crs") <- sf::st_crs(spatial)
      return(table)
    }
    stop("Unsupported numerical comparison format: ", extension)
  }
  actual <- read_table(actual_path)
  baseline <- read_table(baseline_path)
  if (!identical(attr(actual, "crs"), attr(baseline, "crs"))) stop("CRS differs.")
  if (length(keys)) {
    return(compare_numerical_tables(actual, baseline, keys, rounding_steps, bound_scale))
  }
  # See @details: a keyless table compares as a sorted multiset.
  if (rounding_steps != 0) {
    stop("A table without keys compares exactly; declare 0 steps.")
  }
  if (!identical(names(actual), names(baseline)) || nrow(actual) != nrow(baseline) ||
      !identical(lapply(actual, class), lapply(baseline, class))) {
    stop("Schema names, classes or row count differ.")
  }
  data.table::setDT(actual)
  data.table::setDT(baseline)
  data.table::setorderv(actual, names(actual), na.last = TRUE)
  data.table::setorderv(baseline, names(baseline), na.last = TRUE)
  differ <- names(actual)[!mapply(identical, actual, baseline)]
  if (length(differ)) {
    stop("Keyless table content differs: ", paste(differ, collapse = ", "))
  }
  invisible(none)
}
