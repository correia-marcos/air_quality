# ==========================================================================================
# IDB: Air monitoring — Design A specification panel and its variance decomposition
# ==========================================================================================
#' @Goal: One row per Design A specification, baselines and the exact variance shares.
#' @Description: The panel joins the Design A grid tables into one analysable table whose
#   fields are labelled by role (identifier, choice, sample, mechanism, estimate,
#   reference). The variance decomposition attributes the spread of a gap over the
#   balanced grid of choices to each choice and their interactions.
#' @Summary:
#   1. specification_panel
#   2. specification_add_baselines
#   3. specification_variance_decomposition
#   4. specification_overall_summary
#   5. specification_choice_summary
#   6. specification_level_summary
#   7. specification_cross_city_summary
#' @Date: October 2026
#' @Author: Marcos Paulo
# ==========================================================================================

# ------------------------------------------------------------------------------------------
# Function: specification_panel
#
#' @param contrasts       data.table; design_a_grid_contrasts.
#' @param profiles        data.table; design_a_grid_profiles.
#' @param samples         data.table; design_a_grid_samples.
#' @param support_sizes   data.table; design_a_grid_support_sizes.
#' @param station_weights data.table; design_a_grid_station_weights.
#' @param decomposition   data.table; design_a_grid_decomposition.
#' @param ladders         data.table; city_id, level, label and fine_to_coarse.
#' @param contrast_labels named character; headline contrast of each grouping.
#' @param n_groups        named integer; defined number of groups of each grouping.
#
#' @return  data.table with one row per city, outcome, grouping, buffer, exponent and
#   support: identifiers, choices, sample and mechanism descriptors, estimates and the
#   fixed-sample decomposition against (3 km, exponent 1).
#
#' @details
#   Every input row is a Design A estimate on its own sample, so the panel is a complete
#   factorial within each city. Sample and mechanism descriptors depend on the pollutant
#   (avg and threshold outcomes of one pollutant share a sample). The endpoint shares come
#   from the profiles: the population shares of the first and last group in the sample.
# ------------------------------------------------------------------------------------------
specification_panel <- function(contrasts, profiles, samples, support_sizes,
                                station_weights, decomposition, ladders,
                                contrast_labels, n_groups) {
  keys <- c("city_id", "grouping", "spec", "level", "outcome")
  x <- copy(contrasts)[, !c("variance_identity_error", "sample_matches_assignment")]
  x[, pollutant := sub("^.*_(pm10|pm25).*$", "\\1", outcome)]
  x[, `:=`(
    census_year   = as.integer(sub("^.*_", "", city_id)),
    metric        = data.table::fcase(grepl("^avg", outcome), "annual_mean",
                                      grepl("it1$", outcome), "hours_it1",
                                      grepl("it2$", outcome), "hours_it2"),
    outcome_unit  = data.table::fifelse(grepl("^avg", outcome), "concentration",
                                        "hours per year"),
    contrast_label = contrast_labels[grouping],
    n_groups      = n_groups[grouping],
    sample_key    = paste(city_id, pollutant, paste0(buffer_km, "km"), sep = "|"))]

  # Endpoint-group shares of each sample, from the profiles
  ends <- profiles[, .(low_group_share = share[group == min(group)],
                       high_group_share = share[group == max(group)]), by = keys]
  x <- merge(x, ends, by = keys)

  # Supports: label, rank (1 = finest) and branch
  x <- merge(x, ladders[, .(city_id, level, level_label = label,
                            level_rank = fine_to_coarse)], by = c("city_id", "level"))
  x[, branch := data.table::fifelse(city_id == "bogota_2018" & level == "localidad",
                                    "localidad", "main")]

  # Sample, support-size and station-weight descriptors of the pollutant's sample
  by_spec <- c("city_id", "buffer_km", "distance_power", "pollutant")
  x <- merge(x, samples[, .(city_id, buffer_km, distance_power, pollutant,
    sample_population, sample_fine_units, sample_share_city, overlap_with_reference,
    share_in_reference)], by = by_spec)
  x <- merge(x, support_sizes[, .(city_id, spec, pollutant, level, n_level_units,
    pw_unit_area_km2, median_unit_area_km2, pw_unit_population)],
    by = c("city_id", "spec", "pollutant", "level"))
  x <- merge(x, station_weights, by = by_spec)

  # Fixed-sample decomposition against the reference (3 km, exponent 1)
  x <- merge(x, decomposition[, .(city_id, grouping, spec, level, outcome,
    gap_ref_exposure = gap_ref_own, delta_exposure_total = total_change,
    delta_exposure_fixed_sample = exposure_change,
    delta_exposure_composition = sample_expansion - sample_contraction,
    common_population)], by = keys)

  x[, spec_id := paste(city_id, outcome, grouping, paste0(buffer_km, "km"),
                       paste0("p", distance_power), level, sep = "|")]
  setcolorder(x, c("spec_id", "city_id", "census_year", "outcome", "pollutant", "metric",
                   "outcome_unit", "grouping", "n_groups", "contrast_label", "buffer_km",
                   "distance_power", "level", "level_label", "level_rank", "branch"))
  setorder(x, city_id, outcome, grouping, buffer_km, distance_power, level_rank)
  x[]
}

# ------------------------------------------------------------------------------------------
# Function: specification_add_baselines
#
#' @param panel data.table; the output of specification_panel().
#' @param baseline_grouping string; the paper's grouping, "edu_bachelor" (adults below a
#                  bachelor's degree against the rest) since 26 November 2026.
#
#' @return  the panel with the paper-baseline and finest-support references added.
#
#' @details
#   The paper baseline of a city and outcome is baseline_grouping, the finest support,
#   3 km and exponent 1: the manuscript estimate. delta_vs_paper is the total
#   departure from it,
#   and n_choices_vs_paper counts the choices that differ (grouping, buffer, exponent,
#   support), so rows with one change give the one-at-a-time view. gap_paper_sd divides
#   every gap by the paper baseline's all-adult SD of fine exposure: one fixed scale per
#   city and outcome. Groupings change the estimand, so their deltas compare different
#   contrasts. The finest-support reference holds the people fixed (Design A).
# ------------------------------------------------------------------------------------------
specification_add_baselines <- function(panel, baseline_grouping) {
  x <- copy(panel)
  paper <- x[grouping == baseline_grouping & level_rank == 1 & buffer_km == 3 &
               distance_power == 1, .(city_id, outcome, gap_paper = gap, sd_paper = sd0)]
  stopifnot(!anyDuplicated(paper[, .(city_id, outcome)]))
  x <- merge(x, paper, by = c("city_id", "outcome"))
  x[, `:=`(
    delta_vs_paper       = gap - gap_paper,
    n_choices_vs_paper   = (grouping != baseline_grouping) + (buffer_km != 3) +
                           (distance_power != 1) + (level_rank != 1),
    sign_change_vs_paper = sign(gap) != sign(gap_paper),
    gap_paper_sd         = gap / sd_paper)]
  fine <- x[level_rank == 1, .(city_id, outcome, grouping, buffer_km, distance_power,
                               gap_ref_fine = gap)]
  x <- merge(x, fine, by = c("city_id", "outcome", "grouping", "buffer_km",
                             "distance_power"))
  x[, delta_resolution := gap - gap_ref_fine]
  setorder(x, city_id, outcome, grouping, buffer_km, distance_power, level_rank)
  x[]
}

# ------------------------------------------------------------------------------------------
# Function: specification_variance_decomposition
#
#' @param x        data.table; one city and outcome, one row per grid point.
#' @param factors  character; choice columns (each treated as a factor).
#' @param response string; the column decomposed, e.g. "gap".
#
#' @return  list: terms (one row per main effect and interaction: sum of squares and share
#   of the total) and indices (per factor: first-order and total share), plus balanced
#   and the residual of the decomposition.
#
#' @details
#   On a complete grid with one row per combination of choices, the saturated factorial
#   ANOVA splits the total sum of squares exactly into orthogonal main-effect and
#   interaction terms: the functional-ANOVA (Sobol) decomposition with each chosen value
#   weighted equally. The first-order share of a choice is its main-effect share; its
#   total share adds every interaction that contains it. The shares describe the chosen
#   grid; denser values of a choice weight that region more. There is no sampling model:
#   rows are deterministic transformations of the same data, so no test or interval.
#   An incomplete grid is refused, because sequential sums of squares then depend on
#   the order of the terms.
# ------------------------------------------------------------------------------------------
specification_variance_decomposition <- function(x, factors, response = "gap") {
  x <- copy(x)
  for (f in factors) set(x, j = f, value = factor(x[[f]]))
  cells <- x[, .N, by = factors]
  balanced <- nrow(cells) == prod(vapply(factors, function(f) nlevels(x[[f]]), 1L)) &&
    all(cells$N == 1L) && all(is.finite(x[[response]]))
  if (!balanced) stop("The grid is incomplete; the decomposition needs every cell once.")

  fit <- stats::aov(stats::reformulate(paste(factors, collapse = " * "), response),
                    data = x)
  table <- summary(fit)[[1]]
  terms <- data.table(term = trimws(rownames(table)), sum_sq = table[["Sum Sq"]])
  terms <- terms[term != "Residuals"]
  total <- sum((x[[response]] - mean(x[[response]]))^2)
  terms[, `:=`(share = sum_sq / total, order = lengths(strsplit(term, ":", fixed = TRUE)))]

  indices <- data.table(factor = factors,
    first_order = vapply(factors, function(f) terms[term == f, share], numeric(1)),
    total = vapply(factors, function(f) {
      terms[vapply(strsplit(term, ":", fixed = TRUE), function(t) f %in% t, logical(1)),
            sum(share)]
    }, numeric(1)))
  list(terms = terms, indices = indices, balanced = balanced,
       residual = total - sum(terms$sum_sq))
}

# ------------------------------------------------------------------------------------------
# Function: specification_overall_summary
#
#' @param panel data.table; output of specification_add_baselines().
#
#' @return  data.table with one row per city and outcome: baseline gap, specification
#   count, mean, SD, median, quartiles, IQR, min, max, range, baseline-exposure-SD ratios
#   and sign stability across all finite specifications in the panel.
#
#' @details
#   Summarizes overall specification sensitivity within each city and outcome in native
#   outcome units alongside ratios scaled by sd_paper (the paper baseline's all-adult SD
#   of fine exposure). Keeping cities separate prevents cross-city level differences and
#   unequal support counts from being confounded with specification sensitivity.
# ------------------------------------------------------------------------------------------
specification_overall_summary <- function(panel) {
  x <- data.table::as.data.table(panel)[is.finite(gap)]

  out <- x[, {
    qs     <- stats::quantile(gap, probs = c(0.25, 0.5, 0.75), names = FALSE)
    base   <- gap_paper[1L]
    exp_sd <- sd_paper[1L]
    sd_g   <- stats::sd(gap)
    rng_g  <- max(gap) - min(gap)
    scale_ok <- is.finite(exp_sd) && exp_sd > 0
    .(n_specs                = .N,
      baseline_gap           = base,
      sd_paper               = exp_sd,
      mean_gap               = mean(gap),
      sd_gap                 = sd_g,
      median_gap             = qs[2L],
      p25_gap                = qs[1L],
      p75_gap                = qs[3L],
      iqr_gap                = qs[3L] - qs[1L],
      min_gap                = min(gap),
      max_gap                = max(gap),
      range_gap              = rng_g,
      sd_over_exposure_sd    = if (scale_ok) sd_g / exp_sd else NA_real_,
      range_over_exposure_sd = if (scale_ok) rng_g / exp_sd else NA_real_,
      share_positive         = mean(gap > 0),
      share_same_sign        = mean(sign(gap) == sign(base)))
  }, by = .(city_id, outcome, pollutant, metric, outcome_unit)]

  data.table::setorder(out, city_id, outcome)
  out[]
}

# ------------------------------------------------------------------------------------------
# Function: specification_choice_summary
#
#' @param panel            data.table; output of specification_add_baselines().
#' @param choices          character; analytical choice columns in `panel`.
#' @param variance_indices optional data.table; variance_decomposition_indices (uses
#   `range == "all_buffers"` when a `range` column is present).
#
#' @return  data.table with one row per city, outcome and choice: one-at-a-time range and
#   SD around the paper baseline, full-grid conditional range and SD holding the other
#   choices fixed, exposure-SD ratios and exact ANOVA first-order and total shares.
#
#' @details
#   One-at-a-time (OAT) statistics hold every other choice at the paper baseline row
#   (`n_choices_vs_paper == 0`), while conditional statistics evaluate the spread across
#   values of `choice` within every fixed combination of the remaining choices. Showing
#   both reveals choices whose effect depends on another choice (such as the IDW exponent
#   acting mainly at larger buffers where multiple stations are in range).
# ------------------------------------------------------------------------------------------
specification_choice_summary <- function(panel, choices, variance_indices = NULL) {
  x    <- data.table::as.data.table(panel)[is.finite(gap)]
  base <- x[n_choices_vs_paper == 0]
  stopifnot(nrow(base) > 0L, !anyDuplicated(base[, .(city_id, outcome)]))

  # Summarize one choice dimension at a time: OAT around baseline and conditional slices
  rows <- lapply(choices, function(ch) {
    others <- setdiff(choices, ch)
    join_k <- c("city_id", "outcome", others)

    oat_dt <- merge(x, base[, ..join_k], by = join_k)
    oat <- oat_dt[, .(
      oat_n      = .N,
      oat_min    = min(gap),
      oat_median = stats::median(gap),
      oat_max    = max(gap),
      oat_range  = max(gap) - min(gap),
      oat_sd     = stats::sd(gap)
    ), by = .(city_id, outcome)]

    slices <- x[, .(
      n_vals  = .N,
      s_range = max(gap) - min(gap),
      s_sd    = stats::sd(gap)
    ), by = join_k][n_vals >= 2L]
    cond <- slices[, .(
      cond_n_slices     = .N,
      cond_median_range = stats::median(s_range),
      cond_mean_range   = mean(s_range),
      cond_max_range    = max(s_range),
      cond_median_sd    = stats::median(s_sd),
      cond_mean_sd      = mean(s_sd)
    ), by = .(city_id, outcome)]

    part <- merge(base[, .(city_id, outcome, pollutant, metric, sd_paper)], oat,
                  by = c("city_id", "outcome"), all.x = TRUE)
    part <- merge(part, cond, by = c("city_id", "outcome"), all.x = TRUE)
    part[, choice := ch]
    part
  })

  out <- data.table::rbindlist(rows)
  out[, `:=`(
    oat_range_over_exposure_sd = data.table::fifelse(
      is.finite(sd_paper) & sd_paper > 0, oat_range / sd_paper, NA_real_),
    cond_median_range_over_exposure_sd = data.table::fifelse(
      is.finite(sd_paper) & sd_paper > 0, cond_median_range / sd_paper, NA_real_),
    cond_median_sd_over_exposure_sd = data.table::fifelse(
      is.finite(sd_paper) & sd_paper > 0, cond_median_sd / sd_paper, NA_real_))]

  if (!is.null(variance_indices)) {
    vi <- data.table::as.data.table(variance_indices)
    if ("range" %in% names(vi)) vi <- vi[range == "all_buffers"]
    vi <- vi[, .(city_id, outcome, choice = factor,
                 first_order_share = first_order, total_share = total)]
    out <- merge(out, vi, by = c("city_id", "outcome", "choice"), all.x = TRUE)
  } else {
    out[, `:=`(first_order_share = NA_real_, total_share = NA_real_)]
  }

  out[, choice_order := match(choice, choices)]
  data.table::setorder(out, city_id, outcome, choice_order)
  out[, choice_order := NULL]
  data.table::setcolorder(out, c("city_id", "outcome", "pollutant", "metric", "choice",
                                 "sd_paper"))
  out[]
}

# ------------------------------------------------------------------------------------------
# Function: specification_level_summary
#
#' @param panel   data.table; output of specification_add_baselines().
#' @param choices character; analytical choice columns in `panel`.
#
#' @return  data.table with one row per city, outcome, choice and choice value: count,
#   mean, SD, median, quartiles, min, max, range and sign stability across specifications
#   fixing that choice to that value.
#
#' @details
#   Provides the level-by-level marginal distributions behind the choice summary, allowing
#   direct comparison of specific values (such as IDW exponents 1, 2, 3 and 5 or
#   individual buffer radii) within each city and outcome.
# ------------------------------------------------------------------------------------------
specification_level_summary <- function(panel, choices) {
  x <- data.table::as.data.table(panel)[is.finite(gap)]

  rows <- lapply(choices, function(ch) {
    by_cols <- c("city_id", "outcome", "pollutant", "metric", ch)
    part <- x[, {
      qs <- stats::quantile(gap, probs = c(0.25, 0.5, 0.75), names = FALSE)
      .(n_specs         = .N,
        mean_gap        = mean(gap),
        sd_gap          = stats::sd(gap),
        median_gap      = qs[2L],
        p25_gap         = qs[1L],
        p75_gap         = qs[3L],
        min_gap         = min(gap),
        max_gap         = max(gap),
        range_gap       = max(gap) - min(gap),
        share_positive  = mean(gap > 0),
        share_same_sign = mean(sign(gap) == sign(gap_paper)))
    }, by = by_cols]
    data.table::setnames(part, ch, "choice_value")
    part[, `:=`(choice = ch, choice_value = as.character(choice_value))]
    part
  })

  out <- data.table::rbindlist(rows)
  out[, `:=`(choice_order = match(choice, choices),
             val_num      = suppressWarnings(as.numeric(choice_value)))]
  out[, val_is_char := is.na(val_num)]
  data.table::setorder(out, city_id, outcome, choice_order, val_is_char, val_num,
                       choice_value)
  out[, c("choice_order", "val_num", "val_is_char") := NULL]
  data.table::setcolorder(out, c("city_id", "outcome", "pollutant", "metric", "choice",
                                 "choice_value"))
  out[]
}

# ------------------------------------------------------------------------------------------
# Function: specification_cross_city_summary
#
#' @param choice_summary data.table; output of specification_choice_summary().
#
#' @return  data.table with equal-weighted cross-city statistics per metric (and across
#   all metrics) and choice on dimensionless scales: OAT and conditional spread in
#   baseline exposure SDs and ANOVA first-order and total variance shares.
#
#' @details
#   Aggregates city-outcome rows rather than raw specification rows, so every city carries
#   equal weight regardless of how many geographic supports its census defines. Uses only
#   dimensionless measures (ratios to sd_paper and variance shares) so concentration and
#   exceedance-hour outcomes can be summarized on a common scale.
# ------------------------------------------------------------------------------------------
specification_cross_city_summary <- function(choice_summary) {
  x <- data.table::as.data.table(choice_summary)
  choice_order <- unique(x$choice)
  metric_order <- unique(x$metric)

  safe_mean <- function(v) if (any(is.finite(v))) mean(v, na.rm = TRUE) else NA_real_
  safe_med  <- function(v) {
    if (any(is.finite(v))) stats::median(v, na.rm = TRUE) else NA_real_
  }
  safe_max  <- function(v) if (any(is.finite(v))) max(v, na.rm = TRUE) else NA_real_

  summarise_block <- function(dt, metric_name) {
    dt[, .(
      metric                      = metric_name,
      n_city_outcomes             = .N,
      mean_oat_range_sd           = safe_mean(oat_range_over_exposure_sd),
      median_oat_range_sd         = safe_med(oat_range_over_exposure_sd),
      mean_cond_median_range_sd   = safe_mean(cond_median_range_over_exposure_sd),
      median_cond_median_range_sd = safe_med(cond_median_range_over_exposure_sd),
      max_cond_median_range_sd    = safe_max(cond_median_range_over_exposure_sd),
      mean_cond_median_sd_sd      = safe_mean(cond_median_sd_over_exposure_sd),
      mean_first_order_share      = safe_mean(first_order_share),
      median_first_order_share    = safe_med(first_order_share),
      mean_total_share            = safe_mean(total_share),
      median_total_share          = safe_med(total_share)
    ), by = choice]
  }

  parts <- c(
    list(summarise_block(x, "all_metrics")),
    lapply(metric_order, function(m) summarise_block(x[metric == m], m)))
  out <- data.table::rbindlist(parts)

  out[, `:=`(m_ord = match(metric, c("all_metrics", metric_order)),
             c_ord = match(choice, choice_order))]
  data.table::setorder(out, m_ord, c_ord)
  out[, `:=`(m_ord = NULL, c_ord = NULL)]
  data.table::setcolorder(out, c("metric", "choice", "n_city_outcomes"))
  out[]
}
