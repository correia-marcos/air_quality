# ========================================================================================
# IDB: Air monitoring — LaTeX tables for specification-sensitivity descriptives
# ========================================================================================
#' @Goal: Render the specification-sensitivity descriptive tables as bare LaTeX tabulars.
#' @Description: Each function formats one descriptive summary table computed by
#   specification_panel.R into a character vector of booktabs LaTeX lines. Calling
#   scripts inspect the formatted objects and write them with write_latex_table().
#' @Summary:
#   1. latex_specification_overall
#   2. latex_specification_by_choice
#   3. latex_specification_cross_city
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ----------------------------------------------------------------------------------------
# Function: latex_specification_overall
#
#' @param overall_dt     data.table; output of specification_overall_summary().
#' @param city_labels    named character; city_id -> display label, in panel order.
#' @param outcome_labels named character; outcome -> display label, in row order.
#
#' @return  character vector; bare booktabs LaTeX tabular, ready for write_latex_table().
#
#' @details
#   Prints one panel per city and one row per outcome in native outcome units (two
#   decimals for annual means, one for exceedance hours), together with the range scaled
#   by baseline exposure SD and the share of specifications keeping the baseline sign.
# ----------------------------------------------------------------------------------------
latex_specification_overall <- function(overall_dt, city_labels, outcome_labels) {
  dt  <- data.table::as.data.table(overall_dt)
  fmt <- function(v, d) ifelse(is.finite(v), formatC(v, format = "f", digits = d), "--")
  lbl <- function(s) gsub(">=", "$\\geq$", latex_escape(s), fixed = TRUE)

  header <- c(
    "\\begin{tabular}{lrrrrrrrrrr}",
    "    \\toprule",
    "    \\toprule",
    paste("    Outcome & N & Base & Mean & SD & Median & Min & Max &",
          "Range & Range/SD & Same sign (\\%) \\\\"),
    "    \\midrule")

  body   <- character(0)
  cities <- intersect(names(city_labels), unique(dt$city_id))
  for (i in seq_along(cities)) {
    city_i <- cities[i]
    sub    <- dt[city_id == city_i]
    body   <- c(body,
                sprintf("    \\multicolumn{11}{l}{\\textbf{Panel %s. %s}} \\\\",
                        LETTERS[i], latex_escape(city_labels[[city_i]])),
                "    \\midrule")
    ocs <- intersect(names(outcome_labels), unique(sub$outcome))
    for (oc in ocs) {
      r <- sub[outcome == oc][1L]
      d <- if (grepl("^avg", oc)) 2L else 1L
      row_cells <- c(
        lbl(outcome_labels[[oc]]),
        sprintf("%d", as.integer(r$n_specs)),
        fmt(r$baseline_gap, d), fmt(r$mean_gap, d), fmt(r$sd_gap, d),
        fmt(r$median_gap, d), fmt(r$min_gap, d), fmt(r$max_gap, d),
        fmt(r$range_gap, d), fmt(r$range_over_exposure_sd, 2L),
        fmt(100 * r$share_same_sign, 1L))
      body <- c(body, paste0("    ", paste(row_cells, collapse = " & "), " \\\\"))
    }
    if (i < length(cities)) body <- c(body, "    \\midrule")
  }

  c(header, body, "    \\bottomrule", "    \\bottomrule", "\\end{tabular}")
}

# ----------------------------------------------------------------------------------------
# Function: latex_specification_by_choice
#
#' @param choice_dt      data.table; output of specification_choice_summary().
#' @param city_labels    named character; city_id -> display label, in panel order.
#' @param outcome_labels named character; outcome -> display label, in row order.
#' @param choice_labels  named character; choice -> display label, in row order.
#
#' @return  character vector; bare booktabs LaTeX tabular, ready for write_latex_table().
#
#' @details
#   Shows how much each analytical choice moves the gap within each city and outcome:
#   one-at-a-time range around the paper baseline, conditional median/max range and
#   median SD holding the other choices fixed, the conditional median range in baseline
#   exposure SDs, and the exact ANOVA first-order and total variance shares.
# ----------------------------------------------------------------------------------------
latex_specification_by_choice <- function(choice_dt, city_labels, outcome_labels,
                                          choice_labels) {
  dt  <- data.table::as.data.table(choice_dt)
  fmt <- function(v, d) ifelse(is.finite(v), formatC(v, format = "f", digits = d), "--")
  lbl <- function(s) gsub(">=", "$\\geq$", latex_escape(s), fixed = TRUE)

  header <- c(
    "\\begin{tabular}{llrrrrrrr}",
    "    \\toprule",
    "    \\toprule",
    paste("    Outcome & Choice & OAT range & Med. range & Max range &",
          "Med. SD & Range/SD & 1st-ord. (\\%) & Total (\\%) \\\\"),
    "    \\midrule")

  body   <- character(0)
  cities <- intersect(names(city_labels), unique(dt$city_id))
  for (i in seq_along(cities)) {
    city_i <- cities[i]
    sub    <- dt[city_id == city_i]
    body   <- c(body,
                sprintf("    \\multicolumn{9}{l}{\\textbf{Panel %s. %s}} \\\\",
                        LETTERS[i], latex_escape(city_labels[[city_i]])),
                "    \\midrule")
    ocs <- intersect(names(outcome_labels), unique(sub$outcome))
    for (j in seq_along(ocs)) {
      oc  <- ocs[j]
      d   <- if (grepl("^avg", oc)) 2L else 1L
      chs <- intersect(names(choice_labels), sub[outcome == oc, unique(choice)])
      for (k in seq_along(chs)) {
        r <- sub[outcome == oc & choice == chs[k]][1L]
        oc_cell <- if (k == 1L) lbl(outcome_labels[[oc]]) else ""
        row_cells <- c(
          oc_cell,
          latex_escape(choice_labels[[chs[k]]]),
          fmt(r$oat_range, d), fmt(r$cond_median_range, d), fmt(r$cond_max_range, d),
          fmt(r$cond_median_sd, d), fmt(r$cond_median_range_over_exposure_sd, 2L),
          fmt(100 * r$first_order_share, 1L), fmt(100 * r$total_share, 1L))
        body <- c(body, paste0("    ", paste(row_cells, collapse = " & "), " \\\\"))
      }
      if (j < length(ocs)) body <- c(body, "    \\addlinespace")
    }
    if (i < length(cities)) body <- c(body, "    \\midrule")
  }

  c(header, body, "    \\bottomrule", "    \\bottomrule", "\\end{tabular}")
}

# ----------------------------------------------------------------------------------------
# Function: latex_specification_cross_city
#
#' @param cross_city_dt data.table; output of specification_cross_city_summary().
#' @param metric_labels named character; metric -> panel heading, in panel order.
#' @param choice_labels named character; choice -> display label, in row order.
#
#' @return  character vector; bare booktabs LaTeX tabular, ready for write_latex_table().
#
#' @details
#   Renders the equal-weighted cross-city summary on dimensionless scales (baseline
#   exposure SDs and variance shares), with one panel for all outcomes combined and one
#   panel per metric family (annual mean, hours >= IT1, hours >= IT2).
# ----------------------------------------------------------------------------------------
latex_specification_cross_city <- function(cross_city_dt, metric_labels, choice_labels) {
  dt  <- data.table::as.data.table(cross_city_dt)
  fmt <- function(v, d) ifelse(is.finite(v), formatC(v, format = "f", digits = d), "--")
  lbl <- function(s) gsub(">=", "$\\geq$", latex_escape(s), fixed = TRUE)

  header <- c(
    "\\begin{tabular}{lrrrrrr}",
    "    \\toprule",
    "    \\toprule",
    paste("    Choice & OAT med. & Cond. med. & Cond. mean & Max city &",
          "1st-ord. & Total \\\\"),
    "    & (SD) & range (SD) & range (SD) & range (SD) & mean (\\%) & mean (\\%) \\\\",
    "    \\midrule")

  body    <- character(0)
  metrics <- intersect(names(metric_labels), unique(dt$metric))
  for (i in seq_along(metrics)) {
    m   <- metrics[i]
    sub <- dt[metric == m]
    n_m <- sub$n_city_outcomes[1L]
    panel_head <- sprintf("    \\multicolumn{7}{l}{\\textbf{Panel %s. %s (%d)}} \\\\",
                          LETTERS[i], lbl(metric_labels[[m]]), as.integer(n_m))
    body <- c(body, panel_head, "    \\midrule")
    chs <- intersect(names(choice_labels), unique(sub$choice))
    for (ch in chs) {
      r <- sub[choice == ch][1L]
      row_cells <- c(
        latex_escape(choice_labels[[ch]]),
        fmt(r$median_oat_range_sd, 2L),
        fmt(r$median_cond_median_range_sd, 2L),
        fmt(r$mean_cond_median_range_sd, 2L),
        fmt(r$max_cond_median_range_sd, 2L),
        fmt(100 * r$mean_first_order_share, 1L),
        fmt(100 * r$mean_total_share, 1L))
      body <- c(body, paste0("    ", paste(row_cells, collapse = " & "), " \\\\"))
    }
    if (i < length(metrics)) body <- c(body, "    \\midrule")
  }

  c(header, body, "    \\bottomrule", "    \\bottomrule", "\\end{tabular}")
}
