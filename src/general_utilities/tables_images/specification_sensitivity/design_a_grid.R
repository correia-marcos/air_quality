# ==========================================================================================
# IDB: Air monitoring — figures of the Design A buffer x exponent grid
# ==========================================================================================
#' @Goal: Plot the Design A grid tables built by estimate_design_a_grid.R.
#' @Description: Each function takes a saved-table shape and returns a ggplot object; the
#   calling script saves it. Categorical colours follow one fixed order (blue, orange,
#   aqua, yellow, magenta, green), and every series also has its own point shape or line
#   type, so identity never depends on colour alone. Panels have free scales because
#   units differ by outcome.
#' @Summary:
#   1. design_a_panel_labels
#   2. plot_design_a_gap_by_buffer
#   3. plot_design_a_samples
#   4. plot_design_a_decomposition
#   5. plot_design_a_decomposition_levels
#   6. plot_variance_shares
#   7. plot_support_variance
#' @Date: October 2026
#' @Author: Marcos Paulo
# ==========================================================================================

design_a_colours <- c("#2a78d6", "#eb6834", "#1baf7a",
                      "#eda100", "#e87ba4", "#008300")

# ------------------------------------------------------------------------------------------
# Function: design_a_panel_labels
#
#' @param x           data.table with city_id and outcome.
#' @param city_labels named character; city names for the panel titles.
#
#' @return  x with panel ("<City>: annual mean | hours >= IT1 | hours >= IT2") ordered by
#   city, then outcome. Labelling only; values are unchanged.
#
#' @details Builds an ordered factor `panel` combining city display labels with outcome
#   titles so faceted Design A plots align in consistent city-by-outcome order.
# ------------------------------------------------------------------------------------------
design_a_panel_labels <- function(x, city_labels) {
  x <- data.table::copy(x)
  metrics <- c("annual mean", "hours >= IT1", "hours >= IT2")
  metric <- data.table::fcase(grepl("^avg", x$outcome), metrics[1],
                              grepl("it1$", x$outcome), metrics[2],
                              grepl("it2$", x$outcome), metrics[3])
  panels <- as.vector(t(outer(city_labels, metrics, paste, sep = ": ")))
  x[, panel := factor(paste0(city_labels[city_id], ": ", metric), levels = panels)]
  x[]
}

# ------------------------------------------------------------------------------------------
# Function: plot_design_a_gap_by_buffer
#
#' @param x         data.table: panel, buffer_km, gap and the series column.
#' @param series    string; column that identifies the lines (e.g. exponent or support).
#' @param title     plot title.
#' @param gap_label headline contrast on the y axis, e.g. "Q1 - Q5".
#' @param legend    legend title.
#' @param caption   caption text.
#
#' @return  ggplot: Design A gap against the IDW buffer, one line per series, one panel
#   per city and outcome.
#
#' @details Facets by city-outcome `panel` with free y-scales and draws one curve per
#   value of `series` across the Design A IDW buffer distances (1–20 km).
# ------------------------------------------------------------------------------------------
plot_design_a_gap_by_buffer <- function(x, series, title, gap_label = "Q1 - Q5",
                                        legend = NULL, caption = NULL) {
  ggplot2::ggplot(x, ggplot2::aes(buffer_km, gap, colour = .data[[series]],
                                  shape = .data[[series]], group = .data[[series]])) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey70", linewidth = .3) +
    ggplot2::geom_vline(xintercept = 3, colour = "grey80", linewidth = .3,
                        linetype = "dashed") +
    ggplot2::geom_line(linewidth = .5, na.rm = TRUE) +
    ggplot2::geom_point(size = 1.6, na.rm = TRUE) +
    ggplot2::facet_wrap(ggplot2::vars(panel), scales = "free_y", ncol = 3) +
    ggplot2::scale_colour_manual(values = design_a_colours, name = legend) +
    ggplot2::scale_shape_manual(values = c(16, 17, 15, 18, 4, 8), name = legend) +
    ggplot2::scale_x_continuous(breaks = c(1, 3, 5, 10, 15, 20)) +
    ggplot2::labs(title = title, x = "IDW buffer (km)",
                  y = paste(gap_label, "(outcome units)"), caption = caption) +
    ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(size = 8),
      plot.caption = ggplot2::element_text(hjust = 0, size = 7))
}

# ------------------------------------------------------------------------------------------
# Function: plot_design_a_samples
#
#' @param x     long data.table: city, pollutant, buffer_km, measure (ordered) and value.
#' @param title plot title.
#
#' @return  ggplot: sample and station-weight descriptors against the buffer, one row of
#   panels per measure and one column per city; colour and line type give the pollutant.
#
#' @details Draws a `measure ~ city` facet grid showing how covered sample share and
#   effective station count vary with buffer radius across PM10 and PM2.5.
# ------------------------------------------------------------------------------------------
plot_design_a_samples <- function(x, title) {
  ggplot2::ggplot(x, ggplot2::aes(buffer_km, value, colour = pollutant,
                                  linetype = pollutant, group = pollutant)) +
    ggplot2::geom_vline(xintercept = 3, colour = "grey80", linewidth = .3,
                        linetype = "dashed") +
    ggplot2::geom_line(linewidth = .5, na.rm = TRUE) +
    ggplot2::geom_point(size = 1.2, na.rm = TRUE) +
    ggplot2::facet_grid(ggplot2::vars(measure), ggplot2::vars(city), scales = "free_y",
                        switch = "y") +
    ggplot2::scale_colour_manual(values = design_a_colours[1:2], name = NULL) +
    ggplot2::scale_linetype_manual(values = c("solid", "dashed"), name = NULL) +
    ggplot2::scale_x_continuous(breaks = c(1, 3, 5, 10, 15, 20)) +
    ggplot2::labs(title = title, x = "IDW buffer (km)", y = NULL,
      caption = paste("Shares and means weight education-reporting adults in the",
                      "Design A sample. The sample does not depend on the exponent;",
                      "station weights are shown for exponent 1.")) +
    ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank(),
      strip.placement = "outside", strip.text = ggplot2::element_text(size = 7),
      plot.caption = ggplot2::element_text(hjust = 0, size = 7))
}

# ------------------------------------------------------------------------------------------
# Function: plot_design_a_decomposition
#
#' @param x         long data.table: panel, buffer_km, component (ordered), value.
#' @param title     plot title.
#' @param gap_label headline contrast, e.g. "Q1 - Q5".
#
#' @return  ggplot: change in the gap from the reference (3 km, exponent 1) against the
#   buffer, split into the exposure change on fixed people and the sample change.
#
#' @details
#   The total is the sum of the two parts (design_a_decomposition()). Components use a
#   fixed colour and line type each; the total is the solid dark line.
# ------------------------------------------------------------------------------------------
plot_design_a_decomposition <- function(x, title, gap_label = "Q1 - Q5") {
  ggplot2::ggplot(x, ggplot2::aes(buffer_km, value, colour = component,
                                  linetype = component, group = component)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey70", linewidth = .3) +
    ggplot2::geom_line(linewidth = .5, na.rm = TRUE) +
    ggplot2::geom_point(size = 1.2, na.rm = TRUE) +
    ggplot2::facet_wrap(ggplot2::vars(panel), scales = "free_y", ncol = 3) +
    ggplot2::scale_colour_manual(values = c("grey15", design_a_colours[1:2]), name = NULL) +
    ggplot2::scale_linetype_manual(values = c("solid", "dashed", "dotdash"), name = NULL) +
    ggplot2::scale_x_continuous(breaks = c(1, 3, 5, 10, 15, 20)) +
    ggplot2::labs(title = title, x = "IDW buffer (km)",
      y = paste("Change in", gap_label, "from 3 km (outcome units)"),
      caption = paste("Finest support, exponent 1. Exposure change: both exposures on",
        "the adults covered by both buffers. Sample change: adults added (b > 3) or",
        "removed (b < 3), measured with the larger buffer's exposure (or the reference's).",
        "\nThe two parts add to the total exactly.")) +
    ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(size = 8),
      plot.caption = ggplot2::element_text(hjust = 0, size = 7))
}

# ------------------------------------------------------------------------------------------
# Function: plot_design_a_decomposition_levels
#
#' @param x                  long data.table: panel, buffer_km, component (ordered factor,
#   with the observed own-sample gap first, then exposure change and sample change anchored
#   at the baseline level) and value.
#' @param title              plot title.
#' @param gap_label          headline contrast on the y axis.
#' @param baseline_buffer_km numeric; buffer highlighted as the paper baseline (default 3).
#' @param caption            optional caption text; NULL uses a default explanation.
#
#' @return  ggplot: actual gap levels against the IDW buffer showing the observed gap
#   alongside the exposure-change (same people) and sample-change series anchored at the
#   highlighted paper baseline.
#
#' @details
#   Unnormalized twin of plot_design_a_decomposition(): adds each decomposition component
#   to the paper baseline level (3 km, exponent 1) rather than subtracting the baseline to
#   zero. For b >= 3 km, the exposure-change curve equals the actual gap of the fixed 3 km
#   residents; for b < 3 km, the sample-change curve equals the 3 km exposure gap on the
#   b-km residents. On each side, the complementary curve equals baseline + component so
#   deviations from the highlighted 3 km dot add to the observed change exactly.
# ------------------------------------------------------------------------------------------
plot_design_a_decomposition_levels <- function(x, title,
                                               gap_label = "Below bachelor's - Bachelor's+",
                                               baseline_buffer_km = 3, caption = NULL) {
  obs_level   <- if (is.factor(x$component)) {
    levels(x$component)[1]
  } else {
    unique(x$component)[1]
  }
  baseline_pt <- x[component == obs_level & buffer_km == baseline_buffer_km]

  if (is.null(caption)) {
    caption <- paste0(
      "Finest support, exponent 1; gap levels anchored at the ", baseline_buffer_km,
      " km baseline (red dot and dotted guide).\n",
      "For b >= ", baseline_buffer_km,
      " km, exposure change is the actual gap of fixed ", baseline_buffer_km,
      " km residents; for b < ", baseline_buffer_km,
      " km, sample change is the ", baseline_buffer_km,
      " km exposure gap on b-km residents.\n",
      "The complementary curve on each side equals baseline + component, so deviations ",
      "from the ", baseline_buffer_km, " km dot add to the observed change exactly.")
  }

  ggplot2::ggplot(x, ggplot2::aes(buffer_km, value, colour = component,
                                  linetype = component, shape = component,
                                  group = component)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey70", linewidth = .3) +
    ggplot2::geom_hline(data = baseline_pt, mapping = ggplot2::aes(yintercept = value),
                        inherit.aes = FALSE, colour = "#c0392b", alpha = .35,
                        linewidth = .4, linetype = "dotted") +
    ggplot2::geom_vline(xintercept = baseline_buffer_km, colour = "grey80",
                        linewidth = .3, linetype = "dashed") +
    ggplot2::geom_line(linewidth = .5, na.rm = TRUE) +
    ggplot2::geom_point(size = 1.3, na.rm = TRUE) +
    ggplot2::geom_point(data = baseline_pt, mapping = ggplot2::aes(buffer_km, value),
                        inherit.aes = FALSE, shape = 21, size = 2.3, stroke = .7,
                        fill = "#c0392b", colour = "grey15", show.legend = FALSE,
                        na.rm = TRUE) +
    ggplot2::facet_wrap(ggplot2::vars(panel), scales = "free_y", ncol = 3) +
    ggplot2::scale_colour_manual(values = c("grey15", design_a_colours[1:2]), name = NULL) +
    ggplot2::scale_linetype_manual(values = c("solid", "dashed", "dotdash"), name = NULL) +
    ggplot2::scale_shape_manual(values = c(16, 17, 15), name = NULL) +
    ggplot2::scale_x_continuous(breaks = c(1, 3, 5, 10, 15, 20)) +
    ggplot2::labs(title = title, x = "IDW buffer (km)",
                  y = paste(gap_label, "(outcome units)"), caption = caption) +
    ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(size = 8),
      plot.caption = ggplot2::element_text(hjust = 0, size = 7))
}

# ------------------------------------------------------------------------------------------
# Function: plot_variance_shares
#
#' @param x     data.table: city, outcome_label (ordered), choice (ordered), share_type
#    ("First-order" or "Total"), share.
#' @param title plot title.
#
#' @return  ggplot: share of the variance of the gap attributable to each choice, by
#   outcome; first-order shares filled, total shares (with interactions) as outlines.
#
#' @details Plots Sobol-style first-order (filled bars) and total-effect (outlined bars)
#   variance shares from the complete Design A specification grid, faceted by city.
# ------------------------------------------------------------------------------------------
plot_variance_shares <- function(x, title) {
  ggplot2::ggplot(x, ggplot2::aes(outcome_label, share, fill = choice)) +
    ggplot2::geom_col(data = x[share_type == "Total"], ggplot2::aes(group = choice),
                      position = ggplot2::position_dodge(width = .8), width = .75,
                      fill = NA, colour = "grey35", linewidth = .3) +
    ggplot2::geom_col(data = x[share_type == "First-order"],
                      position = ggplot2::position_dodge(width = .8), width = .75,
                      colour = "white", linewidth = .25) +
    ggplot2::facet_wrap(ggplot2::vars(city), ncol = 1) +
    ggplot2::scale_fill_manual(values = design_a_colours[1:4], name = NULL) +
    ggplot2::scale_y_continuous(limits = c(0, 1), labels = function(v) paste0(100 * v, "%"),
                                expand = ggplot2::expansion(mult = c(0, .02))) +
    ggplot2::labs(title = title, x = NULL, y = "Share of the variance of the gap",
      caption = paste("Filled bars: first-order (main-effect) share of each choice.",
        "Outlines: total share, adding every interaction that involves the choice.",
        "\nExact decomposition of the complete Design A grid; each chosen value weighs",
        "equally, so shares describe this grid of choices.")) +
    ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(size = 7, angle = 25, hjust = 1),
      plot.caption = ggplot2::element_text(hjust = 0, size = 7))
}

# ------------------------------------------------------------------------------------------
# Function: plot_support_variance
#
#' @param x       data.table: city, metric, variance_lost (share of the fine-exposure
#    variance a coarser support averages away) and change_sd (gap at the support minus
#    the finest gap, in standard deviations of fine exposure), one row per coarser support
#    and specification.
#' @param title   plot title.
#' @param caption caption text.
#
#' @return  ggplot: change of the gap against the variance lost, one panel per metric,
#   cities by colour and point shape.
#
#' @details
#   Design A keeps people and groups fixed, so a support changes the gap only through the
#   exposure variation it averages away within units. The plot shows how far the gap
#   moves for each amount of variance lost; it draws no threshold.
# ------------------------------------------------------------------------------------------
plot_support_variance <- function(x, title, caption = NULL) {
  ggplot2::ggplot(x, ggplot2::aes(variance_lost, change_sd, colour = city, shape = city)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey70", linewidth = .3) +
    ggplot2::geom_point(size = 1.3, alpha = .6, na.rm = TRUE) +
    ggplot2::facet_wrap(ggplot2::vars(metric), ncol = 3) +
    ggplot2::scale_colour_manual(values = design_a_colours, name = NULL) +
    ggplot2::scale_shape_manual(values = c(16, 17, 15), name = NULL) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(100 * v, "%")) +
    ggplot2::labs(title = title, x = "Share of fine-exposure variance lost at the support",
                  y = "Gap at the support minus finest gap (SD)", caption = caption) +
    ggplot2::theme(legend.position = "top", panel.grid.minor = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(size = 8),
      plot.caption = ggplot2::element_text(hjust = 0, size = 7))
}
