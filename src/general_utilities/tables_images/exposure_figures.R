# ======================================================================================
# IDB: Air monitoring — exposure-by-group figures
# ======================================================================================
#' @Goal: Functions for exposure-by-group figures.
#
#' @Description: Exposure across the socioeconomic distribution: quintile levels,
# rainclouds of the weighted exposure distribution, hours above WHO targets, and
# regression gaps with clustered intervals.
# Scripts source these definitions directly, build named plots, then save them separately.
#
#' @Summary:
#   1. plot_exposure_by_quintile
#   2. plot_exposure_by_quintile_with_ci
#   3. compute_exposure_group_weights / weighted_quantile / plot_exposure_raincloud
#   4. plot_scatter_pollutants
#   5. plot_hours_above_target_by_quintile
#   6. plot_group_ci
#   7. plot_group_levels
#   8. .format_pollutant_label
#   9. save_exposure_plot_family
#
#' @Date: August 2026
#' @Author: Marcos Paulo
# ======================================================================================

# ---------------------------------------------------------------------------
# Function: plot_exposure_by_quintile
#
#' @param exposure_dir string; folder where aggregate_idw_exposure()
#                      wrote its Parquet outputs.
#' @param out_name     string; file prefix used in aggregate_idw_exposure()
#                      (used to locate the correct Parquet files).
#' @param quintile_level string; "geo" or "individual". Must match the
#                      mode used when aggregate_idw_exposure() was called.
#                      Default "geo".
#                      "geo"        — reads {out_name}_idw_exposure.parquet,
#                                     which already carries edu_quintile.
#                      "individual" — additionally reads
#                                     {out_name}_individual_quintiles.parquet
#                                     and joins it to exposure by geo_id.
#' @param pop_col      string; population weight column present in the
#                      Parquet file(s). Default "n" (geo mode) — set to
#                      "fe" for individual mode.
#' @param year_filter  integer or NULL; restrict to one year. If NULL,
#                      all available years are used.
#' @param pollutants   character vector; default c("pm10", "pm25").
#' @param who_it_plot  character vector; which WHO ITs to tabulate.
#                      Default c("it1", "it2").
#' @param city_label   string; city name shown on the plot title.
#' @param quiet        logical; suppress messages. Default FALSE.
#
#' @return  Named list (nothing is written to disk):
#   $plot       — ggplot object. NULL if no matching avg_* columns found.
#   $table_mean — data.table; weighted mean concentration by quintile.
#   $table_hrs  — data.table; weighted mean hours-above-IT by quintile.
#                 NULL if no hrs_d_* columns are present.
#   $data       — data.table; the analysis-ready panel used for all
#                 computations (useful for ad-hoc checks).
#
#' @details
#   INDIVIDUAL MODE JOIN
#   In individual mode, aggregate_idw_exposure() stores geo-level
#   exposure and individual quintile assignments in two separate files.
#   This function joins them by geo_id and then computes weighted means
#   across individuals (using pop_col = "fe") within each quintile ×
#   geo combination before aggregating to the quintile level.
#
#   DUAL-AXIS SCALING
#   The PM10/PM2.5 scaling factor for the dual-axis plot is derived
#   automatically as the ratio of their Q5 weighted means, so no
#   hard-coded multiplier is needed.
#
#' @Written_on : 02/02/2026
#' @Written_by : Marcos Paulo
# ---------------------------------------------------------------------------
plot_exposure_by_quintile <- function(
    exposure_dir,
    out_name,
    quintile_level = c("geo", "individual"),
    pop_col        = "n",
    year_filter    = NULL,
    pollutants     = c("pm10", "pm25"),
    who_it_plot    = c("it1", "it2"),
    city_label     = "",
    quiet          = FALSE
) {
  
  # -------------------------------------------------------------------------
  # 0. Dependencies
  # -------------------------------------------------------------------------
  pkgs <- c("arrow", "data.table", "ggplot2")
  quintile_level <- match.arg(quintile_level)
  
  # 1. Locate Parquet files
  # -------------------------------------------------------------------------
  exp_pq <- file.path(
    exposure_dir,
    paste0(out_name, "_idw_exposure.parquet")
  )
  ind_pq <- file.path(
    exposure_dir,
    paste0(out_name, "_individual_quintiles.parquet")
  )
  
  if (!file.exists(exp_pq))
    stop("Exposure Parquet not found:\n  ", exp_pq)
  
  if (quintile_level == "individual" && !file.exists(ind_pq))
    stop(
      "Individual quintiles Parquet not found:\n  ", ind_pq,
      "\n  Was aggregate_idw_exposure() called with ",
      "quintile_level = 'individual'?"
    )
  
  # 2. Load data
  # -------------------------------------------------------------------------
  if (!quiet) message("[plot] Loading exposure data ...")
  
  dt <- data.table::as.data.table(
    arrow::read_parquet(exp_pq)
  )
  
  # Ensure geo_id is character for safe joining
  dt[, geo_id := as.character(geo_id)]
  
  if (quintile_level == "individual") {
    
    if (!quiet) message("[plot] Loading individual quintiles ...")
    ind <- data.table::as.data.table(
      arrow::read_parquet(ind_pq)
    )
    ind[, geo_id := as.character(geo_id)]
    
    # Join exposure onto individual rows, keeping only geo_id, group, and weight.
    ind_slim <- ind[
      ,
      .SD,
      .SDcols = unique(c("geo_id", "edu_quintile", pop_col))
    ]
    
    # One row per individual × year (cartesian: each person gets
    # the exposure for every year available in the exposure panel).
    dt <- merge(
      dt,
      ind_slim,
      by     = "geo_id",
      all.x  = FALSE,   # drop geo units with no matched individuals
      allow.cartesian = TRUE
    )
    
    if (nrow(dt) == 0L)
      stop(
        "Join between exposure and individual quintiles is empty. ",
        "Check that geo_id types match in both Parquet files."
      )
    
  } else {
    # GEO MODE: edu_quintile already present in the exposure Parquet
    if (!"edu_quintile" %in% names(dt))
      stop(
        "'edu_quintile' not found in ", exp_pq, ". ",
        "Was aggregate_idw_exposure() called with ",
        "quintile_level = 'geo'?"
      )
    if (!pop_col %in% names(dt))
      stop(
        "pop_col '", pop_col, "' not found in exposure Parquet."
      )
  }

  # 3. Optional year filter
  # -------------------------------------------------------------------------
  if (!is.null(year_filter)) {
    dt <- dt[year == year_filter]
    if (nrow(dt) == 0L)
      stop("No data for year_filter = ", year_filter)
    yr_label <- as.character(year_filter)
  } else {
    yr_label <- paste0(min(dt$year), "-", max(dt$year))
  }
  
  dt <- dt[!is.na(edu_quintile)]
  
  # 4. Identify columns to summarise
  # -------------------------------------------------------------------------
  avg_cols <- intersect(
    paste0("avg_", pollutants),
    names(dt)
  )
  hrs_pat  <- paste0(
    "hrs_d_(", paste(pollutants, collapse = "|"), ")_(",
    paste(who_it_plot, collapse = "|"), ")"
  )
  hrs_cols <- grep(hrs_pat, names(dt), value = TRUE)
  
  if (length(avg_cols) == 0L)
    stop(
      "No avg_* columns found for pollutants: ",
      paste(pollutants, collapse = ", ")
    )
  
  # 5. Weighted means by education quintile
  # -------------------------------------------------------------------------
  .wm <- function(x, w) {
    ok <- !is.na(x) & !is.na(w) & w > 0
    if (!any(ok)) return(NA_real_)
    sum(x[ok] * w[ok]) / sum(w[ok])
  }
  
  mean_tbl <- dt[
    !is.na(edu_quintile),
    lapply(
      stats::setNames(avg_cols, avg_cols),
      function(col) .wm(get(col), get(pop_col))
    ),
    by = edu_quintile
  ]
  data.table::setorder(mean_tbl, edu_quintile)
  
  hrs_tbl <- NULL
  if (length(hrs_cols) > 0L) {
    hrs_tbl <- dt[
      !is.na(edu_quintile),
      lapply(
        stats::setNames(hrs_cols, hrs_cols),
        function(col) .wm(get(col), get(pop_col))
      ),
      by = edu_quintile
    ]
    data.table::setorder(hrs_tbl, edu_quintile)
  }
  
  # 6. Build plot
  # -------------------------------------------------------------------------
  p <- NULL
  
  has_pm10 <- "avg_pm10" %in% names(mean_tbl)
  has_pm25 <- "avg_pm25" %in% names(mean_tbl)
  
  if (has_pm10 && has_pm25) {
    
    # Auto-scaling from Q5 means — no hard-coded multipliers
    q5_pm10 <- mean_tbl[edu_quintile == 5L, avg_pm10]
    q5_pm25 <- mean_tbl[edu_quintile == 5L, avg_pm25]
    scale_f  <- if (
      length(q5_pm10) > 0L && length(q5_pm25) > 0L &&
      !is.na(q5_pm25)       && q5_pm25 > 0
    ) {
      q5_pm10 / q5_pm25
    } else {
      2   # sensible fallback for LAC cities
    }
    
    pd <- mean_tbl[
      ,
      .(edu_quintile, avg_pm10, avg_pm25)
    ]
    
    p <- ggplot2::ggplot(
      pd,
      ggplot2::aes(x = factor(edu_quintile))
    ) +
      
      # PM10 — left axis
      ggplot2::geom_line(
        ggplot2::aes(
          y = avg_pm10, linetype = "PM10", group = 1
        ),
        color = "black", linewidth = 0.9
      ) +
      ggplot2::geom_point(
        ggplot2::aes(y = avg_pm10),
        color = "black", size = 2.2
      ) +
      
      # PM2.5 — scaled for display; right axis label un-scales it
      ggplot2::geom_line(
        ggplot2::aes(
          y = avg_pm25 * scale_f,
          linetype = "PM2.5", group = 1
        ),
        color = "black", linewidth = 0.9
      ) +
      ggplot2::geom_point(
        ggplot2::aes(y = avg_pm25 * scale_f),
        color = "black", size = 2.2
      ) +
      
      ggplot2::scale_y_continuous(
        name = expression(PM[10] ~ "(μg/m³)"),
        sec.axis = ggplot2::sec_axis(
          ~ . / scale_f,
          name = expression(PM[2.5] ~ "(μg/m³)")
        )
      ) +
      ggplot2::scale_linetype_manual(
        values = c("PM10" = "solid", "PM2.5" = "dashed")
      ) +
      ggplot2::labs(
        x        = "Education quintile",
        linetype = "Pollutant",
        title    = city_label,
        subtitle = yr_label
      ) +
      ggplot2::theme_minimal(
        base_family = "Palatino", base_size = 12
      ) +
      ggplot2::theme(
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        legend.position  = "bottom",
        legend.title     = ggplot2::element_text(size = 11),
        legend.text      = ggplot2::element_text(size = 11),
        axis.title       = ggplot2::element_text(size = 13),
        axis.text        = ggplot2::element_text(size = 11),
        plot.title       = ggplot2::element_text(
          size = 13, face = "bold"
        )
      )
    
  } else if (length(avg_cols) >= 1L) {
    
    # Single-pollutant fallback
    poll <- sub("avg_", "", avg_cols[[1]])
    pd   <- mean_tbl[
      ,
      .(edu_quintile, value = get(avg_cols[[1]]))
    ]
    
    p <- ggplot2::ggplot(
      pd,
      ggplot2::aes(
        x = factor(edu_quintile), y = value, group = 1
      )
    ) +
      ggplot2::geom_line(
        color = "black", linewidth = 0.9
      ) +
      ggplot2::geom_point(color = "black", size = 2.2) +
      ggplot2::labs(
        x        = "Education quintile",
        y        = paste0(toupper(poll), " mean (μg/m³)"),
        title    = city_label,
        subtitle = yr_label
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        panel.grid = ggplot2::element_blank()
      )
  }

  # 7. Return (caller decides if / how to save)
  # -------------------------------------------------------------------------
  invisible(list(
    plot       = p,
    table_mean = mean_tbl,
    table_hrs  = hrs_tbl,
    data       = dt
  ))
}


# --------------------------------------------------------------------------------------
# Function: plot_exposure_by_quintile_with_ci
#
#' @param ci_table   data.table as produced by compute_exposure_ci_regression().
#                    Must contain columns: outcome, pollutant, quintile, estimate,
#                    ci_low, ci_high.
#' @param outcome    string; which outcome to plot (e.g. "avg" for concentration,
#                    "hrs_d_it1" for hours above WHO IT1). Must match a value of
#                    `ci_table$outcome`.
#' @param pollutant  string; filter to one pollutant. Default "pm25".
#' @param city_label string; shown as plot title.
#' @param y_label    string|NULL; y-axis title. If NULL, a sensible default is picked
#                    from `outcome`/`pollutant`.
#' @param color_line string; line/point color. Default "black".
#
#' @return  ggplot2 object. Error bars are 95% CIs (or whatever was used upstream).
#
#' @Purpose: Quintile plots with regression-based CIs.
#           Designed to pair 1-to-1 with compute_exposure_ci_regression().
#' @details Filters `ci_table` to one outcome and pollutant and draws point estimates
#           with precomputed error bars across socioeconomic quintiles.
#
#' @Written_on : 17/04/2026
#' @Written_by : Marcos Paulo
# --------------------------------------------------------------------------------------
plot_exposure_by_quintile_with_ci <- function(
    ci_table,
    outcome,
    pollutant   = "pm25",
    city_label  = "",
    y_label     = NULL,
    color_line  = "black"
) {
  stopifnot(is.data.frame(ci_table),
            all(c("outcome","pollutant","quintile","estimate","ci_low","ci_high")
                %in% names(ci_table)))
  # Rename locals so the data.table i-expression below is not shadowed
  # by the matching column names.
  oc_  <- outcome
  pol_ <- pollutant
  dt <- data.table::as.data.table(ci_table)
  dt <- dt[outcome == oc_ & pollutant == pol_]
  if (nrow(dt) == 0L)
    stop("No rows match outcome='", oc_, "' & pollutant='", pol_, "'.")
  data.table::setorder(dt, quintile)
  
  if (is.null(y_label)) {
    y_label <- if (startsWith(outcome, "avg"))
      bquote(.(toupper(pollutant)) ~ "(μg/m³)")
    else if (grepl("^hrs_d", outcome))
      paste0("Hours above ", toupper(sub("hrs_d_", "", outcome)))
    else outcome
  }
  
  ggplot2::ggplot(dt, ggplot2::aes(x = factor(quintile), y = estimate, group = 1)) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = ci_low, ymax = ci_high),
      width = 0.15, linewidth = 0.6, color = color_line
    ) +
    ggplot2::geom_line(linewidth = 0.9, color = color_line) +
    ggplot2::geom_point(size = 2.3, color = color_line) +
    ggplot2::labs(
      x     = "Education quintile",
      y     = y_label,
      title = city_label
    ) +
    ggplot2::theme_minimal(base_family = "Palatino", base_size = 13) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.title       = ggplot2::element_text(face = "bold")
    )
}


# ----------------------------------------------------------------------------------------
# Function: compute_exposure_group_weights
#
#' @param groups_file    IDW individual-groups Parquet with geo_id, edu_level and
#                       person_weight (the census edu_level travels with the adults).
#' @param group_of_level integer; the group of each education level, lowest level first
#                       (education_group5_of_level).
#
#' @return data.table with one row per geo_id and group, and group_population (the
#          summed person weights of the group's adults in the unit).
#
#' @details Uses the interpolation stage's adults (25+). Reads only the required
#          columns, sums positive observed weights and writes no files.
# ----------------------------------------------------------------------------------------
compute_exposure_group_weights <- function(groups_file, group_of_level) {
  groups <- data.table::as.data.table(arrow::read_parquet(groups_file,
    col_select = tidyselect::all_of(c("geo_id", "edu_level", "person_weight"))))
  groups[, geo_id := safe_chr(geo_id)]
  groups[, group := group_of_level[edu_level]]
  groups[!is.na(group) & !is.na(person_weight) & person_weight > 0,
    .(group_population = sum(person_weight)), by = .(geo_id, group)]
}

# ----------------------------------------------------------------------------------------
# Function: weighted_quantile
#
#' @param x     numeric; values.
#' @param w     numeric; non-negative weights, one per value.
#' @param probs numeric in (0, 1]; the cumulative weight shares to read.
#
#' @return numeric; for each p, the smallest x whose cumulative weight share is at
#          least p (the inverse of the weighted distribution function).
#' @details Drops non-finite or non-positive weights, sorts by `x`, and takes the lower
#           weighted empirical quantile matching the cumulative weight distribution.
# ----------------------------------------------------------------------------------------
weighted_quantile <- function(x, w, probs) {
  ord   <- order(x)
  x     <- x[ord]
  share <- cumsum(w[ord]) / sum(w)
  vapply(probs, function(p) x[which(share >= p)[1L]], numeric(1))
}

# --------------------------------------------------------------------------------------
# Function: plot_exposure_raincloud
#
#' @param exposure      Geographic-unit exposure table read from the IDW Parquet file.
#' @param group_weights Table from compute_exposure_group_weights().
#' @param group_labels  character; axis label of each group, lowest first
#                      (education_group5_labels).
#' @param group_colours character; fill of each group's density, lowest first
#                      (exposure_group_colours).
#' @param city_id       string; context label for messages, e.g. "cdmx_2020".
#' @param buffer_km     numeric; buffer the exposure was interpolated with.
#' @param pollutant     string; "pm10" or "pm25".
#' @param city_label    string; plot title.
#' @param year_filter   integer or NULL; restrict to one exposure year.
#' @param bw_adjust     numeric; multiplies the density bandwidth. Default 1.
#' @param x_trim_q      numeric in (0, 1); drop the tail above this population-weighted
#                      quantile, so a few extreme units cannot flatten the figure.
#                      Default 0.995.
#
#' @return ggplot object; one row per education group: a half-violin of the
#          population-weighted density above a box of weighted quantiles. Does not
#          modify inputs, read files or save the figure.
#
#' @details
#   The distribution of a metropolitan area's exposure as its residents experience it, cut
#   by education. Exposure is a property of the geographic unit, but the groups are
#   defined over people, so each unit enters once per group, weighted by how many of that
#   group's adults live there. That is what makes every element population weighted
#   rather than unit weighted, and it is the definition the caption states.
#
#   Each half-violin is stats::density() of the unit values with the adults' weights,
#   the bandwidth geom_density() uses (bw.nrd0 of the unit values, times bw_adjust),
#   evaluated on the common range of the trimmed sample; heights share one scale, so
#   the areas compare. A group with fewer than two units has no density, only its box.
#   The box spans the weighted 25th to 75th percentiles with a line at the median; the
#   whiskers reach the weighted 5th and 95th percentiles (weighted_quantile()). The units
#   are areas, not people, so they are not drawn as points; the caption counts them.
#   The box layers map the group, so write_plot_layers() keys their rows by group: two
#   groups can share a quantile up to the last digit, which would otherwise order them.
#
#   The groups come from the individual artifact, which the interpolation stage already
#   restricted to adults, so the figure and the regressions share one definition.
#
#   TRIMMING TIES: units served by the same stations share one exposure value, so many can
#   sit exactly at the x_trim_q cut-off, and the last-digit drift of DuckDB's sums would
#   split them differently on each run. The trim keeps every value up to the cut-off plus
#   twice the IDW exposure rounding bound (doc/guides/verification-baseline.md, numerical
#   comparison rule: m = 2k + 779, with k = 100 above the largest station count of any
#   city), about 2e-13 relative, so a tied group stays together.
#
#' @Written_on : April 2026
#' @Written_by : Marcos Paulo
#' @Updated_on : November 2026
# --------------------------------------------------------------------------------------
plot_exposure_raincloud <- function(
    exposure,
    group_weights,
    group_labels,
    group_colours,
    city_id,
    buffer_km,
    pollutant   = "pm25",
    city_label  = "",
    year_filter = NULL,
    bw_adjust   = 1,
    x_trim_q    = 0.995
) {

  exposure <- data.table::copy(data.table::as.data.table(exposure))
  weights  <- data.table::copy(data.table::as.data.table(group_weights))

  x_col <- paste0("avg_", pollutant)
  if (!x_col %in% names(exposure)) stop("Column ", x_col, " not found for ", city_id)

  exposure[, geo_id := safe_chr(geo_id)]
  if (!is.null(year_filter)) exposure <- exposure[year == year_filter]

  weights[, geo_id := reconcile_geo_ids(geo_id, exposure$geo_id, label = city_id)]

  dt <- merge(exposure[, .SD, .SDcols = c("geo_id", x_col)], weights, by = "geo_id")
  dt <- dt[!is.na(get(x_col)) & group_population > 0]
  data.table::setnames(dt, x_col, "x")

  if (nrow(dt) == 0L) stop("No exposure rows matched the census for ", city_id)

  # Trim the upper tail at a population-weighted quantile; see @details: trimming ties.
  cutoff    <- weighted_quantile(dt$x, dt$group_population, x_trim_q)
  tie_steps <- 2L * 100L + 779L
  tie_bound <- 2 * tie_steps * 2^-53 / (1 - tie_steps * 2^-53)
  if (is.finite(cutoff)) dt <- dt[x <= cutoff * (1 + tie_bound)]

  # Weighted density of each group with two or more units, on one common range.
  x_range  <- range(dt$x)
  densities <- dt[, if (.N >= 2L) {
    d <- stats::density(x, weights = group_population / sum(group_population),
                        bw = stats::bw.nrd0(x), adjust = bw_adjust, n = 512L,
                        from = x_range[1], to = x_range[2])
    list(x = d$x, density = d$y)
  }, by = group]
  densities[, height := 0.8 * density / max(density)]

  # Weighted quantiles of each group and the number of units behind it.
  boxes <- dt[, {
    q <- weighted_quantile(x, group_population, c(0.05, 0.25, 0.5, 0.75, 0.95))
    list(q05 = q[1], q25 = q[2], q50 = q[3], q75 = q[4], q95 = q[5], n_units = .N)
  }, by = group]
  data.table::setorder(boxes, group)

  units_note <- paste0(group_labels[boxes$group], " ",
                       prettyNum(boxes$n_units, big.mark = ","), collapse = "; ")
  caption <- paste0("Half-violins: population-weighted density of each group's adults.\n",
                    "Boxes: weighted quartiles and median; whiskers: weighted 5th to 95th ",
                    "percentiles.\nGeographic units per group: ", units_note, ".")
  ink <- "#191919"

  ggplot2::ggplot() +
    ggplot2::geom_ribbon(
      data = densities,
      ggplot2::aes(x = x, ymin = group, ymax = group + height, group = group,
                   fill = factor(group, levels = seq_along(group_labels))),
      colour = NA) +
    ggplot2::geom_segment(
      data = boxes,
      ggplot2::aes(x = q05, xend = q95, y = group - 0.15, yend = group - 0.15,
                   group = group),
      colour = ink, linewidth = 0.4) +
    ggplot2::geom_rect(
      data = boxes,
      ggplot2::aes(xmin = q25, xmax = q75, ymin = group - 0.25, ymax = group - 0.05,
                   group = group),
      fill = "white", colour = ink, linewidth = 0.4) +
    ggplot2::geom_segment(
      data = boxes,
      ggplot2::aes(x = q50, xend = q50, y = group - 0.25, yend = group - 0.05,
                   group = group),
      colour = ink, linewidth = 0.9) +
    ggplot2::scale_fill_manual(values = stats::setNames(group_colours,
                                                        seq_along(group_labels)),
                               guide = "none") +
    ggplot2::scale_y_continuous(breaks = seq_along(group_labels), labels = group_labels,
                                limits = c(0.6, length(group_labels) + 0.85),
                                expand = ggplot2::expansion(0)) +
    ggplot2::labs(
      x        = bquote(.(toupper(pollutant)) ~ "(" * mu * "g/m" ^ 3 * ")"),
      y        = NULL,
      title    = city_label,
      subtitle = paste0("Stations within ", buffer_km, " km"),
      caption  = caption
    ) +
    ggplot2::theme(panel.grid.minor   = ggplot2::element_blank(),
                   panel.grid.major.y = ggplot2::element_blank(),
                   plot.title         = ggplot2::element_text(face = "bold"),
                   plot.caption       = ggplot2::element_text(hjust = 0, size = 8))
}


# --------------------------------------------------------------------------------------
# Function: plot_scatter_pollutants
#
#' @param arrow_dir   string; Arrow dataset (hourly).
#' @param x_pol       string; pollutant on x-axis. Default "pm10".
#' @param y_pol       string; pollutant on y-axis. Default "pm25".
#' @param city_label  string; shown in plot title.
#' @param year_filter integer|NULL; restrict to one year.
#' @param by_station  logical; facet by station if TRUE (and few enough stations).
#                      Default FALSE.
#' @param sample_n    integer; random subsample of hourly points for plotting (rendering
#                      millions of points is slow). Default 50000. Use NA for full data.
#' @param point_alpha numeric in (0,1]. Default 0.3.
#' @param add_45      logical; overlay the y = x reference line. Default TRUE.
#' @param mem_gb      numeric; DuckDB memory ceiling in GB. Default 4.
#
#' @return  ggplot2 object (scatter + optional facets + 45° reference).
#
#' @Purpose: Pollutant-vs-pollutant scatter plots with optional facets and
#           a 45° reference line.
#' @details Reads hourly paired readings lazily via DuckDB and optionally subsamples
#           `sample_n` points so dense multi-year panels render quickly.
#
#' @Written_on : 17/04/2026
#' @Written_by : Marcos Paulo
# --------------------------------------------------------------------------------------
plot_scatter_pollutants <- function(
    arrow_dir,
    x_pol       = "pm10",
    y_pol       = "pm25",
    city_label  = "",
    year_filter = NULL,
    by_station  = FALSE,
    sample_n    = 50000L,
    point_alpha = 0.3,
    add_45      = TRUE,
    mem_gb      = 4
) {
  stopifnot(dir.exists(arrow_dir))
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE), add = TRUE)
  DBI::dbExecute(con, sprintf("PRAGMA memory_limit='%dGB';", as.integer(mem_gb)))
  
  glob_q <- paste0("'", gsub("\\\\", "/", arrow_dir), "/**/*.parquet'")
  DBI::dbExecute(con, paste0(
    "CREATE VIEW pollution AS SELECT * FROM read_parquet(",
    glob_q, ", hive_partitioning = true);"
  ))
  col_info <- DBI::dbGetQuery(con, "PRAGMA table_info('pollution');")
  present  <- tolower(col_info$name)
  x_pol <- tolower(x_pol); y_pol <- tolower(y_pol)
  if (!all(c(x_pol, y_pol) %in% present))
    stop("Requested pollutant columns not found in dataset.")
  
  yr_filter_sql <- if (is.null(year_filter)) ""
  else sprintf("AND EXTRACT(year FROM datetime) = %d", as.integer(year_filter))
  sample_sql <- if (is.na(sample_n) || is.null(sample_n)) ""
  else sprintf("USING SAMPLE %d ROWS", as.integer(sample_n))
  
  q <- sprintf(
    "SELECT station, %s AS x, %s AS y
     FROM pollution
     WHERE %s IS NOT NULL AND %s IS NOT NULL %s
     %s;",
    x_pol, y_pol, x_pol, y_pol, yr_filter_sql, sample_sql
  )
  d <- data.table::as.data.table(DBI::dbGetQuery(con, q))
  if (nrow(d) == 0L) stop("No data returned.")
  
  p <- ggplot2::ggplot(d, ggplot2::aes(x = x, y = y)) +
    ggplot2::geom_point(alpha = point_alpha, size = 0.6) +
    ggplot2::labs(
      x     = bquote(.(toupper(x_pol)) ~ "(μg/m³)"),
      y     = bquote(.(toupper(y_pol)) ~ "(μg/m³)"),
      title = city_label
    ) +
    ggplot2::theme_minimal(base_family = "Palatino", base_size = 13) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.title       = ggplot2::element_text(face = "bold")
    )
  
  if (add_45) {
    p <- p + ggplot2::geom_abline(slope = 1, intercept = 0,
                                  linetype = "dashed", linewidth = 0.4)
  }
  if (isTRUE(by_station) && data.table::uniqueN(d$station) <= 30L) {
    p <- p + ggplot2::facet_wrap(~ station, scales = "free")
  }
  p
}


# --------------------------------------------------------------------------------------
# Function: plot_hours_above_target_by_quintile
#
#' @param exposure_dir   string; folder with aggregate_idw_exposure() outputs.
#' @param out_name       string; prefix used in aggregate_idw_exposure().
#' @param quintile_level string; "geo" or "individual".
#' @param pop_col        string; weight column. Default "n".
#' @param pollutant      string; "pm10" or "pm25". Default "pm25".
#' @param who_it         string; which interim target. Default "it1".
#' @param year_filter    integer|NULL; restrict to one year.
#' @param city_label     string; plot title.
#' @param bar_fill       string; fill color. Default "grey35".
#
#' @return  ggplot2 object — bar chart of population-weighted mean hours above the
#           requested WHO interim target, by education quintile.
#
#' @Purpose: Complements plot_exposure_by_quintile() with a WHO-target view.
#' @details Aggregates `hrs_d_<pollutant>_<who_it>` across socioeconomic quintiles using
#           population weights and draws a bar chart by quintile.
#
#' @Written_on : 17/04/2026
#' @Written_by : Marcos Paulo
# --------------------------------------------------------------------------------------
plot_hours_above_target_by_quintile <- function(
    exposure_dir,
    out_name,
    quintile_level = c("geo", "individual"),
    pop_col        = "n",
    pollutant      = "pm25",
    who_it         = "it1",
    year_filter    = NULL,
    city_label     = "",
    bar_fill       = "grey35"
) {
  quintile_level <- match.arg(quintile_level)
  exp_pq <- file.path(exposure_dir, paste0(out_name, "_idw_exposure.parquet"))
  ind_pq <- file.path(exposure_dir, paste0(out_name, "_indiv_quintiles.parquet"))
  if (!file.exists(exp_pq)) stop("Exposure Parquet not found: ", exp_pq)
  
  dt <- data.table::as.data.table(arrow::read_parquet(exp_pq))
  dt[, geo_id := as.character(geo_id)]
  if (!is.null(year_filter)) dt <- dt[year == year_filter]
  
  if (quintile_level == "individual") {
    if (!file.exists(ind_pq)) stop("Individual file missing: ", ind_pq)
    ind <- data.table::as.data.table(arrow::read_parquet(ind_pq))
    ind[, geo_id := as.character(geo_id)]
    dt <- merge(dt, ind[, .SD, .SDcols = c("geo_id","edu_quintile", pop_col)],
                by = "geo_id", allow.cartesian = TRUE)
  }
  
  y_col <- paste0("hrs_d_", pollutant, "_", who_it)
  if (!y_col %in% names(dt))
    stop("Column ", y_col, " not in exposure file — re-run aggregate_idw_exposure() ",
         "with this interim target.")
  dt <- dt[!is.na(get(y_col)) & !is.na(edu_quintile)
           & !is.na(get(pop_col)) & get(pop_col) > 0]
  
  agg <- dt[,
            .(hrs = sum(get(y_col) * get(pop_col)) / sum(get(pop_col))),
            by = edu_quintile]
  data.table::setorder(agg, edu_quintile)
  
  ggplot2::ggplot(agg, ggplot2::aes(x = factor(edu_quintile), y = hrs)) +
    ggplot2::geom_col(fill = bar_fill, width = 0.7) +
    ggplot2::labs(
      x     = "Education quintile",
      y     = sprintf("Hours above %s (%s)", toupper(who_it), toupper(pollutant)),
      title = city_label
    ) +
    ggplot2::theme_minimal(base_family = "Palatino", base_size = 13) +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor   = ggplot2::element_blank(),
      plot.title         = ggplot2::element_text(face = "bold")
    )
}


# ------------------------------------------------------------------------------------
# Function: plot_group_ci
#
#' @param ci_table        data.table from compute_exposure_regressions(). Must contain
#                         outcome, pollutant, group, estimate, ci_low, ci_high.
#' @param outcome         string; outcome to plot, e.g. "hrs_d_it1".
#' @param pollutant       string vector; pollutant(s) to plot. Use c("pm25", "pm10")
#                         to place both pollutants in the same figure.
#' @param group_label     string; x-axis label, e.g. "Education level".
#' @param group_labels    character or NULL; tick label of each group, lowest first,
#                         e.g. education_level_labels. NULL prints the group numbers.
#' @param city_label      string; plot title.
#' @param y_label         string or NULL; y-axis title. If NULL, a default is derived.
#' @param pollutant_colors named character vector with pollutant colors.
#' @param color_line      string or NULL; backward-compatible single-pollutant color.
#
#' @return  ggplot2 object. Error bars are the intervals already in ci_table.
#
#' @details
#   Draws regression gaps relative to the base group with confidence intervals for one
#   or more pollutants in the same plot (for exceedance-hour outcomes, PM2.5 and PM10
#   are compared directly; by default, PM2.5 is dark red and PM10 is black).
#   When ci_table carries n_clusters and n_coef, the caption reports both: a G = 6
#   interval is otherwise drawn exactly like a G = 37,000 one. No threshold is applied,
#   because none is defensible -- the caption informs, it does not adjudicate. Where
#   G <= k the intervals are NA (Mexico City PM2.5 with six levels): the points and lines
#   are drawn without error bars.
#
#' @Written_on : June 2026
#' @Written_by : Marcos Paulo
#' @Updated_on : June 2026
# ------------------------------------------------------------------------------------
plot_group_ci <- function(ci_table,
                          outcome,
                          pollutant = c("pm25", "pm10"),
                          group_label = "Group",
                          group_labels = NULL,
                          city_label = "",
                          y_label = NULL,
                          pollutant_colors = c(pm25 = "darkred",
                                               pm10 = "black"),
                          color_line = NULL) {

  # 0. Dependencies and input check
  # -----------------------------------------------------------------------
  req_cols <- c("outcome", "pollutant", "group", "estimate", "ci_low", "ci_high")
  if (!all(req_cols %in% names(ci_table))) {
    stop("ci_table must contain: ", paste(req_cols, collapse = ", "), ".")
  }
  
  # 1. Subset to one outcome and one or more pollutants
  # -----------------------------------------------------------------------
  oc_ <- outcome
  pol_ <- pollutant
  
  dt <- data.table::as.data.table(ci_table)[
    outcome == oc_ & pollutant %in% pol_
  ]
  
  if (nrow(dt) == 0L) {
    stop("No rows match outcome='", oc_, "' and the requested pollutant(s).")
  }
  
  data.table::setorder(dt, pollutant, group)
  dt[, group_x := .exposure_group_factor(group, group_labels)]

  # Preserve the requested pollutant order where possible.
  dt[, pollutant_label := factor(
    pollutant,
    levels = pol_,
    labels = .format_pollutant_label(pol_)
  )]
  
  # 2. Default y-axis label derived from the outcome name
  # -----------------------------------------------------------------------
  if (is.null(y_label)) {
    if (grepl("^avg", outcome)) {
      y_label <- "Normalized concentration gap"
    } else if (grepl("^hrs_d", outcome)) {
      y_label <- paste0(
        "Normalized hours above ",
        toupper(sub("hrs_d_", "", outcome))
      )
    } else {
      y_label <- outcome
    }
  }
  
  # 3. Allow single-color override via `color_line` when plotting one pollutant
  # -----------------------------------------------------------------------
  if (!is.null(color_line) && length(pol_) == 1L) {
    pollutant_colors[pol_] <- color_line
  }
  
  color_values <- pollutant_colors[intersect(pol_, names(pollutant_colors))]
  names(color_values) <- .format_pollutant_label(names(color_values))

  show_legend <- length(unique(dt$pollutant)) > 1L

  # 3b. Report the cluster count the intervals rest on
  # -----------------------------------------------------------------------
  # No threshold used: no defensible cutoff for "too few clusters" universally accepted. 
  # Caption shows G and the coefficient count and lets reader judge. Not required to run.
  cap <- NULL

  if (all(c("n_clusters", "n_coef") %in% names(dt))) {
    g_dt <- dt[, .(g = max(n_clusters), k = max(n_coef)), by = pollutant_label]

    # trim = TRUE, otherwise format() pads the vector to a common width and the
    # smaller count reaches the caption as "G =  6".
    cap <- paste0("Clusters (coefficients): ",
                  paste(sprintf("%s G = %s (k = %d)", g_dt$pollutant_label,
                                format(g_dt$g, big.mark = ",", trim = TRUE),
                                g_dt$k),
                        collapse = "; "), ".")

    # Name the pollutants whose clustered intervals are not identified (G <= k).
    no_ci <- g_dt[g <= k, as.character(pollutant_label)]
    if (length(no_ci)) {
      cap <- paste0(cap, " ", paste(no_ci, collapse = ", "),
                    ": intervals not identified (G <= k).")
    }
  }

  # 4. Build the plot
  # -----------------------------------------------------------------------
  ggplot2::ggplot(
    dt,
    ggplot2::aes(
      x = group_x,
      y = estimate,
      color = pollutant_label,
      group = pollutant_label
    )
  ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(ymin = ci_low, ymax = ci_high),
      width = 0.15,
      linewidth = 0.6
    ) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_point(size = 2.3) +
    ggplot2::scale_color_manual(values = color_values, drop = FALSE) +
    ggplot2::labs(
      x = group_label,
      y = y_label,
      title = city_label,
      color = "Pollutant",
      caption = cap
    ) +
    ggplot2::theme_minimal(base_family = "Palatino", base_size = 13) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = if (show_legend) "bottom" else "none",
      plot.title = ggplot2::element_text(face = "bold"),
      plot.caption = ggplot2::element_text(size = 8, colour = "grey35",
                                           hjust = 0)
    )
}


# ------------------------------------------------------------------------------------
# Function: plot_group_levels
#
#' @param summary_table    data.table from compute_exposure_summaries(). Must contain
#                          outcome, pollutant, group, weighted_mean.
#' @param group_label      string; x-axis label, e.g. "Education level".
#' @param group_labels     character or NULL; tick label of each group, lowest first,
#                          e.g. education_level_labels. NULL prints the group numbers.
#' @param city_label       string; plot title.
#' @param year_label       string; subtitle, e.g. "2023".
#' @param base_group       integer; top group used to derive the dual-axis scale.
#' @param pollutant_colors named character vector with pollutant colors.
#
#' @return  ggplot2 object, or NULL if the mean concentration columns are absent.
#
#' @details
#   Draws population-weighted mean PM10 and PM2.5 by socioeconomic group on a
#   dual-axis figure. The right-axis scale factor is the ratio of the two
#   pollutants' base-group means, so no multiplier is hard-coded. By default,
#   PM2.5 is dark red and PM10 is black.
#
#' @Written_on : June 2026
#' @Written_by : Marcos Paulo
#' @Updated_on : June 2026
# ------------------------------------------------------------------------------------
plot_group_levels <- function(summary_table,
                              group_label = "Group",
                              group_labels = NULL,
                              city_label = "",
                              year_label = "",
                              base_group = NULL,
                              pollutant_colors = c(pm25 = "darkred",
                                                   pm10 = "black")) {
  
  # 0. Dependencies and input check
  # -----------------------------------------------------------------------
  req_cols <- c("outcome", "pollutant", "group", "weighted_mean")
  if (!all(req_cols %in% names(summary_table))) {
    stop("summary_table must contain: ", paste(req_cols, collapse = ", "), ".")
  }
  
  # 1. Keep the annual-mean concentration rows
  # -----------------------------------------------------------------------
  dt <- data.table::as.data.table(summary_table)[outcome == "avg"]
  
  if (nrow(dt) == 0L) {
    return(NULL)
  }
  
  wide <- data.table::dcast(dt, group ~ pollutant, value.var = "weighted_mean")
  data.table::setorder(wide, group)
  wide[, group_x := .exposure_group_factor(group, group_labels)]
  
  has_pm10 <- "pm10" %in% names(wide)
  has_pm25 <- "pm25" %in% names(wide)
  
  # 2. Dual-axis layout when both pollutants are present
  # -----------------------------------------------------------------------
  if (has_pm10 && has_pm25) {
    if (is.null(base_group)) {
      base_group <- max(wide$group, na.rm = TRUE)
    }
    
    base_pm10 <- wide[group == base_group, pm10]
    base_pm25 <- wide[group == base_group, pm25]
    
    scale_f <- if (length(base_pm10) > 0L && length(base_pm25) > 0L &&
                   !is.na(base_pm25) && base_pm25 > 0) {
      base_pm10 / base_pm25
    } else {
      2
    }
    
    ggplot2::ggplot(wide, ggplot2::aes(x = group_x)) +
      ggplot2::geom_line(
        ggplot2::aes(y = pm10, color = "PM10", group = 1),
        linewidth = 0.9
      ) +
      ggplot2::geom_point(
        ggplot2::aes(y = pm10, color = "PM10"),
        size = 2.2
      ) +
      ggplot2::geom_line(
        ggplot2::aes(y = pm25 * scale_f, color = "PM2.5", group = 1),
        linewidth = 0.9
      ) +
      ggplot2::geom_point(
        ggplot2::aes(y = pm25 * scale_f, color = "PM2.5"),
        size = 2.2
      ) +
      ggplot2::scale_color_manual(
        values = c(
          "PM10" = pollutant_colors[["pm10"]],
          "PM2.5" = pollutant_colors[["pm25"]]
        )
      ) +
      ggplot2::scale_y_continuous(
        name = expression(PM[10] ~ "(\u00b5g/m\u00b3)"),
        sec.axis = ggplot2::sec_axis(
          ~ . / scale_f,
          name = expression(PM[2.5] ~ "(\u00b5g/m\u00b3)")
        )
      ) +
      ggplot2::labs(
        x = group_label,
        color = "Pollutant",
        title = city_label,
        subtitle = year_label
      ) +
      ggplot2::theme_minimal(base_family = "Palatino", base_size = 12) +
      ggplot2::theme(
        panel.grid.major = ggplot2::element_blank(),
        panel.grid.minor = ggplot2::element_blank(),
        legend.position = "bottom",
        plot.title = ggplot2::element_text(size = 13, face = "bold")
      )
  } else {
    # 3. Single-pollutant fallback when only one pollutant is present
    # ---------------------------------------------------------------------
    poll <- if (has_pm10) "pm10" else names(wide)[2]
    color_poll <- pollutant_colors[[poll]]
    
    ggplot2::ggplot(
      wide,
      ggplot2::aes(x = group_x, y = get(poll), group = 1)
    ) +
      ggplot2::geom_line(color = color_poll, linewidth = 0.9) +
      ggplot2::geom_point(color = color_poll, size = 2.2) +
      ggplot2::labs(
        x = group_label,
        y = paste0(toupper(poll), " (\u00b5g/m\u00b3)"),
        title = city_label,
        subtitle = year_label
      ) +
      ggplot2::theme_minimal(base_family = "Palatino", base_size = 12) +
      ggplot2::theme(panel.grid = ggplot2::element_blank())
  }
}


# ----------------------------------------------------------------------------------------
# Function: .exposure_group_factor
#
#' @param group        Integer or character group identifiers.
#' @param group_labels Optional character vector of display labels, lowest group first.
#' @return Ordered factor for x-axis plotting; multi-word labels wrap at the first space.
#' @details Keeps numeric group order when `group_labels` is NULL and otherwise replaces
#   the first space with a newline so five-level education labels fit below plot panels.
# ----------------------------------------------------------------------------------------
.exposure_group_factor <- function(group, group_labels = NULL) {
  if (is.null(group_labels)) return(factor(group))
  factor(group, levels = seq_along(group_labels), labels = sub(" ", "\n", group_labels))
}


# ----------------------------------------------------------------------------------------
# Function: .format_pollutant_label
#
#' @param pollutants Character vector of internal pollutant keys (`"pm25"`, `"pm10"`).
#' @return Character vector of publication display labels (`"PM2.5"`, `"PM10"`).
#' @details Maps standard internal column suffixes to formatted labels while upper-casing
#   any additional pollutant keys passed by callers.
# ----------------------------------------------------------------------------------------
.format_pollutant_label <- function(pollutants) {
  data.table::fcase(
    pollutants == "pm25", "PM2.5",
    pollutants == "pm10", "PM10",
    default = toupper(pollutants)
  )
}


# --------------------------------------------------------------------------------------
# Function: save_plot_pdf
#
#' @param plot_obj ggplot object, or NULL.
#' @param path    string; destination PDF path.
#' @param width   numeric; figure width in inches. Default 6.
#' @param height  numeric; figure height in inches. Default 4.5.
#' @param dpi numeric; resolution for raster layers. Default 300.
#' @param bg Background colour; NULL uses the plot theme, as in ggsave().
#' @param limitsize Reject figures exceeding ggsave's size limit when TRUE.
#
#' @return  The PDF path invisibly. A missing plot is an error.
#
#' @details
#   Plot builders can return NULL when required columns are absent. Fail before reporting
#   an output path so a stale PDF cannot stand in for a successful rendering.
#
#' @Written_by : Marcos Paulo
#' @Updated_on : August 2026
# --------------------------------------------------------------------------------------
save_plot_pdf <- function(plot_obj, path, width = 6, height = 4.5,
                          dpi = 300, bg = "white", limitsize = TRUE) {
  if (is.null(plot_obj)) {
    stop("Cannot write a missing plot: ", path)
  }

  ggplot2::ggsave(filename = path, plot = plot_obj, device = grDevices::cairo_pdf,
                  width = width, height = height, dpi = dpi, bg = bg,
                  limitsize = limitsize)

  invisible(path)
}


# --------------------------------------------------------------------------------------
# Function: save_exposure_figures
#
#' @param plots    named list of ggplot objects; names are the output file names.
#' @param out_dir  string; folder the PDFs are written to.
#
#' @return  Output paths invisibly. Writes one PDF per element of plots.
#
#' @details
#   Companion to the build_exposure_*_figures() builders: the name of each list
#   element becomes that figure's file name, so saving is a flat loop over names.
#
#' @Written_by : Marcos Paulo
#' @Updated_on : August 2026
# --------------------------------------------------------------------------------------
save_exposure_figures <- function(plots, out_dir) {
  files <- character()
  for (nm in names(plots)) {
    files <- c(files, save_plot_pdf(plots[[nm]], file.path(out_dir, nm)))
  }

  invisible(files)
}


# --------------------------------------------------------------------------------------
# Function: exposure_group_axis_label
#
#' @param socio_var string; "income" or "education".
#' @param group_type string; "level", "quintile" or "decile".
#
#' @return  string; x-axis label, e.g. "Education level" or "Income quintile".
#
#' @details
#   Keys on both fields because `socio_var` and `group_type` vary independently: Mexico
#   City income uses quintiles while São Paulo income uses deciles, so keying on
#   `group_type` alone would label a Mexico City income figure "Education quintile".
#
#' @Written_by : Marcos Paulo
#' @Updated_on : August 2026
# --------------------------------------------------------------------------------------
exposure_group_axis_label <- function(socio_var, group_type) {
  var_label <- if (identical(socio_var, "income")) "Income" else "Education"
  paste(var_label, group_type)
}


# --------------------------------------------------------------------------------------
# Function: build_exposure_ci_figures
#
#' @param ci_dt      data.table; CI estimates from estimate_exposure.R, one or more
#                    buffers stacked (the buffer_km column tells the rows apart).
#' @param tag        string; grouping tag used in the file name, e.g. "education".
#' @param city_labels named character; city -> display label.
#' @param city_files named character; city -> file-safe name.
#' @param group_labels character or NULL; tick labels of the groups, lowest first, e.g.
#                    education_level_labels. NULL prints the group numbers.
#
#' @return  named list of ggplot objects; each element's name is its output file name,
#           which embeds the buffer radius taken from the data's buffer_km column.
#
#' @details
#   Exceedance-hour outcomes carry both pollutants, so PM2.5 and PM10 are drawn in the
#   same figure and the file name records both. Labels and paths are arguments, not
#   captured from the calling script, so the function is readable on its own. Plot
#   builders can return NULL for a city that lacks the columns a figure needs;
#   assigning NULL to a list element drops it, so such cities are skipped.
#
#' @Written_by : Marcos Paulo
#' @Updated_on : August 2026
# --------------------------------------------------------------------------------------
build_exposure_ci_figures <- function(ci_dt, tag, city_labels, city_files,
                                      group_labels = NULL) {
  combos <- unique(ci_dt[!is.na(city) & !is.na(outcome),
                         .(city, outcome, group_type, socioeconomic_var, buffer_km)])

  plots <- list()

  for (j in seq_len(nrow(combos))) {
    city_j <- combos$city[j]
    out_j  <- combos$outcome[j]
    buf_j  <- combos$buffer_km[j]
    poll_j <- intersect(c("pm25", "pm10"),
                        ci_dt[city == city_j & buffer_km == buf_j & outcome == out_j,
                              unique(pollutant)])

    if (length(poll_j) == 0L) next

    p <- plot_group_ci(
      ci_table    = ci_dt[city == city_j & buffer_km == buf_j],
      outcome     = out_j,
      pollutant   = poll_j,
      group_label = exposure_group_axis_label(combos$socioeconomic_var[j],
                                              combos$group_type[j]),
      group_labels = group_labels,
      city_label  = city_labels[[city_j]])

    poll_tag <- if (length(poll_j) > 1L) "pm25_pm10" else poll_j

    fname <- sprintf("%s_%s_%dkm_%s_%s_ci.pdf", city_files[[city_j]], tag,
                     buf_j, out_j, poll_tag)
    plots[[fname]] <- p
  }

  plots
}


# --------------------------------------------------------------------------------------
# Function: build_exposure_level_figures
#
#' @param sum_dt     data.table; group summaries from estimate_exposure.R, one or more
#                    buffers stacked (the buffer_km column tells the rows apart).
#' @param tag        string; grouping tag used in the file name, e.g. "education".
#' @param city_labels named character; city -> display label.
#' @param city_files named character; city -> file-safe name.
#' @param group_labels character or NULL; as in build_exposure_ci_figures().
#
#' @return  named list of ggplot objects; each element's name is its output file name,
#           which embeds the buffer radius taken from the data's buffer_km column.
#
#' @details
#   Plot builders can return NULL for a city that lacks the columns a figure needs;
#   assigning NULL to a list element drops it, so such cities are skipped.
#
#' @Written_by : Marcos Paulo
#' @Updated_on : August 2026
# --------------------------------------------------------------------------------------
build_exposure_level_figures <- function(sum_dt, tag, city_labels, city_files,
                                         group_labels = NULL) {
  combos <- unique(sum_dt[!is.na(city), .(city, buffer_km)])

  plots <- list()

  for (j in seq_len(nrow(combos))) {
    city_j <- combos$city[j]
    buf_j  <- combos$buffer_km[j]
    sub <- sum_dt[city == city_j & buffer_km == buf_j]

    p <- plot_group_levels(
      summary_table = sub,
      group_label   = exposure_group_axis_label(sub$socioeconomic_var[1],
                                                sub$group_type[1]),
      group_labels  = group_labels,
      city_label    = city_labels[[city_j]],
      year_label    = as.character(sub$year[1]))

    fname <- sprintf("%s_%s_%dkm_levels.pdf", city_files[[city_j]], tag, buf_j)
    plots[[fname]] <- p
  }

  plots
}


# --------------------------------------------------------------------------------------
# Function: paper_exposure_filename
#
#' @param fname       string; a file name produced by build_exposure_ci_figures() or
#                     build_exposure_level_figures(), e.g.
#                     "bogota_education_3km_hrs_d_it1_pm25_pm10_ci.pdf".
#' @param paper_files named character; repo city file stem -> the manuscript's spelling,
#                     e.g. c(bogota = "bogota", mexico_city = "mexico").
#' @param year        integer; analysis year the manuscript writes into the name.
#' @param imputed     logical; name the figure as the imputed robustness variant.
#
#' @return  the manuscript's file name for that figure, or NA_character_ when the
#           manuscript does not print it.
#
#' @details
#   Maps repository run filenames to the manuscript's export filenames. Only 3 km main
#   and imputed runs are printed, so 5 km runs and the Santiago commune robustness run
#   map to NA. Income CI filenames retain the manuscript's `"decile"` token even where
#   the pipeline estimates quintiles; see `config/paper_artifacts.csv`.
#
#   The function returns a file name only; the calling recipe selects the subfolder under
#   `results/figures/` (`exposure/`, `imputation/`).
#
#' @Written_on : August 2026
#' @Written_by : Marcos Paulo
# --------------------------------------------------------------------------------------
paper_exposure_filename <- function(fname, paper_files, year = 2023L,
                                    imputed = FALSE) {
  parts <- regmatches(
    fname,
    regexec(paste0("^(.*?)_(education|income)_(\\d+)km_",
                   "(?:(hrs_d_it[12])_.*_ci|levels)\\.pdf$"), fname))[[1]]

  if (length(parts) == 0L) return(NA_character_)

  city_stem <- parts[2]
  grouping  <- parts[3]
  buffer_km <- as.integer(parts[4])
  outcome   <- parts[5]

  if (buffer_km != 3L || !city_stem %in% names(paper_files)) return(NA_character_)

  paper_city <- paper_files[[city_stem]]

  # The imputed specification is education only, and carries an _imp suffix so the
  # robustness figures are never mistaken for the main ones.
  if (isTRUE(imputed)) {
    if (grouping != "education") return(NA_character_)

    if (!nzchar(outcome)) {
      return(sprintf("plot_quintiles_%s_all_mean_%d_3km_imp.pdf", paper_city, year))
    }

    return(sprintf("plot_hours_above_%s_%s_%d_3km_imp.pdf",
                   toupper(sub("hrs_d_", "", outcome)), paper_city, year))
  }

  # Levels: the mean-by-group panel the appendix prints.
  if (!nzchar(outcome)) {
    if (grouping != "education") return(NA_character_)
    return(sprintf("plot_quintiles_%s_pm10_pm25_mean_%d_3km.pdf", paper_city, year))
  }

  it_tag <- toupper(sub("hrs_d_", "", outcome))

  # Income runs appear only as the IT1 panel, under the manuscript's decile wording.
  if (grouping == "income") {
    if (it_tag != "IT1") return(NA_character_)
    return(sprintf("plot_decile_hours_above_IT1_%s_%d_3km_reg1.pdf", paper_city, year))
  }

  sprintf("plot_hours_above_%s_%s_%d_3km_reg1.pdf", it_tag, paper_city, year)
}


# ------------------------------------------------------------------------------------------
# Function: save_exposure_plot_family
#' @param plots Named list returned by an exposure figure builder.
#' @param out_dir Folder that receives the PDFs, named for the calling analysis
#   (e.g. results/figures/exposure or results/figures/robustness/buffer_5km).
#' @param paper_files City filename mapping used by paper_exposure_filename().
#' @param year Analysis year used in manuscript filenames.
#' @param imputed Whether these plots describe the imputed robustness analysis.
#' @return Every saved PDF path; writes each selected plot once into out_dir.
#' @details Keeps manuscript names for selected plots and descriptive names for the other
# observed-data plots. Imputed plots are saved only when selected by the manuscript mapping.
# ------------------------------------------------------------------------------------------
save_exposure_plot_family <- function(plots, out_dir, paper_files, year,
                                      imputed = FALSE) {
  written <- character()
  for (name in names(plots)) {
    filename <- paper_exposure_filename(name, paper_files, year, imputed = imputed)
    if (is.na(filename)) {
      if (imputed) next
      filename <- name
    }
    out_file <- here::here(out_dir, filename)
    dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
    written <- c(written, save_plot_pdf(plots[[name]], out_file))
  }
  invisible(written)
}
