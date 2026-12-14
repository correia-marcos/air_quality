# ======================================================================================
# IDB: Air monitoring — station-level monitoring figures
# ======================================================================================
#' @Goal: Functions for the station-level monitoring figures.
#
#' @Description: How far each census unit sits from its nearest station, and how a
#   station's pollution relates to the socioeconomic profile of the units around it.
#   Sourced directly by figure scripts; functions return plots before optional saving.
#
#' @Summary:
#   1. make_station_acronyms
#   2. rescale_station_education
#   3. get_active_station_ids
#   4. build_station_distance_trend_data
#   5. plot_station_distance_trend
#   6. plot_dual_pollutant_station_scatter
#   7. save_station_distance_figures
#   8. save_station_education_figures
#   9. safe_read_parquet
#  10. plot_station_scatter
#
#' @Date: August 2026
#' @Author: Marcos Paulo
# ======================================================================================

# --------------------------------------------------------------------------------------
# Function: make_station_acronyms
#
#' @param station_ids character vector; normalized station identifiers.
#
#' @return  character vector with unique three-letter acronyms.
#
#' @details Derives deterministic three-letter station labels for scatter plots, appending
#   a numeric disambiguator whenever two station names share the same three-letter prefix.
# --------------------------------------------------------------------------------------
make_station_acronyms <- function(station_ids) {
  
  # Clean station names to letters and spaces only.
  clean <- toupper(gsub("[^A-Z ]", " ", normalize_station(station_ids)))
  clean <- trimws(gsub("\\s+", " ", clean))
  
  # Build a base acronym from initials.
  pieces <- strsplit(clean, " ")
  
  base <- vapply(pieces, function(z) {
    z <- z[nzchar(z)]
    
    if (length(z) >= 3L) {
      return(substr(paste0(substr(z[1:3], 1L, 1L), collapse = ""), 1L, 3L))
    }
    
    if (length(z) == 2L) {
      return(substr(paste0(substr(z[1], 1L, 2L), substr(z[2], 1L, 1L)), 1L, 3L))
    }
    
    if (length(z) == 1L) {
      return(substr(paste0(z[1], "XXX"), 1L, 3L))
    }
    
    "STA"
  }, character(1))
  
  # Make duplicated acronyms unique while keeping labels short.
  out <- base
  dup_base <- duplicated(out) | duplicated(out, fromLast = TRUE)
  
  if (any(dup_base)) {
    dup_groups <- split(seq_along(out)[dup_base], out[dup_base])
    
    for (idx in dup_groups) {
      for (j in seq_along(idx)) {
        out[idx[j]] <- paste0(substr(out[idx[j]], 1L, 2L), j)
      }
    }
  }
  
  out
}


# --------------------------------------------------------------------------------------
# Function: rescale_station_education
#
#' @param station_dt data.table; station-level socioeconomic exposure data.
#' @param city_label string; city name used in messages.
#' @param x_col      string; education column to check and possibly rescale.
#
#' @return  data.table with the same columns, after a plausible-scale correction.
#
#' @details Checks whether `x_col` is stored on a 0–1 proportion scale or inflated factor
#   and normalizes it to years/percentages where needed, logging any applied rescaling.
# --------------------------------------------------------------------------------------
rescale_station_education <- function(
    station_dt,
    city_label,
    x_col = "education_mean"
) {
  
  # Work on a copy so the caller's object is not modified by reference.
  dt <- data.table::copy(data.table::as.data.table(station_dt))
  
  if (!x_col %in% names(dt)) {
    return(dt)
  }
  
  # Correct likely scale errors such as Sao Paulo values stored x1000.
  max_x <- max(as.numeric(dt[[x_col]]), na.rm = TRUE)
  
  if (is.finite(max_x) && max_x > 100) {
    message(
      "[station plots] Rescaling ", x_col,
      " by 1000 for ", city_label,
      " because values exceed plausible years of schooling."
    )
    
    dt[, (x_col) := as.numeric(get(x_col)) / 1000]
  }
  
  dt[]
}


# --------------------------------------------------------------------------------------
# Function: get_active_station_ids
#
#' @param station_dt data.table; station-socioeconomic processed data.
#' @param pollutant string; "pm10" or "pm25".
#
#' @return  character vector with active station IDs for the pollutant.
#
#' @details Returns unique normalized station identifiers that report non-missing values
#   for the requested pollutant in `station_dt`.
# --------------------------------------------------------------------------------------
get_active_station_ids <- function(station_dt, pollutant = c("pm10", "pm25")) {
  
  # Match requested pollutant.
  pollutant <- match.arg(pollutant)
  
  # Define observation-count column.
  obs_col <- paste0("n_obs_", pollutant)
  
  if (!obs_col %in% names(station_dt)) {
    stop("Column not found in station data: ", obs_col)
  }
  
  # Keep stations with at least one valid observation.
  out <- station_dt[
    !is.na(get(obs_col)) & get(obs_col) > 0,
    normalize_station(station_id)
  ]
  
  unique(out)
}


# --------------------------------------------------------------------------------------
# Function: build_station_distance_trend_data
#
#' @param dist_pq     string; geo-to-station distance matrix Parquet.
#' @param census_dt   data.table; collapsed census data by geographic unit.
#' @param active_ids  character vector; active station IDs for one pollutant.
#' @param radius_km   numeric; radius used to count nearby stations.
#
#' @return  data.table with geographic-unit trend inputs.
#
#' @details Joins census education means to the distance matrix filtered to `active_ids`
#   and computes each geographic unit's nearest active-station distance and count within
#   `radius_km`.
# --------------------------------------------------------------------------------------
build_station_distance_trend_data <- function(
    dist_pq,
    census_dt,
    active_ids,
    radius_km = 3
) {
  
  # Read distance matrix and standardize names.
  dist_dt <- safe_read_parquet(dist_pq)
  
  # Validate distance matrix schema.
  req_cols <- c("geo_id", "station_id", "distance_km")
  missing_cols <- setdiff(req_cols, names(dist_dt))
  
  if (length(missing_cols) > 0L) {
    stop("Distance matrix missing: ", paste(missing_cols, collapse = ", "))
  }
  
  # Normalize join keys.
  dist_dt[, geo_id := as.character(geo_id)]
  dist_dt[, station_id := normalize_station(station_id)]
  
  # Filter to stations that reported the pollutant in 2023.
  dist_dt <- dist_dt[station_id %in% active_ids]
  
  if (nrow(dist_dt) == 0L) {
    stop("No active stations from station data matched the distance matrix.")
  }
  
  # Compute distance to nearest station and count stations within radius.
  coverage_dt <- dist_dt[
    ,
    .(
      distance_nearest_km = min(distance_km, na.rm = TRUE),
      n_stations_radius = sum(distance_km <= radius_km, na.rm = TRUE)
    ),
    by = geo_id
  ]
  
  # Prepare census data.
  census_use <- data.table::copy(census_dt)
  census_use[, geo_id := as.character(geo_id)]

  # Keep only the education variable needed for ranking.
  census_use <- census_use[, .(geo_id, education_mean)]
  
  # Merge coverage measures with census education.
  out <- merge(coverage_dt, census_use, by = "geo_id", all.x = TRUE)
  
  # Keep units with valid education and valid nearest-distance information.
  out <- out[
    !is.na(education_mean) & !is.na(distance_nearest_km)
  ]
  
  # Rank geographic units from lowest to highest education.
  data.table::setorder(out, education_mean)
  out[, education_rank := seq_len(.N)]
  out[, education_percentile := education_rank / .N]
  
  out[]
}


# --------------------------------------------------------------------------------------
# Function: plot_station_distance_trend
#
#' @param dt                    data.table; station-distance trend inputs.
#' @param city_label            string; city label.
#' @param pollutant             string; pollutant label.
#' @param radius_km             numeric; radius used for nearby-station count.
#' @param out_file              string or NULL; save only when a path is supplied.
#' @param distance_color        string; color for nearest-station distance.
#' @param station_count_color   string; color for number of nearby stations.
#' @param font_family           string; base font family.
#' @param adaptive_y_axis       logical; zoom y-axis to fitted curves. Default TRUE.
#
#' @return ggplot object; writes a file only when out_file is supplied.
#
#' @details Draws a dual-axis LOESS trend of nearest-station distance and nearby station
#   count within `radius_km` against geographic-unit education, optionally writing a PDF.
# --------------------------------------------------------------------------------------
plot_station_distance_trend <- function(
    dt,
    city_label,
    pollutant,
    radius_km,
    out_file = NULL,
    distance_color      = "darkblue",
    station_count_color = "darkred",
    font_family         = "Palatino",
    adaptive_y_axis     = TRUE,
    width               = 8.5,
    height              = 5.8,
    dpi                 = 300
) {
  
  # Keep a local plotting copy.
  plot_dt <- data.table::copy(dt)
  
  # Define rescaling so distance can be displayed on the secondary axis.
  max_count <- max(plot_dt$n_stations_radius, na.rm = TRUE)
  max_dist <- max(plot_dt$distance_nearest_km, na.rm = TRUE)
  
  scale_fac <- ifelse(max_dist > 0, max_count / max_dist, 1)
  
  if (!is.finite(scale_fac) || scale_fac <= 0) {
    scale_fac <- 1
  }
  
  plot_dt[, distance_scaled := distance_nearest_km * scale_fac]
  
  # Use fitted values to define an informative y-axis range when requested.
  y_limits <- NULL
  
  if (isTRUE(adaptive_y_axis) && nrow(plot_dt) >= 4L) {
    fit_count <- stats::lm(
      n_stations_radius ~ stats::poly(education_percentile, 3),
      data = plot_dt
    )
    
    fit_dist <- stats::lm(
      distance_scaled ~ stats::poly(education_percentile, 3),
      data = plot_dt
    )
    
    pred_x <- data.frame(education_percentile = seq(0, 1, length.out = 200))
    pred_count <- stats::predict(fit_count, newdata = pred_x)
    pred_dist <- stats::predict(fit_dist, newdata = pred_x)
    
    y_values <- c(
      pred_count,
      pred_dist
    )
    
    y_limits <- range(y_values[is.finite(y_values)], na.rm = TRUE)
    y_pad <- diff(y_limits) * 0.052
    
    if (is.finite(y_pad) && y_pad > 0) {
      y_limits <- c(y_limits[1] - y_pad, y_limits[2] + y_pad)
    }
  }
  
  # Build plot with cubic polynomial trends.
  p <- ggplot2::ggplot(plot_dt, ggplot2::aes(x = education_percentile)) +
    ggplot2::geom_smooth(
      ggplot2::aes(y = n_stations_radius, color = "Stations within radius"),
      formula = y ~ poly(x, 3),
      method = "lm",
      se = FALSE,
      linewidth = 0.9
    ) +
    ggplot2::geom_smooth(
      ggplot2::aes(y = distance_scaled, color = "Nearest-station distance"),
      formula = y ~ poly(x, 3),
      method = "lm",
      se = FALSE,
      linewidth = 0.9
    ) +
    ggplot2::scale_color_manual(
      values = c(
        "Stations within radius" = station_count_color,
        "Nearest-station distance" = distance_color
      )
    ) +
    ggplot2::scale_x_continuous(
      labels = scales::percent_format(accuracy = 1),
      expand = ggplot2::expansion(mult = c(0.03, 0.03))
    ) +
    ggplot2::scale_y_continuous(
      name = paste0("Number of stations within ", radius_km, " km"),
      sec.axis = ggplot2::sec_axis(
        transform = ~ . / scale_fac,
        name = "Distance to nearest station (km)"
      )
    ) +
    ggplot2::coord_cartesian(ylim = y_limits, clip = "off") +
    ggplot2::labs(
      title = city_label,
      subtitle = paste0("Stations reporting ", pollutant, " in 2023"),
      x = "Geographic units ranked by average years of schooling",
      color = NULL
    ) +
    ggplot2::theme_minimal(base_family = font_family, base_size = 12) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      plot.subtitle = ggplot2::element_text(size = 10),
      plot.margin = ggplot2::margin(10, 22, 12, 10)
    )
  
  # cairo_pdf for .pdf so the Palatino text is embedded rather than substituted.
  if (!is.null(out_file)) {
    ggplot2::ggsave(
      filename = out_file,
      plot = p,
      width = width,
      height = height,
      dpi = dpi,
      device = if (grepl("\\.pdf$", out_file)) grDevices::cairo_pdf else NULL,
      limitsize = FALSE,
      bg = "white"
    )
  }

  return(p)
}


# --------------------------------------------------------------------------------------
# Function: plot_dual_pollutant_station_scatter
#
#' @param station_dt         data.table; station-level socioeconomic exposure data.
#' @param y_pm10             string; PM10 outcome column.
#' @param y_pm25             string; PM2.5 outcome column.
#' @param city_label         string; city name used in title.
#' @param x_col              string; socioeconomic variable on the x-axis.
#' @param x_label            string; x-axis label.
#' @param y_left             string; left y-axis label for PM10.
#' @param y_right            string; right y-axis label for PM2.5.
#' @param title              string or NULL; plot title.
#' @param out_file           string or NULL; if provided, saves the figure.
#' @param pollutant_colors   named vector with colors for PM10 and PM2.5.
#' @param font_family        string; base font family.
#' @param adaptive_y_axis    logical; zoom y-axis to observed data. Default TRUE.
#
#' @return  ggplot object.
#
#' @details
#   Plots station-level PM10 and PM2.5 outcomes against education in the census
#   tract where the station is located. PM2.5 is rescaled to the PM10 axis.
# --------------------------------------------------------------------------------------
plot_dual_pollutant_station_scatter <- function(
    station_dt,
    y_pm10,
    y_pm25,
    city_label,
    x_col = "education_mean",
    x_label = paste(
      "Average education in the census tract",
      "where the station is located"
    ),
    y_left = "PM10",
    y_right = "PM2.5",
    title = NULL,
    out_file = NULL,
    width = 8.5,
    height = 5.8,
    dpi = 300,
    point_size = 1.8,
    alpha = 0.85,
    add_smooth = TRUE,
    pollutant_colors = c("PM2.5" = "darkred", "PM10" = "black"),
    font_family = "Palatino",
    adaptive_y_axis = TRUE
) {
  
  # 0. Dependencies
  # -----------------------------------------------------------------------
  pkgs <- c("data.table", "ggplot2")
  
  for (p in pkgs) {
    if (!requireNamespace(p, quietly = TRUE)) {
      stop("Package missing: ", p)
    }
  }
  
  # 1. Validate and prepare inputs
  # -----------------------------------------------------------------------
  dt <- data.table::copy(data.table::as.data.table(station_dt))
  
  req_cols <- c(x_col, y_pm10, y_pm25)
  miss_cols <- setdiff(req_cols, names(dt))
  
  if (length(miss_cols) > 0L) {
    stop("Missing column(s): ", paste(miss_cols, collapse = ", "))
  }
  
  # Use the already-validated station education variable on the x-axis.
  dt[, x_plot := as.numeric(get(x_col))]
  
  dt <- dt[!is.na(x_plot) & is.finite(x_plot)]
  
  if (nrow(dt) == 0L) {
    stop("No valid observations after filtering missing x-axis values.")
  }
  
  # 2. Reshape to long format
  # -----------------------------------------------------------------------
  keep_cols <- unique(c("x_plot", y_pm10, y_pm25))
  plot_dt <- dt[, ..keep_cols]
  
  long <- data.table::melt(
    plot_dt,
    id.vars = "x_plot",
    measure.vars = c(y_pm10, y_pm25),
    variable.name = "outcome",
    value.name = "value"
  )
  
  long <- long[!is.na(value) & is.finite(value)]
  
  if (nrow(long) == 0L) {
    stop("No valid observations after reshaping outcome columns.")
  }
  
  # 3. Create pollutant labels and rescale PM2.5
  # -----------------------------------------------------------------------
  long[
    ,
    pollutant := data.table::fcase(
      outcome == y_pm10, "PM10",
      outcome == y_pm25, "PM2.5",
      default = NA_character_
    )
  ]
  
  long <- long[!is.na(pollutant)]
  long[, value_plot := as.numeric(value)]
  
  max_pm10 <- long[pollutant == "PM10", max(value, na.rm = TRUE)]
  max_pm25 <- long[pollutant == "PM2.5", max(value, na.rm = TRUE)]
  
  scale_fac <- if (
    is.finite(max_pm10) && is.finite(max_pm25) && max_pm25 > 0
  ) {
    max_pm10 / max_pm25
  } else {
    1
  }
  
  long[pollutant == "PM2.5", value_plot := as.numeric(value) * scale_fac]
  
  # Define a data-driven range that includes both observed points and fits.
  y_limits <- NULL
  
  if (isTRUE(adaptive_y_axis)) {
    y_values <- long$value_plot
    
    if (isTRUE(add_smooth)) {
      for (pol_i in unique(long$pollutant)) {
        fit_dt <- long[pollutant == pol_i]
        
        if (nrow(fit_dt) >= 2L) {
          fit_i <- stats::lm(value_plot ~ x_plot, data = fit_dt)
          x_grid <- data.frame(
            x_plot = seq(
              min(fit_dt$x_plot, na.rm = TRUE),
              max(fit_dt$x_plot, na.rm = TRUE),
              length.out = 200
            )
          )
          
          y_values <- c(y_values, stats::predict(fit_i, newdata = x_grid))
        }
      }
    }
    
    y_limits <- range(y_values[is.finite(y_values)], na.rm = TRUE)
    y_pad <- diff(y_limits) * 0.12
    
    if (is.finite(y_pad) && y_pad > 0) {
      y_limits <- c(y_limits[1] - y_pad, y_limits[2] + y_pad)
    }
  }
  
  if (is.null(title)) {
    title <- paste0(city_label, ": Station outcomes and education")
  }
  
  # 4. Build plot
  # -----------------------------------------------------------------------
  p <- ggplot2::ggplot(
    long,
    ggplot2::aes(
      x = x_plot,
      y = value_plot,
      color = pollutant,
      linetype = pollutant,
      shape = pollutant
    )
  ) +
    ggplot2::geom_point(size = point_size, alpha = alpha) +
    ggplot2::scale_color_manual(values = pollutant_colors) +
    ggplot2::scale_linetype_manual(
      values = c("PM10" = "solid", "PM2.5" = "dashed")
    ) +
    ggplot2::scale_shape_manual(values = c("PM10" = 16, "PM2.5" = 17)) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0.04, 0.06))
    ) +
    ggplot2::scale_y_continuous(
      name = y_left,
      sec.axis = ggplot2::sec_axis(
        transform = ~ . / scale_fac,
        name = y_right
      )
    ) +
    ggplot2::coord_cartesian(ylim = y_limits, clip = "off") +
    ggplot2::labs(
      title = title,
      x = x_label,
      color = NULL,
      shape = NULL,
      linetype = NULL
    ) +
    ggplot2::theme_minimal(base_family = font_family, base_size = 13) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      plot.title = ggplot2::element_text(size = 12, face = "bold"),
      axis.title.x = ggplot2::element_text(size = 11, margin = ggplot2::margin(t = 8)),
      axis.title.y.left = ggplot2::element_text(margin = ggplot2::margin(r = 8)),
      axis.title.y.right = ggplot2::element_text(margin = ggplot2::margin(l = 8)),
      plot.margin = ggplot2::margin(10, 26, 14, 12)
    )
  
  # 5. Add fitted lines if requested
  # -----------------------------------------------------------------------
  if (isTRUE(add_smooth)) {
    p <- p +
      ggplot2::geom_smooth(
        method = "lm",
        formula = y ~ x,
        se = FALSE,
        linewidth = 0.8,
        show.legend = FALSE
      )
  }
  
  if (!is.null(out_file)) {
    # cairo_pdf for .pdf so the Palatino text is embedded rather than substituted.
    ggplot2::ggsave(
      filename = out_file,
      plot = p,
      width = width,
      height = height,
      dpi = dpi,
      device = if (grepl("\\.pdf$", out_file)) grDevices::cairo_pdf else NULL,
      limitsize = FALSE,
      bg = "white"
    )
  }

  return(p)
}


# --------------------------------------------------------------------------------------
# Function: save_station_distance_figures
#
#' @param city_label string; city name for plot titles.
#' @param paper_city string; the name the manuscript uses in the file, e.g. "saopaulo".
#' @param dist_pq    string; distance matrix path.
#' @param census_dt  data.table; collapsed census data.
#' @param station_dt data.table; station-socioeconomic data.
#' @param radius_km  numeric; radius the station count is taken within.
#' @param outdir_paper string; folder for the PM10 panel the manuscript prints.
#' @param outdir_repo  string; folder for the PM2.5 companion the manuscript does not.
#' @param adaptive_y_axis logical; zoom the y-axis to the observed data.
#
#' @return  invisible list with the two ggplot objects.
#
#' @details
#   The radius-dependent half of the station-monitoring family: number of stations within
#   radius_km and distance to the nearest one, against education. The 3 km file carries
#   the paper's "_v2" tag, which marks a re-render of that panel rather than a different
#   specification.
#
#   Two output folders because the two panels have different audiences. The manuscript
#   prints the PM10 one, so it goes to results/; the PM2.5 companion is the repo's
#   own and goes beside the other station-monitoring figures. Separating them here, where
#   the files are written, is what keeps results/ holding only deliverables.
#
#' @Written_on : August 2026
#' @Written_by : Marcos Paulo
# --------------------------------------------------------------------------------------
save_station_distance_figures <- function(
    city_label,
    paper_city,
    dist_pq,
    census_dt,
    station_dt,
    radius_km = 3,
    outdir_paper,
    outdir_repo,
    adaptive_y_axis = TRUE
) {

  plots <- list()

  # Apply station-level education scale correction once per city.
  station_dt <- rescale_station_education(
    station_dt = station_dt,
    city_label = city_label,
    x_col = "education_mean"
  )

  # The manuscript tags its 3 km panel "_v2"; the wider radii carry no tag.
  radius_tag <- if (radius_km == 3) "3km_v2" else paste0(radius_km, "km")

  # 1. PM10 station coverage and nearest-distance plot: the paper's panel.
  active_pm10 <- get_active_station_ids(station_dt, pollutant = "pm10")

  dt_pm10 <- build_station_distance_trend_data(
    dist_pq = dist_pq,
    census_dt = census_dt,
    active_ids = active_pm10,
    radius_km = radius_km
  )

  plots$distance_pm10 <- plot_station_distance_trend(
    dt = dt_pm10,
    city_label = city_label,
    pollutant = "PM10",
    radius_km = radius_km,
    out_file = file.path(
      outdir_paper,
      paste0("stations_dis_num_", paper_city, "_", radius_tag, ".pdf")
    ),
    adaptive_y_axis = adaptive_y_axis
  )

  # 2. PM2.5 companion, same view on the pollutant the paper does not print.
  active_pm25 <- get_active_station_ids(station_dt, pollutant = "pm25")

  dt_pm25 <- build_station_distance_trend_data(
    dist_pq = dist_pq,
    census_dt = census_dt,
    active_ids = active_pm25,
    radius_km = radius_km
  )

  plots$distance_pm25 <- plot_station_distance_trend(
    dt = dt_pm25,
    city_label = city_label,
    pollutant = "PM2.5",
    radius_km = radius_km,
    out_file = file.path(
      outdir_repo,
      paste0("stations_dis_num_", paper_city, "_", radius_tag, "_pm25.pdf")
    ),
    adaptive_y_axis = adaptive_y_axis
  )

  invisible(plots)
}


# --------------------------------------------------------------------------------------
# Function: save_station_education_figures
#
#' @param city_label string; city name for plot titles.
#' @param city_id    string; city identifier for filenames.
#' @param station_dt data.table; station-socioeconomic data.
#' @param outdir_fig string; output folder.
#' @param adaptive_y_axis logical; zoom the y-axis to the observed data.
#
#' @return  invisible list with ggplot objects.
#
#' @details
#   The radius-independent half of the family: station-level outcomes against the
#   education of the unit the station sits in, PM10 and PM2.5 on a shared dual axis.
#   Kept separate from the distance figures because nothing here depends on a radius,
#   avoiding redundant redraws when sweeping radii.
#
#' @Written_on : August 2026
#' @Written_by : Marcos Paulo
# --------------------------------------------------------------------------------------
save_station_education_figures <- function(
    city_label,
    city_id,
    station_dt,
    outdir_fig,
    adaptive_y_axis = TRUE
) {

  plots <- list()

  station_dt <- rescale_station_education(
    station_dt = station_dt,
    city_label = city_label,
    x_col = "education_mean"
  )

  # 1. Average PM10 and PM2.5 concentration versus education.
  plots$avg_pollution <- plot_dual_pollutant_station_scatter(
    station_dt = station_dt,
    city_label = city_label,
    y_pm10 = "avg_pm10",
    y_pm25 = "avg_pm25",
    title = "Annual average concentration in 2023",
    y_left = "PM10 annual average",
    y_right = "PM2.5 annual average",
    out_file = file.path(
      outdir_fig,
      paste0(city_id, "_avg_pm10_pm25_vs_education.png")
    ),
    adaptive_y_axis = adaptive_y_axis
  )
  
  # 2. Hours above IT1 versus education.
  plots$hours_it1 <- plot_dual_pollutant_station_scatter(
    station_dt = station_dt,
    city_label = city_label,
    y_pm10 = "hrs_d_pm10_it1",
    y_pm25 = "hrs_d_pm25_it1",
    title = "Hours above WHO IT1 threshold in 2023",
    y_left = "PM10 hours above IT1",
    y_right = "PM2.5 hours above IT1",
    out_file = file.path(
      outdir_fig,
      paste0(city_id, "_hours_it1_pm10_pm25_vs_education.png")
    ),
    adaptive_y_axis = adaptive_y_axis
  )
  
  # 3. Hours above IT2 versus education.
  plots$hours_it2 <- plot_dual_pollutant_station_scatter(
    station_dt = station_dt,
    city_label = city_label,
    y_pm10 = "hrs_d_pm10_it2",
    y_pm25 = "hrs_d_pm25_it2",
    title = "Hours above WHO IT2 threshold in 2023",
    y_left = "PM10 hours above IT2",
    y_right = "PM2.5 hours above IT2",
    out_file = file.path(
      outdir_fig,
      paste0(city_id, "_hours_it2_pm10_pm25_vs_education.png")
    ),
    adaptive_y_axis = adaptive_y_axis
  )
  
  invisible(plots)
}


# --------------------------------------------------------------------------------------
# Function: safe_read_parquet
#
#' @param path string; path to Parquet file.
#
#' @return  data.table.
#
#' @details Checks that `path` exists before reading via `arrow::read_parquet()` and
#   converting to `data.table`, failing fast with the missing filename otherwise.
# --------------------------------------------------------------------------------------
safe_read_parquet <- function(path) {
  
  # Stop early if an expected processed file is missing.
  if (!file.exists(path)) {
    stop("File not found: ", path)
  }
  
  data.table::as.data.table(arrow::read_parquet(path))
}


# --------------------------------------------------------------------------------------
# Function: plot_station_scatter
#
#' @param station_dt data.table; station-level socioeconomic exposure data.
#' @param y_col      string; the station outcome on the y axis.
#' @param x_col      string; the socioeconomic column on the x axis.
#' @param y_label    string; y-axis title.
#' @param x_label    string; x-axis title.
#' @param out_file Optional filename; NULL returns the plot without saving.
#' @param point_color string; colour of the station points.
#' @param font_family string; base font family.
#' @param width      numeric; figure width in inches.
#' @param height     numeric; figure height in inches.
#' @param dpi        numeric; raster resolution.
#
#' @return ggplot object; writes a file only when out_file is supplied.
#
#' @details
#   One station per point: a single pollutant outcome against the socioeconomic profile
#   of the unit the station sits in, with the ordinary least squares fit the paper
#   prints. Separate from plot_dual_pollutant_station_scatter(), which puts both
#   pollutants on a shared rescaled axis; the manuscript's scatter figures show one
#   pollutant at a time, so a shared axis would misstate the level.
#
#' @Written_on : August 2026
#' @Written_by : Marcos Paulo
# --------------------------------------------------------------------------------------
plot_station_scatter <- function(
    station_dt,
    y_col,
    x_col,
    y_label,
    x_label,
    out_file = NULL,
    point_color = "darkblue",
    font_family = "Palatino",
    width       = 8.5,
    height      = 5.8,
    dpi         = 300
) {

  plot_dt <- data.table::copy(data.table::as.data.table(station_dt))

  # Drop stations missing either axis: they carry no information for this figure.
  plot_dt <- plot_dt[!is.na(get(y_col)) & !is.na(get(x_col))]

  if (nrow(plot_dt) == 0L) {
    stop("No station rows with both ", y_col, " and ", x_col, ".")
  }

  p <- ggplot2::ggplot(plot_dt,
                       ggplot2::aes(x = .data[[x_col]], y = .data[[y_col]])) +
    ggplot2::geom_point(color = point_color, size = 2.4, alpha = 0.85) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE,
                         color = "black", linewidth = 0.7) +
    ggplot2::labs(x = x_label, y = y_label) +
    ggplot2::theme(text = ggplot2::element_text(family = font_family))

  if (!is.null(out_file)) {
    ggplot2::ggsave(
      filename = out_file,
      plot = p,
      width = width,
      height = height,
      dpi = dpi,
      device = if (grepl("\\.pdf$", out_file)) grDevices::cairo_pdf else NULL,
      limitsize = FALSE,
      bg = "white"
    )
  }

  return(p)
}
