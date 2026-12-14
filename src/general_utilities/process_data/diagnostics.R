# ============================================================================================
# IDB: Air monitoring — coverage and exceedance diagnostics
# ============================================================================================
#' @Goal: Functions for coverage and exceedance diagnostics.
#
#' @Description: Counts reporting stations, WHO exceedances, missingness and who lives
#   near a station. These feed the paper's descriptive tables rather than the exposure
#   estimates. Scripts source these functions directly and save returned tables separately.
#
#' @Summary:
#   1. summarize_stations_by_pollutant
#   2. compute_who_exceedances
#   3. compute_missing_proportions
#   4. compute_city_census_summary
#   5. count_stations_reporting
#   6. station_education_quintile
#   7. education_group_shares / compute_missing_by_group /
#      compute_cleaning_removals_by_group
#   8. compute_distance_band_summary
#
#' @Date: August 2026
#' @Author: Marcos Paulo
# ============================================================================================

# --------------------------------------------------------------------------------------------
# Function: panel_parquet_files
#
#' @param dir string; root folder of a station-hour panel.
#
#' @return  character scalar; a DuckDB list literal of the panel's Parquet files, for
#           read_parquet(). Lists files without reading them.
#
#' @details
#   Skips files and folders whose names start with "_" or ".", as arrow::open_dataset()
#   does by default. The cleaned panels keep diagnostics in _audit/; those files are not
#   readings and do not share the panels' year partitions, so a recursive glob over the
#   panel root fails in DuckDB.
#
#' @Written_by : Marcos Paulo
#' @Updated_on : November 2026
# --------------------------------------------------------------------------------------------
panel_parquet_files <- function(dir) {
  files <- list.files(dir, pattern = "\\.parquet$", recursive = TRUE)
  files <- files[!grepl("(^|/)[._]", files)]
  if (!length(files)) stop("No Parquet files in ", dir)
  paths <- gsub("\\\\", "/", file.path(dir, files))
  paste0("[", paste0("'", paths, "'", collapse = ", "), "]")
}


# --------------------------------------------------------------------------------------------
# Function: summarize_stations_by_pollutant
#
#' @param arrow_dir    string; path to the Arrow pollution dataset.
#' @param city_label   string; city identifier.
#' @param pollutants   character; default c("pm10", "pm25", "o3", "no2", "co").
#' @param year_filter  integer|NULL; restrict to one year. Default NULL.
#' @param min_valid_pct numeric [0,1]; minimum share of expected hours per year.
#' @param mem_gb       numeric; DuckDB memory ceiling in GB. Default 4.
#' @param quiet        logical; suppress messages. Default FALSE.
#
#' @return  Named list ($wide and $long) of data.tables.
#
#' @details
#   Implements Algebraic Balancing: Instead of physically imputing missing rows 
#   to fix implicit missingness, the SQL dynamically calculates the exact number 
#   of expected hours in the year (accounting for leap years) as the denominator.
#   This guarantees mathematically perfect coverage percentages at near-zero 
#   computational cost. Matches legacy behavior perfectly at min_valid_pct = 0.0.
#
#' @Written_on : 17/04/2026
#' @Written_by : Marcos Paulo
# --------------------------------------------------------------------------------------------
summarize_stations_by_pollutant <- function(
    arrow_dir,
    city_label,
    pollutants    = c("pm10", "pm25", "o3", "no2", "co"),
    year_filter   = NULL,
    min_valid_pct = 0.0,
    mem_gb        = 32,
    quiet         = FALSE
) {
  # Check required packages before initiating database connections
  pkgs <- c("duckdb", "DBI", "data.table")
  for (p in pkgs) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' required.")
  }
  
  # Validate inputs to prevent downstream SQL failures
  stopifnot(
    dir.exists(arrow_dir), nzchar(city_label),
    is.numeric(min_valid_pct), min_valid_pct >= 0, min_valid_pct <= 1
  )
  
  # Initialize DuckDB connection with strict memory limits
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(
    try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE), 
    add = TRUE
  )
  DBI::dbExecute(con, sprintf("PRAGMA memory_limit='%dGB';", as.integer(mem_gb)))
  
  # Create a virtual view over the partitioned Parquet files
  glob_q <- panel_parquet_files(arrow_dir)
  DBI::dbExecute(con, paste0(
    "CREATE VIEW pollution AS SELECT * FROM read_parquet(", 
    glob_q, ", hive_partitioning = true);"
  ))
  
  # Extract available columns to dynamically filter requested pollutants
  col_info <- DBI::dbGetQuery(con, "PRAGMA table_info('pollution');")
  present  <- tolower(col_info$name)
  pollutants <- intersect(tolower(pollutants), present)
  
  if (length(pollutants) == 0L) {
    stop("None of the requested pollutants are present in the dataset.")
  }
  
  # Build optional year filter for the SQL query
  yr_filter_sql <- if (is.null(year_filter)) {
    "" 
  } else {
    sprintf("WHERE EXTRACT(year FROM datetime) = %d", as.integer(year_filter))
  }
  
  res <- vector("list", length(pollutants))
  
  # Iterate over each valid pollutant to calculate balanced completeness
  for (i in seq_along(pollutants)) {
    poll <- pollutants[[i]]
    
    # ALGEBRAIC BALANCING LOGIC:
    # date_diff() calculates exact expected hours for that specific year.
    # This prevents implicit missingness from inflating valid_pct.
    q <- sprintf(
      "WITH per_sy AS (
         SELECT station,
                CAST(EXTRACT(year FROM datetime) AS INTEGER) AS yr,
                COUNT(%s) AS valid_n
         FROM pollution %s
         GROUP BY station, EXTRACT(year FROM datetime)
       )
       SELECT yr AS year,
              COUNT(DISTINCT station) AS n_stations,
              STRING_AGG(DISTINCT station, ';' ORDER BY station) AS stations
       FROM per_sy
       WHERE (valid_n * 1.0 / date_diff('hour', 
                                        make_date(yr, 1, 1), 
                                        make_date(yr + 1, 1, 1))) >= %f
       GROUP BY yr
       ORDER BY yr;",
      poll, yr_filter_sql, min_valid_pct
    )
    
    # Execute query and convert to data.table
    r <- data.table::as.data.table(DBI::dbGetQuery(con, q))
    
    if (nrow(r) == 0L) next
    
    # Append tracking metadata
    r[, `:=`(city = city_label, pollutant = poll)]
    res[[i]] <- r
  }
  
  # Combine results for all pollutants
  long <- data.table::rbindlist(Filter(Negate(is.null), res), fill = TRUE)
  
  # Handle empty returns gracefully
  if (nrow(long) == 0L) {
    if (!quiet) {
      message("[stations] ", city_label, ": no rows passed the filter.")
    }
    return(invisible(list(wide = data.table::data.table(), long = long)))
  }
  
  # Enforce standard column ordering for the long table
  data.table::setcolorder(
    long, 
    c("city", "year", "pollutant", "n_stations", "stations")
  )
  
  # Pivot to wide format for easy latex table generation
  wide <- data.table::dcast(
    long, city + year ~ pollutant, 
    value.var = "n_stations", fill = 0L
  )
  
  if (!quiet) message(
    "[stations] ", city_label, ": ", 
    data.table::uniqueN(long$year), " year(s), ", 
    length(pollutants), " pollutant(s)"
  )
  
  invisible(list(wide = wide, long = long))
}


# --------------------------------------------------------------------------------------------
# Function: compute_who_exceedances
#
#' @param arrow_dir   string; path to the cleaned Arrow pollution dataset.
#' @param city_label  string; city identifier added as a column in the output.
#' @param pollutants  character; default c("pm10","pm25").
#' @param year_filter integer|NULL; restrict to a single year. Default NULL.
#' @param who_annual  named numeric; WHO AQG annual averages in μg/m³.
#' @param station_aggr string; "mean" or "median".
#' @param legacy_mode logical; if TRUE, uses a pooled grand mean (duration-weighted).
#                     if FALSE, uses mean-of-means (spatial-weighted). Default FALSE.
#' @param mem_gb      numeric; DuckDB memory ceiling in GB. Default 12.
#' @param quiet       logical; suppress info messages. Default FALSE.
#
#' @return  data.table with city, year, pollutant, city_avg, who_aqg,
#           exceedance_factor, n_stations, n_valid_hrs.
#
#' @Written_on : 17/04/2026
#' @Written_by : Marcos Paulo
# --------------------------------------------------------------------------------------------
compute_who_exceedances <- function(
    arrow_dir,
    city_label,
    pollutants   = c("pm10", "pm25"),
    year_filter  = NULL,
    who_annual   = c(pm10 = 15, pm25 = 5),
    station_aggr = c("mean", "median"),
    legacy_mode  = FALSE,
    mem_gb       = 12,
    quiet        = FALSE
) {
  # 1. Validate dependencies
  # ----------------------------------------------------------------------------------
  pkgs <- c("duckdb", "DBI", "data.table")
  for (p in pkgs) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Package '", p, "' required.")
  }
  
  station_aggr <- match.arg(station_aggr)
  stopifnot(dir.exists(arrow_dir), nzchar(city_label))
  
  # 2. Database Initialization
  # ----------------------------------------------------------------------------------
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(try(DBI::dbDisconnect(con, shutdown=TRUE), silent=TRUE), add=TRUE)
  DBI::dbExecute(con, sprintf("PRAGMA memory_limit='%dGB';", as.integer(mem_gb)))
  
  # Install and load ICU for safe datetime extraction
  DBI::dbExecute(con, "INSTALL icu;")
  DBI::dbExecute(con, "LOAD icu;")
  
  # 3. Mount Parquet Dataset
  # ----------------------------------------------------------------------------------
  glob_q <- panel_parquet_files(arrow_dir)
  DBI::dbExecute(con, paste0(
    "CREATE VIEW pollution AS SELECT * FROM read_parquet(",
    glob_q, ", hive_partitioning = true);"
  ))
  
  # 4. Schema Validation
  # ----------------------------------------------------------------------------------
  col_info <- DBI::dbGetQuery(con, "PRAGMA table_info('pollution');")
  present  <- tolower(col_info$name)
  pollutants <- intersect(tolower(pollutants), present)
  
  if (length(pollutants) == 0L) stop("Requested pollutants are missing.")
  
  # 5. Query Preparation
  # ----------------------------------------------------------------------------------
  yr_filter_sql <- if (is.null(year_filter)) {
    ""
  } else {
    sprintf("AND EXTRACT(year FROM datetime) = %d", as.integer(year_filter))
  }
  
  collapse_fun <- if (station_aggr == "median") "MEDIAN" else "AVG"
  out_rows <- vector("list", length(pollutants))
  
  # 6. Execute Aggregation Loop
  # ----------------------------------------------------------------------------------
  for (i in seq_along(pollutants)) {
    poll <- pollutants[[i]]
    
    if (legacy_mode) {
      # -----------------------------------------------------------------------
      # LEGACY MODE (Pooled Grand Mean):
      # Pools all hourly observations together. Heavily biased towards stations 
      # with longer sensor uptimes. Replicates the older methodology exactly.
      # -----------------------------------------------------------------------
      q <- sprintf(
        "SELECT EXTRACT(year FROM datetime) AS year,
                %s(%s) AS city_avg,
                COUNT(DISTINCT station) AS n_stations,
                COUNT(%s) AS n_valid_hrs
         FROM pollution
         WHERE %s IS NOT NULL %s
         GROUP BY EXTRACT(year FROM datetime)
         ORDER BY year;",
        collapse_fun, poll, poll, poll, yr_filter_sql
      )
    } else {
      # -----------------------------------------------------------------------
      # UNBIASED MODE (Spatial Mean-of-Means):
      # CTE (station_year) calculates the standardized mean per physical station.
      # Main SELECT collapses these spatial means to prevent uptime bias.
      # -----------------------------------------------------------------------
      q <- sprintf(
        "WITH station_year AS (
           SELECT station,
                  EXTRACT(year FROM datetime) AS year,
                  AVG(%s) AS station_avg,
                  COUNT(%s) AS n_valid
           FROM pollution
           WHERE %s IS NOT NULL %s
           GROUP BY station, EXTRACT(year FROM datetime)
         )
         SELECT year,
                %s(station_avg)  AS city_avg,
                COUNT(DISTINCT station) AS n_stations,
                SUM(n_valid)     AS n_valid_hrs
         FROM station_year
         GROUP BY year
         ORDER BY year;",
        poll, poll, poll, yr_filter_sql, collapse_fun
      )
    }
    
    # Execute the query
    r <- data.table::as.data.table(DBI::dbGetQuery(con, q))
    if (nrow(r) == 0L) next
    
    # 7. Post-Processing
    # --------------------------------------------------------------------------------
    r[, `:=`(
      city      = city_label,
      pollutant = poll,
      who_aqg   = unname(who_annual[poll])
    )]
    
    r[, exceedance_factor := city_avg / who_aqg]
    
    data.table::setcolorder(r, c(
      "city", "year", "pollutant", "city_avg",
      "who_aqg", "exceedance_factor", "n_stations", "n_valid_hrs"
    ))
    
    out_rows[[i]] <- r
  }
  
  # 8. Finalize Output
  # ----------------------------------------------------------------------------------
  res <- data.table::rbindlist(Filter(Negate(is.null), out_rows), fill = TRUE)
  
  if (!quiet) {
    message(
      "[exceedances] ", city_label,
      " (Legacy: ", legacy_mode, "): ", 
      nrow(res), " city-year-pollutant rows"
    )
  }
  
  return(res)
}


# --------------------------------------------------------------------------------------------
# Function: compute_missing_proportions
#
#' @param arrow_dir  string; path to partitioned Arrow/Parquet pollution dataset.
#' @param pollutants character; default c("pm10","pm25","o3","no2","co").
#' @param dims       character; dimensions to aggregate by. Valid values:
#                    "station", "month", "hour", "day_of_week", "year".
#' @param year_filter integer|NULL; restrict to a single year. Default NULL.
#' @param out_dir    string|NULL; directory to write Parquet files.
#' @param out_name   string; file prefix. Required if out_dir is provided.
#' @param mem_gb     numeric; DuckDB memory ceiling in GB. Default 8.
#' @param quiet      logical; suppress info messages. Default FALSE.
#
#' @return Named list of data.tables, one per requested dimension. No files are written
#          when out_dir is NULL; use write_missing_proportions() to save separately.
#' @details Computes missing-reading percentages among stored station-hour rows using
#          DuckDB. Absent rows are not added to the denominator. The tables retain each
#          dimension's identifier, pollutant percentages and total_hrs (stored row count).
#
#' @Written_on : 17/04/2026
#' @Written_by : Marcos Paulo
# --------------------------------------------------------------------------------------------
compute_missing_proportions <- function(
    arrow_dir,
    pollutants  = c("pm10", "pm25", "o3", "no2", "co"),
    dims        = c("station", "month", "hour"),
    year_filter = NULL,
    out_dir     = NULL,
    out_name    = NULL,
    mem_gb      = 8,
    quiet       = FALSE
) {
  # 1. Dependency and Input Validation
  # ----------------------------------------------------------------------------------
  pkgs <- c("duckdb", "DBI", "arrow", "data.table")
  for (p in pkgs) {
  }
  
  if (!dir.exists(arrow_dir)) stop("`arrow_dir` not found: ", arrow_dir)
  
  valid_dims <- c("station", "month", "hour", "day_of_week", "year")
  dims <- intersect(dims, valid_dims)
  
  if (length(dims) == 0L) {
    stop("No valid dims. Use: ", paste(valid_dims, collapse = ", "))
  }
  
  if (!is.null(out_dir)) {
    if (is.null(out_name) || !nzchar(out_name)) {
      stop("`out_name` is required when `out_dir` is provided.")
    }
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  }
  
  # 2. Database Initialization
  # ----------------------------------------------------------------------------------
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE), add = TRUE)
  DBI::dbExecute(con, sprintf("PRAGMA memory_limit='%dGB';", as.integer(mem_gb)))
  
  # Install ICU for safe datetime extraction (consistent with pipeline standards)
  DBI::dbExecute(con, "INSTALL icu;")
  DBI::dbExecute(con, "LOAD icu;")
  
  # Mount the Parquet dataset as a virtual table
  glob_q <- panel_parquet_files(arrow_dir)
  DBI::dbExecute(con, paste0(
    "CREATE VIEW pollution AS SELECT * FROM read_parquet(",
    glob_q, ", hive_partitioning = true);"
  ))
  
  # 3. Schema Validation
  # ----------------------------------------------------------------------------------
  col_info <- DBI::dbGetQuery(con, "PRAGMA table_info('pollution');")
  present_cols <- tolower(col_info$name)
  pollutants <- intersect(tolower(pollutants), present_cols)
  
  if (length(pollutants) == 0L) {
    stop("None of the requested pollutants are present in the dataset.")
  }
  
  # 4. Query Preparation
  # ----------------------------------------------------------------------------------
  # Map requested dimensions to their exact SQL extraction syntax
  dim_expr <- list(
    station     = "station",
    year        = "EXTRACT(year FROM datetime)",
    month       = "EXTRACT(month FROM datetime)",
    hour        = "EXTRACT(hour FROM datetime)",
    day_of_week = "EXTRACT(isodow FROM datetime)"
  )
  
  yr_filter_sql <- if (is.null(year_filter)) {
    ""
  } else {
    sprintf("WHERE EXTRACT(year FROM datetime) = %d", as.integer(year_filter))
  }
  
  out <- list()
  
  # 5. Execute Aggregation Loop
  # ----------------------------------------------------------------------------------
  for (d in dims) {
    if (!quiet) message("[missing] Aggregating dimension: ", d)
    
    # Build dynamic SQL columns to calculate NA ratios for all pollutants at once
    cols_sql <- paste(
      vapply(pollutants, function(p) {
        paste0(
          "100.0 * SUM(CASE WHEN ", p, " IS NULL THEN 1 ELSE 0 END) / ",
          "COUNT(*) AS ", p, "_missing_pct, ",
          "COUNT(*) AS ", p, "_total_hrs"
        )
      }, character(1)),
      collapse = ", "
    )
    
    # Construct the final aggregation query
    q <- sprintf(
      "SELECT %s AS %s, %s \nFROM pollution \n%s \nGROUP BY %s \nORDER BY %s;",
      dim_expr[[d]], d, cols_sql, yr_filter_sql, dim_expr[[d]], dim_expr[[d]]
    )
    
    # Execute query and pull into a data.table
    res <- data.table::as.data.table(DBI::dbGetQuery(con, q))
    
    # 6. Post-Processing
    # --------------------------------------------------------------------------------
    # Since each pollutant generates a 'total_hrs' column, we collapse duplicates
    dup_totals <- grep("_total_hrs$", names(res), value = TRUE)
    
    if (length(dup_totals) > 1L) {
      keep <- dup_totals[1L]
      res[, (setdiff(dup_totals, keep)) := NULL]
      data.table::setnames(res, keep, "total_hrs")
      
    } else if (length(dup_totals) == 1L) {
      data.table::setnames(res, dup_totals, "total_hrs")
    }
    
    out[[d]] <- res
    
  }

  if (!is.null(out_dir)) {
    write_missing_proportions(out, out_dir, out_name, quiet = quiet)
  }

  invisible(out)
}

# ----------------------------------------------------------------------------------------
# Function: write_missing_proportions
#
#' @param tables Named list returned by compute_missing_proportions().
#' @param out_dir Directory receiving the Parquet tables.
#' @param out_name City/panel prefix, for example "bogota_raw".
#' @param quiet Suppress written-file messages.
#' @return Character vector of every written Parquet path, named by dimension.
#' @details Saves each dimension without modifying its table. Existing files with the
#          same prefix and dimension are replaced; other files are left untouched.
# ----------------------------------------------------------------------------------------
write_missing_proportions <- function(tables, out_dir, out_name, quiet = FALSE) {
  stopifnot(length(tables) > 0L, length(names(tables)) == length(tables),
            all(nzchar(names(tables))), !anyDuplicated(names(tables)),
            all(names(tables) %in% c("station", "month", "hour", "day_of_week", "year")),
            length(out_name) == 1L, !is.na(out_name), nzchar(out_name))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  paths <- setNames(here::here(out_dir,
    paste0(out_name, "_missing_by_", names(tables), ".parquet")), names(tables))
  for (dimension in names(tables)) {
    arrow::write_parquet(tables[[dimension]], paths[[dimension]])
    if (!quiet) message("  -> Wrote: ", paths[[dimension]])
  }
  invisible(paths)
}


# --------------------------------------------------------------------------------------------
# Function: compute_city_census_summary
#
#' @param census_path string; path to a city's individual census Parquet file.
#' @param city       string; display name for the output row.
#' @param city_latex string; the same name, LaTeX-escaped for the table.
#' @param census_year integer; census vintage.
#' @param census_level string; the geographic level, e.g. "Municipality".
#' @param geo_id_col string; geographic identifier column in the census file.
#' @param pop_col    string; person weight column.
#
#' @return  one-row data.table with population, unit count and mean population per unit.
#
#' @details
#   Arguments are named rather than taken as a spec row, so the signature documents
#   what the function needs. Records with a missing id, missing weight or non-positive
#   weight are dropped before counting, which is what makes n_census_geographic_units
#   the estimation-relevant count rather than the file's row count.
#
#   Reads the individual microdata, not the collapsed file: the collapsed `pop_total`
#   is the population aged 25+, because each city module applies the adult filter when
#   collapsing. The paper's coverage table reports the whole resident population, so
#   summing person_weight over every record is the quantity it asks for.
#
#' @Written_by : Marcos Paulo
#' @Updated_on : August 2026
# --------------------------------------------------------------------------------------------
compute_city_census_summary <- function(census_path, city, city_latex, census_year,
                                        census_level, geo_id_col, pop_col) {
  if (!file.exists(census_path)) {
    stop("Census file not found: ", census_path)
  }

  dt <- data.table::as.data.table(
    arrow::read_parquet(census_path, col_select = dplyr::all_of(c(geo_id_col, pop_col))))

  missing_cols <- setdiff(c(geo_id_col, pop_col), names(dt))

  if (length(missing_cols) > 0L) {
    stop("Missing column(s) in ", city, ": ", paste(missing_cols, collapse = ", "))
  }

  dt <- dt[!is.na(get(geo_id_col)) & !is.na(get(pop_col)) & get(pop_col) > 0]

  total_population <- sum(dt[[pop_col]], na.rm = TRUE)
  n_geo_units      <- data.table::uniqueN(dt[[geo_id_col]])

  data.table::data.table(
    city                        = city,
    city_latex                  = city_latex,
    year                        = census_year,
    total_population            = total_population,
    census_geographic_level     = census_level,
    n_census_geographic_units   = n_geo_units,
    average_population_per_unit = total_population / n_geo_units
  )
}


# --------------------------------------------------------------------------------------------
# Function: count_stations_reporting
#
#' @param arrow_dir  string; path to the city's hive-partitioned Arrow pollution dataset.
#' @param pollutants character; pollutants to count. Default c("pm10", "pm25").
#' @param year_filter integer; year to restrict to. Default 2023.
#' @param mem_gb     numeric; DuckDB memory ceiling in GB. Default 8.
#
#' @return  one-row data.table with one integer column per pollutant.
#
#' @details
#   Counts distinct stations reporting at least one non-missing value. This is a different
#   question from summarize_stations_by_pollutant(), which counts stations meeting a
#   minimum
#   coverage share of the year; a station reporting one hour counts here and not there.
#
#' @Written_by : Marcos Paulo
#' @Updated_on : August 2026
# --------------------------------------------------------------------------------------------
count_stations_reporting <- function(arrow_dir,
                                         pollutants = c("pm10", "pm25"),
                                         year_filter = 2023L,
                                         mem_gb = 8) {
  if (!dir.exists(arrow_dir)) {
    stop("`arrow_dir` not found: ", arrow_dir)
  }
  
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE), add = TRUE)
  
  DBI::dbExecute(con, sprintf("PRAGMA memory_limit='%dGB';", as.integer(mem_gb)))
  DBI::dbExecute(con, "INSTALL icu;")
  DBI::dbExecute(con, "LOAD icu;")
  
  glob_q <- panel_parquet_files(arrow_dir)
  
  DBI::dbExecute(con, paste0(
    "CREATE VIEW pollution AS SELECT * FROM read_parquet(",
    glob_q, ", hive_partitioning = true);"
  ))
  
  col_info <- DBI::dbGetQuery(con, "PRAGMA table_info('pollution');")
  present_cols <- tolower(col_info$name)
  pollutants <- intersect(tolower(pollutants), present_cols)
  
  if (length(pollutants) == 0L) {
    stop("None of the requested pollutants are present in: ", arrow_dir)
  }
  
  count_sql <- paste(
    vapply(pollutants, function(p) {
      paste0(
        "COUNT(DISTINCT CASE WHEN ", p,
        " IS NOT NULL THEN station END) AS ", p
      )
    }, character(1)),
    collapse = ", "
  )
  
  q <- sprintf(
    paste0(
      "SELECT %s ",
      "FROM pollution ",
      "WHERE EXTRACT(year FROM datetime) = %d;"
    ),
    count_sql,
    as.integer(year_filter)
  )
  
  res <- data.table::as.data.table(DBI::dbGetQuery(con, q))
  
  for (p in c("pm10", "pm25")) {
    if (!p %in% names(res)) {
      res[, (p) := NA_integer_]
    }
  }
  
  res[, .(pm10 = as.integer(pm10), pm25 = as.integer(pm25))]
}


# --------------------------------------------------------------------------------------------
# Function: station_education_quintile
#
#' @param dist_pq    string; path to the geo-to-station distance matrix.
#' @param census_file string; path to the city's individual census Parquet file.
#' @param geo_id_col string; geographic identifier column in the census.
#
#' @return  data.table mapping each station to the education quintile of its nearest unit.
#
#' @details
#   Collapses the census to geographic units, ranks them by population-weighted mean
#   years of schooling, cuts into five equal-count bins, then assigns each station the
#   quintile of the unit whose representative point is nearest to it. Nearest unit, not
#   units within a buffer: this asks which population a station sits among, not which
#   population it measures. Before the station-to-quintile merge, the distance matrix's
#   geo ids are reconciled against the census ids with reconcile_geo_ids(): CDMX stores
#   "9002" in the census but "09002" in the matrix, and without the repair the inner
#   join silently drops every CDMX station.
#
#' @Written_by : Marcos Paulo
#' @Updated_on : August 2026
# --------------------------------------------------------------------------------------------
station_education_quintile <- function(dist_pq, census_file, geo_id_col) {
  dist <- data.table::as.data.table(arrow::read_parquet(dist_pq))
  census <- data.table::as.data.table(arrow::read_parquet(census_file))
  
  station_col <- find_col(
    dist,
    c("station", "station_id", "id_station", "station_code", "codigo_estacion"),
    dist_pq
  )
  
  dist_geo_col <- find_col(
    dist,
    c("geo_id", geo_id_col, "GEO_ID", "CVE_MUN", "CUT", "code_weighting"),
    dist_pq
  )
  
  dist_col <- find_col(
    dist,
    c("distance_km", "dist_km", "distance", "dist"),
    dist_pq
  )
  
  census_geo_col <- find_col(
    census,
    c(geo_id_col, "geo_id", "GEO_ID", "CVE_MUN", "CUT", "code_weighting"),
    census_file
  )
  
  edu_col <- find_col(
    census,
    c("education_mean", "escolaridad", "educ_years", "years_schooling"),
    census_file
  )
  
  weight_col <- find_col(
    census,
    c("person_weight", "weight", "weights", "fe", "factor_expansion", "n", "FACTOR"),
    census_file
  )
  
  data.table::setnames(dist, station_col, "station")
  data.table::setnames(dist, dist_geo_col, "geo_id")
  data.table::setnames(census, census_geo_col, "geo_id")
  data.table::setnames(census, edu_col, "education")
  data.table::setnames(census, weight_col, "weight")
  
  dist[, station := as.character(station)]
  dist[, geo_id := as.character(geo_id)]
  census[, geo_id := as.character(geo_id)]
  
  census <- census[
    !is.na(geo_id) &
      !is.na(education) &
      !is.na(weight) &
      weight > 0
  ]
  
  census_geo <- census[
    ,
    .(
      education_mean = stats::weighted.mean(
        education,
        weight,
        na.rm = TRUE
      ),
      population = sum(weight, na.rm = TRUE)
    ),
    by = geo_id
  ]
  
  census_geo <- census_geo[
    !is.na(education_mean) &
      !is.na(population) &
      population > 0
  ]
  
  census_geo[, rank_edu := data.table::frank(
    education_mean,
    ties.method = "average"
  )]
  
  census_geo[, edu_quintile := ceiling(5 * rank_edu / .N)]
  census_geo[edu_quintile < 1, edu_quintile := 1L]
  census_geo[edu_quintile > 5, edu_quintile := 5L]
  
  nearest <- dist[
    !is.na(station) &
      !is.na(geo_id) &
      !is.na(get(dist_col))
  ]
  
  nearest <- nearest[
    order(get(dist_col)),
    .SD[1L],
    by = station
  ]
  
  nearest <- nearest[, .(station, geo_id)]

  # Census-arbitrated id repair (CDMX "9002" vs "09002") -- see @details.
  nearest[, geo_id := reconcile_geo_ids(geo_id, census_geo$geo_id,
                                        label = basename(census_file))]

  census_q <- census_geo[
    edu_quintile %in% 1:5,
    .(geo_id, quintile = edu_quintile)
  ]
  
  out <- merge(
    nearest,
    census_q,
    by = "geo_id",
    all.x = FALSE,
    all.y = FALSE
  )
  
  unique(out[quintile %in% 1:5, .(station, quintile)])
}


# --------------------------------------------------------------------------------------------
# Function: station_reading_counts
#
#' @param pollution_dir string; hive-partitioned Arrow dataset of cleaned hourly readings.
#' @param pollutants    character; pollutants to count.
#' @param year          integer; calendar year of the readings, taken from datetime.
#' @param mem_gb        numeric; DuckDB memory ceiling in GB. Default 8.
#
#' @return Long data.table, one row per station and pollutant: n_rows (stored
#          station-hours), n_available (non-missing cleaned readings), n_reported (finite
#          readings before cleaning; NA when the panel has no <pollutant>_original column)
#          and n_removed (reported readings that cleaning set to missing). Reads files
#          without writing or modifying them.
#
#' @details
#   The cleaned panels hold one row per station and calendar hour, so n_rows covers the
#   whole year. screen_pollution_quality() keeps each reading as reported in
#   <pollutant>_original; a reported reading that is missing after cleaning was removed by
#   the gross-value screen or by the statistical outlier procedure.
#
#' @Written_by : Marcos Paulo
#' @Updated_on : November 2026
# --------------------------------------------------------------------------------------------
station_reading_counts <- function(pollution_dir, pollutants, year, mem_gb = 8) {
  if (!dir.exists(pollution_dir)) stop("Pollution directory not found: ", pollution_dir)

  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE), add = TRUE)
  DBI::dbExecute(con, sprintf("PRAGMA memory_limit='%dGB';", as.integer(mem_gb)))

  glob <- panel_parquet_files(pollution_dir)
  DBI::dbExecute(con, paste0(
    "CREATE VIEW pollution_raw AS SELECT * FROM read_parquet(",
    glob, ", hive_partitioning = true);"
  ))

  cols <- DBI::dbGetQuery(con, "PRAGMA table_info('pollution_raw');")$name
  cols_lower <- tolower(cols)
  station_col <- cols[match(TRUE, cols_lower %in% c(
    "station", "station_id", "id_station", "station_code", "codigo_estacion"))]
  datetime_col <- cols[match(TRUE, cols_lower == "datetime")]
  if (is.na(station_col) || is.na(datetime_col)) {
    stop("No station or datetime column in ", pollution_dir)
  }

  present <- pollutants[pollutants %in% cols_lower]
  if (!length(present)) stop("No pollutant columns found in ", pollution_dir)

  # One available, reported and removed count per pollutant; NULL is a missing reading.
  sql_cols <- vapply(present, function(p) {
    value <- paste0('"', cols[match(p, cols_lower)], '"')
    original <- cols[match(paste0(p, "_original"), cols_lower)]
    reported <- if (is.na(original)) "NULL" else
      sprintf('SUM(CASE WHEN isfinite("%s") THEN 1 ELSE 0 END)', original)
    removed <- if (is.na(original)) "NULL" else
      sprintf('SUM(CASE WHEN isfinite("%s") AND %s IS NULL THEN 1 ELSE 0 END)',
              original, value)
    sprintf("COUNT(%s) AS %s_available, %s AS %s_reported, %s AS %s_removed",
            value, p, reported, p, removed, p)
  }, character(1))

  wide <- data.table::as.data.table(DBI::dbGetQuery(con, sprintf(paste0(
    'SELECT CAST("%s" AS VARCHAR) AS station, COUNT(*) AS n_rows, %s ',
    'FROM pollution_raw WHERE EXTRACT(year FROM "%s") = %d GROUP BY 1;'),
    station_col, paste(sql_cols, collapse = ", "), datetime_col, as.integer(year))))

  data.table::rbindlist(lapply(present, function(p) {
    wide[, .(station, pollutant = p, n_rows,
             n_available = as.numeric(get(paste0(p, "_available"))),
             n_reported  = as.numeric(get(paste0(p, "_reported"))),
             n_removed   = as.numeric(get(paste0(p, "_removed"))))]
  }))
}


# --------------------------------------------------------------------------------------------
# Function: education_group_shares
#
#' @param station_shares data.table; one row per station and pollutant with numerator,
#                        denominator and reporting (logical: the station measures it).
#' @param method         "idw" or "nearest_unit"; see @details.
#' @param dist_pq        string; geo-to-station distance matrix.
#' @param census_file    string; individual census file for the city.
#' @param geo_id_col     string; geographic identifier column in the census.
#' @param group_of_level integer; idw only: the group of each education level, lowest
#                        level first (education_group5_of_level).
#' @param buffer_km      numeric; idw only: radius around each unit's representative point.
#' @param distance_power numeric; idw only: weights are 1 / distance ^ distance_power.
#
#' @return data.table with pollutant, group, value and total_obs, ordered by pollutant
#          (as first listed) and group. group is the education group for "idw" and the
#          unit education quintile for "nearest_unit". Reads files without writing them.
#
#' @details
#   Both methods use only the stations reporting the pollutant in the year (reporting),
#   the stations counted in the manuscript's station table (count_stations_reporting()).
#   Stations in the panel that never measure the pollutant would otherwise count as
#   missing every hour.
#
#   "idw", the paper's method: each station reporting the pollutant has its own share,
#   numerator / denominator. Each census unit averages the shares of the reporting
#   stations within buffer_km, weighted by 1 / distance ^ distance_power; zero distances
#   are excluded, as in aggregate_idw_exposure(). Every adult (25+) takes the share of
#   the unit of residence and is grouped by mapping the census edu_level through
#   group_of_level, the grouping of the exposure analysis. value is the
#   person-weighted mean share of the adults whose unit has a share, and total_obs is the
#   number of those person records. Units with no reporting station within the buffer
#   have no share.
#
#   "nearest_unit" (station-level grouping): each station takes the education quintile of
#   nearest census unit (station_education_quintile(): units in five equal-count bins by
#   mean schooling). A quintile's value pools its stations, sum(numerator) /
#   sum(denominator), and total_obs is sum(denominator). Quintiles with no reporting
#   station are dropped.
#
#' @Written_by : Marcos Paulo
#' @Updated_on : November 2026
# --------------------------------------------------------------------------------------------
education_group_shares <- function(station_shares, method = c("idw", "nearest_unit"),
                                   dist_pq, census_file, geo_id_col,
                                   group_of_level = NULL,
                                   buffer_km = 3, distance_power = 1) {
  method <- match.arg(method)
  pollutant_order <- unique(station_shares$pollutant)

  # Keep the stations reporting each pollutant in the year.
  station_shares <- station_shares[reporting & denominator > 0]

  if (method == "nearest_unit") {
    station_q <- station_education_quintile(dist_pq = dist_pq, census_file = census_file,
                                            geo_id_col = geo_id_col)
    if (nrow(station_q) == 0L) stop("No station-quintile matches for ", census_file)
    joined <- merge(station_shares, station_q, by = "station", allow.cartesian = TRUE)
    out <- joined[, .(value = sum(numerator) / sum(denominator),
                      total_obs = sum(denominator)), by = .(pollutant, group = quintile)]
  } else {
    dist <- data.table::as.data.table(arrow::read_parquet(dist_pq))
    data.table::setnames(dist, c(
      find_col(dist, c("station", "station_id", "id_station", "station_code",
                       "codigo_estacion"), dist_pq),
      find_col(dist, c("geo_id", geo_id_col, "GEO_ID", "CVE_MUN", "CUT",
                       "code_weighting"), dist_pq),
      find_col(dist, c("distance_km", "dist_km", "distance", "dist"), dist_pq)),
      c("station", "geo_id", "distance"))

    # Adults with positive weights, grouped by education.
    census <- data.table::as.data.table(arrow::read_parquet(census_file,
      col_select = tidyselect::all_of(c(geo_id_col, "adult", "person_weight",
                                        "edu_level"))))
    data.table::setnames(census, geo_id_col, "geo_id")
    census <- census[adult == 1 & !is.na(person_weight) & person_weight > 0]
    census[, geo_id := as.character(geo_id)]
    census[, group := group_of_level[edu_level]]

    # Inverse-distance weights for positive distances within the buffer.
    pairs <- dist[!is.na(distance) & distance > 0 & distance <= buffer_km,
                  .(station = as.character(station), geo_id = as.character(geo_id),
                    w = 1 / distance ^ distance_power)]
    pairs[, geo_id := reconcile_geo_ids(geo_id, census$geo_id,
                                        label = basename(census_file))]

    # Each unit averages the shares of its reporting stations.
    shares <- station_shares[, .(station, pollutant, share = numerator / denominator)]
    unit <- merge(pairs, shares, by = "station", allow.cartesian = TRUE)[
      , .(share = sum(w * share) / sum(w)), by = .(geo_id, pollutant)]

    # Adults take their unit's share.
    persons <- merge(census[!is.na(group), .(geo_id, group, weight = person_weight)],
                     unit, by = "geo_id", allow.cartesian = TRUE)
    out <- persons[, .(value = sum(weight * share) / sum(weight),
                       total_obs = as.numeric(.N)), by = .(pollutant, group)]
  }

  out[, group := as.numeric(group)]
  out[, pollutant := factor(pollutant, levels = pollutant_order)]
  data.table::setorder(out, pollutant, group)
  out[, pollutant := as.character(pollutant)]
  out[]
}


# --------------------------------------------------------------------------------------------
# Function: compute_missing_by_group
#
#' @param city           string; display name for the output row.
#' @param city_order     integer; row order in the final table.
#' @param pollution_dir  string; hive-partitioned Arrow dataset of cleaned hourly readings.
#' @param dist_pq        string; geo-to-station distance matrix.
#' @param census_file    string; individual census file for the city.
#' @param geo_id_col     string; geographic identifier column in the census.
#' @param pollutants     character; pollutants to report.
#' @param year           integer; year to restrict to.
#' @param report         string; "available" or "missing" shares.
#' @param method         "idw" or "nearest_unit"; see education_group_shares().
#' @param group_of_level integer; idw only: the group of each education level.
#' @param buffer_km      numeric; idw only: radius around each unit's representative point.
#' @param distance_power numeric; idw only: inverse-distance exponent.
#' @param mem_gb         numeric; DuckDB memory ceiling in GB. Default 8.
#
#' @return Long data.table with pollutant, group, value, total_obs, city, city_order,
#          year and statistic. Reads files without writing or modifying them.
#
#' @details
#   Counts each station's stored and non-missing readings with station_reading_counts(),
#   then groups them by education with education_group_shares(): by adult education
#   group for "idw", the paper's method, and by unit education quintile for
#   "nearest_unit". This describes coverage, not exposure-estimate uncertainty.
#
#' @Written_by : Marcos Paulo
#' @Updated_on : November 2026
# --------------------------------------------------------------------------------------------
compute_missing_by_group <- function(city, city_order, pollution_dir, dist_pq,
                                     census_file, geo_id_col, pollutants, year,
                                     report, method = "idw", group_of_level = NULL,
                                     buffer_km = 3, distance_power = 1, mem_gb = 8) {
  counts <- station_reading_counts(pollution_dir = pollution_dir, pollutants = pollutants,
                                   year = year, mem_gb = mem_gb)

  # Available or missing readings over every stored station-hour.
  counts[, `:=`(numerator = if (report == "missing") n_rows - n_available else n_available,
                denominator = n_rows, reporting = n_available > 0)]

  out <- education_group_shares(station_shares = counts, method = method,
                                dist_pq = dist_pq, census_file = census_file,
                                geo_id_col = geo_id_col,
                                group_of_level = group_of_level,
                                buffer_km = buffer_km, distance_power = distance_power)
  out[, `:=`(city = city, city_order = city_order, year = year, statistic = report)]

  message("[missing by group] ", city, " done.")
  out[]
}


# --------------------------------------------------------------------------------------------
# Function: compute_cleaning_removals_by_group
#
#' @param city,city_order,pollution_dir,dist_pq,census_file,geo_id_col,pollutants,year
#                        As in compute_missing_by_group().
#' @param method,group_of_level,buffer_km,distance_power As in
#                        compute_missing_by_group().
#' @param mem_gb         numeric; DuckDB memory ceiling in GB. Default 8.
#
#' @return Long data.table with the columns of compute_missing_by_group(); value is
#          the share of reported readings that cleaning removed and statistic is
#          "removed_by_cleaning". Reads files without writing or modifying them.
#
#' @details
#   Supplements the availability table: it asks whether cleaning, rather than reporting,
#   removes more readings in some education groups. Removed readings are the finite
#   reported values (<pollutant>_original) that are missing after the gross-value screen
#   and the statistical outlier procedure (station_reading_counts()). Stations reporting a
#   pollutant are those with at least one reported reading; the grouping is the same as
#   in compute_missing_by_group().
#
#' @Written_by : Marcos Paulo
#' @Updated_on : November 2026
# --------------------------------------------------------------------------------------------
compute_cleaning_removals_by_group <- function(city, city_order, pollution_dir, dist_pq,
                                               census_file, geo_id_col, pollutants,
                                               year, method = "idw",
                                               group_of_level = NULL,
                                               buffer_km = 3, distance_power = 1,
                                               mem_gb = 8) {
  counts <- station_reading_counts(pollution_dir = pollution_dir, pollutants = pollutants,
                                   year = year, mem_gb = mem_gb)
  if (anyNA(counts$n_reported)) {
    stop("The panel keeps no reported readings (<pollutant>_original): ", pollution_dir)
  }

  # Removed readings over reported readings.
  counts[, `:=`(numerator = n_removed, denominator = n_reported,
                reporting = n_reported > 0)]

  out <- education_group_shares(station_shares = counts, method = method,
                                dist_pq = dist_pq, census_file = census_file,
                                geo_id_col = geo_id_col,
                                group_of_level = group_of_level,
                                buffer_km = buffer_km, distance_power = distance_power)
  out[, `:=`(city = city, city_order = city_order, year = year,
             statistic = "removed_by_cleaning")]
  out[]
}


# --------------------------------------------------------------------------------------------
# Function: compute_distance_band_summary
#
#' @param dist_pq     string; path to the geo-to-station distance matrix.
#' @param census_path string; path to the city's individual census Parquet file.
#' @param area_dt     data.table; one row per geographic unit with geo_id and area_km2.
#' @param city        string; display name stamped on every output row.
#' @param unit_label  string; what one geographic unit is, e.g. "municipalities".
#' @param share_vars  named character; label -> 0/1 column averaged over non-missing values.
#' @param mean_vars   named character; label -> column averaged over non-missing values.
#' @param adult_share_vars named character; label -> 0/1 column averaged over the adults
#                    (adult_col == 1) with non-missing values, e.g. band_education_shares.
#                    Default none.
#' @param adult_col   string; the 0/1 adult (25+) column. Default "adult".
#' @param educ_col    string; years-of-schooling column. Default "educ_years".
#' @param radii_km    numeric vector; the bands to report. Default c(1, 3, 5, 10, 20).
#
#' @return  long data.table with columns city, band, statistic, value and value_label:
#           one row per statistic per band, plus the "All" band covering every census unit
#           with positive, non-missing weights. Reads the specified files; writes no output.
#
#' @details
#   Describes who lives near a monitoring station. A unit joins a band when the distance
#   from its representative point to the nearest station is within that radius, so the
#   bands are nested. "All" includes census units without a matched station distance.
#   Population totals, shares and means use person_weight; missing values are excluded
#   separately for each share or mean. The population covers all ages, not the 25+ subset
#   used for exposure estimation, except for adult_share_vars: those shares describe the
#   adults who report the variable, the population of the socioeconomic groups. For the
#   six education bands they sum to 1 in every band and do not count children's schooling,
#   which the censuses record differently (Sao Paulo leaves under-25 students missing).
#   Geographic-unit counts and the mean unit density are unweighted; schooling ranges
#   describe the units' weighted mean education.
#
#   Two density rows, because they answer different questions: the total density divides
#   the band's population by its total land area, while the average density is the mean of
#   the units' own densities and so reflects how concentrated the typical unit is. The
#   published version of this table computed the second as total population times the mean
#   of 1/area, which is not a density and grows with the number of units; this returns
#   mean(population / area).
#
#' @Written_on : August 2026
#' @Written_by : Marcos Paulo
#' @Updated_on : November 2026
# --------------------------------------------------------------------------------------------
compute_distance_band_summary <- function(dist_pq, census_path, area_dt, city,
                                          unit_label, share_vars, mean_vars,
                                          adult_share_vars = character(),
                                          adult_col = "adult",
                                          educ_col = "educ_years",
                                          radii_km = c(1, 3, 5, 10, 20)) {

  adult_cols <- if (length(adult_share_vars)) c(adult_col, unname(adult_share_vars))
  keep_cols  <- unique(c("geo_id", "person_weight", educ_col,
                         unname(share_vars), unname(mean_vars), adult_cols))

  census <- data.table::as.data.table(
    arrow::read_parquet(census_path, col_select = dplyr::all_of(keep_cols)))
  census[, geo_id := safe_chr(geo_id)]
  census <- census[!is.na(person_weight) & person_weight > 0]

  dist <- data.table::as.data.table(arrow::read_parquet(dist_pq))
  dist[, geo_id := safe_chr(geo_id)]

  # One distance per unit: how far its residents are from any monitoring at all.
  nearest <- dist[!is.na(distance_km),
                  .(distance_nearest_km = min(distance_km)), by = geo_id]
  nearest[, geo_id := reconcile_geo_ids(geo_id, census$geo_id, label = city)]

  # Unit-level aggregates, computed once and then subset per band.
  unit <- census[, .(population = sum(person_weight),
                     educ_weight = sum(person_weight[!is.na(get(educ_col))]),
                     educ_sum = sum(person_weight * get(educ_col), na.rm = TRUE)),
                 by = geo_id]
  unit[, education_mean := data.table::fifelse(educ_weight > 0,
                                               educ_sum / educ_weight, NA_real_)]

  unit <- merge(unit, nearest, by = "geo_id", all.x = TRUE)
  unit <- merge(unit, area_dt, by = "geo_id", all.x = TRUE)

  out <- vector("list", length(radii_km) + 1L)
  bands <- c("All", paste0("Within ", radii_km, " km"))
  total_population <- sum(unit$population)

  for (i in seq_along(bands)) {
    ids <- if (i == 1L) unit$geo_id else
      unit[!is.na(distance_nearest_km) & distance_nearest_km <= radii_km[i - 1L], geo_id]

    unit_i <- unit[geo_id %in% ids]
    ppl_i  <- census[geo_id %in% ids]

    rows <- data.table::data.table(
      statistic = c(paste("Number of", unit_label), "Population"),
      value     = c(nrow(unit_i), sum(unit_i$population)))

    # Counts are whole units; the population also carries its share of the metro total.
    # The percent sign is left unescaped here and escaped by the LaTeX writer.
    rows[, value_label := format(round(value), big.mark = ",", trim = TRUE)]
    rows[statistic == "Population",
         value_label := sprintf("%s (%.2f%%)", value_label,
                                100 * value / total_population)]

    for (lab in names(share_vars)) {
      col <- share_vars[[lab]]
      rows <- rbind(rows, data.table::data.table(
        statistic = lab,
        value = stats::weighted.mean(ppl_i[[col]], ppl_i$person_weight, na.rm = TRUE),
        value_label = NA_character_), fill = TRUE)
    }

    for (lab in names(mean_vars)) {
      col <- mean_vars[[lab]]
      ok  <- !is.na(ppl_i[[col]])
      rows <- rbind(rows, data.table::data.table(
        statistic = lab,
        value = stats::weighted.mean(ppl_i[[col]][ok], ppl_i$person_weight[ok]),
        value_label = NA_character_), fill = TRUE)
    }

    # Shares among the adults who report each variable; see @details.
    adults_i <- if (length(adult_share_vars)) ppl_i[get(adult_col) %in% 1] else ppl_i[0]
    for (lab in names(adult_share_vars)) {
      col <- adult_share_vars[[lab]]
      ok  <- !is.na(adults_i[[col]])
      rows <- rbind(rows, data.table::data.table(
        statistic = lab,
        value = stats::weighted.mean(adults_i[[col]][ok], adults_i$person_weight[ok]),
        value_label = NA_character_), fill = TRUE)
    }

    edu_range <- range(unit_i$education_mean, na.rm = TRUE)
    area_sum  <- sum(unit_i$area_km2, na.rm = TRUE)
    dens_unit <- unit_i[!is.na(area_km2) & area_km2 > 0, population / area_km2]

    rows <- rbind(rows, data.table::data.table(
      statistic = c("Range years of schooling",
                    "Total population density (pop/km2)",
                    "Average population density (pop/km2)"),
      value = c(NA_real_, sum(unit_i$population) / area_sum, mean(dens_unit)),
      value_label = c(sprintf("[%.3f, %.3f]", edu_range[1], edu_range[2]),
                      NA_character_, NA_character_)), fill = TRUE)

    rows[, band := bands[i]]
    out[[i]] <- rows
  }

  res <- data.table::rbindlist(out)
  res[, city := city]
  res[is.na(value_label), value_label := format(round(value, 3), big.mark = ",",
                                                trim = TRUE)]

  res[, .(city, band, statistic, value, value_label)]
}
