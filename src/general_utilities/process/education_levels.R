# ==========================================================================================
# IDB: Air monitoring — education levels of the harmonized censuses
# ==========================================================================================
#' @Goal: Cut completed years of schooling into the six harmonized education levels.
#' @Description: Each census module codes its source variables into completed years of
#   schooling under the paper's rule (12 secondary, 17 bachelor's, 19 master's, 23
#   doctorate). This function then assigns the six levels with one set of cut points for
#   every city, so the census files carry the levels that every later stage groups.
#' @Summary:
#   1. assign_education_levels
#' @Date: November 2026
#' @Author: Marcos Paulo
# ==========================================================================================

# ------------------------------------------------------------------------------------------
# Function: assign_education_levels
#
#' @param df        data.frame or data.table of persons with a numeric years column.
#' @param years_col string; completed years of schooling. Default "educ_years".
#
#' @return  df with seven columns added or replaced: the six 0/1 band indicators
#           no_education, high_school_incomplete, high_school_complete,
#           college_incomplete, college_complete and graduate_educ, and the integer
#           level edu_level (1-6). All seven are NA where years_col is NA. A data.table
#           is modified in place; other data frames are returned modified.
#
#' @details
#   The paper harmonizes schooling by completed level: 12 years is secondary completed,
#   17 a bachelor's degree, 19 a master's degree and 23 a doctorate. The levels are:
#     1 None             0 years
#     2 Below secondary  more than 0 and less than 12 (Sao Paulo's 4.5 falls here)
#     3 Secondary        at least 12 and less than 13
#     4 Some tertiary    at least 13 and less than 17: tertiary without a bachelor's
#     5 Bachelor's       at least 17 and less than 18
#     6 Graduate         18 or more: a completed specialization, master's or doctorate
#   Each reporting person falls in exactly one level, so the six band shares of a unit
#   sum to 1. The collapses count the bands; the analysis groupings map edu_level
#   (education_group5_of_level and the other maps in config/analysis_settings.R).
#   Before November 2026 each module wrote its own bands, and Bogota's secondary band
#   was 11-12; the city recodes now place every completed secondary at 12.
#
#' @Written_on : November 2026
#' @Written_by : Marcos Paulo
# ------------------------------------------------------------------------------------------
assign_education_levels <- function(df, years_col = "educ_years") {
  years <- df[[years_col]]
  stopifnot(is.numeric(years), all(years >= 0, na.rm = TRUE))

  # Cut the years at 0, 12, 13, 17 and 18; missing years keep NA
  level <- rep(NA_integer_, length(years))
  level[which(years == 0)]               <- 1L
  level[which(years > 0 & years < 12)]   <- 2L
  level[which(years >= 12 & years < 13)] <- 3L
  level[which(years >= 13 & years < 17)] <- 4L
  level[which(years >= 17 & years < 18)] <- 5L
  level[which(years >= 18)]              <- 6L

  # One 0/1 indicator per level, then the level itself
  bands <- c("no_education", "high_school_incomplete", "high_school_complete",
             "college_incomplete", "college_complete", "graduate_educ")
  values <- c(lapply(seq_along(bands), function(k) as.numeric(level == k)), list(level))
  names(values) <- c(bands, "edu_level")

  for (name in names(values)) {
    if (data.table::is.data.table(df)) {
      data.table::set(df, j = name, value = values[[name]])
    } else {
      df[[name]] <- values[[name]]
    }
  }
  df
}
