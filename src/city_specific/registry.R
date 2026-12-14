# ======================================================================================
# IDB: Air monitoring — Registry module
# ======================================================================================
#' @Goal   : register + retrieve city modules (cfg + functions)
#' @Date   : Aug 2025
#' @Author : Marcos Paulo
# ======================================================================================

if (!exists(".city_registry", inherits = FALSE)) {
  .city_registry <- new.env(parent = emptyenv())
}

# --------------------------------------------------------------------------------------
# Function: register_city
#
#' @param id       Stable lowercase city slug.
#' @param cfg      City configuration containing download and derived-output roots.
#' @param download Optional acquisition entry point; processing never calls it.
#' @param process  Complete processing wrapper with the common argument contract.
#' @return TRUE invisibly after a validated, unique registration.
#' @details Validates the city slug, required path keys, and `process` argument contract
#   before storing the module in `.city_registry`, rejecting duplicate registrations.
# --------------------------------------------------------------------------------------
register_city <- function(id, cfg, download = NULL, process) {
  stopifnot(is.character(id), length(id) == 1L, !is.na(id), nzchar(id),
            is.list(cfg), is.function(process),
            is.null(download) || is.function(download))
  if (!grepl("^[a-z][a-z0-9_]*$", id) ||
      !all(c("dl_dir", "out_dir") %in% names(cfg)) ||
      !identical(names(formals(process)), c("cfg", "steps", "inputs", "quiet"))) {
    stop("Invalid city configuration or processing interface: ", id)
  }
  if (exists(id, envir = .city_registry, inherits = FALSE)) {
    stop("City already registered: ", id)
  }
  .city_registry[[id]] <- list(
    cfg       = cfg,
    download  = download,
    process   = process
  )
  invisible(TRUE)
}

# --------------------------------------------------------------------------------------
# Function: get_city
#
#' @param id Registered city slug.
#' @return Configuration and supported functions; unknown slugs fail explicitly.
#' @details Looks up one registered city entry in `.city_registry`, throwing an error
#   if the slug is unknown rather than returning NULL silently.
# --------------------------------------------------------------------------------------
get_city <- function(id) {
  stopifnot(is.character(id), length(id) == 1L, !is.na(id))
  mod <- .city_registry[[id]]
  if (is.null(mod)) stop("Unknown city: ", id)
  mod
}

# --------------------------------------------------------------------------------------
# Function: list_cities
#
#' @return Sorted registered city slugs.
#' @details Lists all city slugs currently registered in `.city_registry` in
#   alphabetical order.
# --------------------------------------------------------------------------------------
list_cities <- function() {
  sort(ls(.city_registry))
}

# --------------------------------------------------------------------------------------
# Function: city_cfg
#
#' @param id Registered city slug.
#' @return City configuration without performing acquisition or processing.
#' @details Convenience accessor returning the registered `cfg` list for `id`.
# --------------------------------------------------------------------------------------
city_cfg <- function(id) {
  get_city(id)$cfg
}

# --------------------------------------------------------------------------------------
# Function: city_download
#
#' @param id  Registered city slug.
#' @param ... Arguments for the separate acquisition wrapper.
#' @return Acquisition result; an unsupported capability raises an error.
#' @details Convenience dispatcher invoking the city's registered acquisition wrapper;
#   processing scripts never call this function.
# --------------------------------------------------------------------------------------
city_download <- function(id, ...) {
  mod <- get_city(id)
  if (is.null(mod$download)) stop("No acquisition wrapper registered for: ", id)
  mod$download(cfg = mod$cfg, ...)
}

# --------------------------------------------------------------------------------------
# Function: city_process
#
#' @param id     Registered city slug.
#' @param steps  Processing stages; prerequisites run first.
#' @param inputs Named stage lists of preserved files or source directories.
#' @param quiet  Suppress progress messages.
#' @return Named stage lists of all owned output paths.
#' @details Convenience dispatcher calling the city's registered `process` wrapper with
#   its stored configuration; reader-facing recipes expose individual stages directly.
# --------------------------------------------------------------------------------------
city_process <- function(id, steps = c("geography", "stations_filter",
                                     "pollution_parquet", "census"),
                         inputs = NULL, quiet = FALSE) {
  mod <- get_city(id)
  mod$process(cfg = mod$cfg, steps = steps, inputs = inputs, quiet = quiet)
}

# --------------------------------------------------------------------------------------
# Function: load_city_modules
#
#' @param envir Environment receiving reusable functions and configurations.
#' @return Loaded city slugs invisibly; no acquisition or processing is executed.
#' @details Sources shared geographic and city-preparation helpers plus each unregistered
#   city module into `envir` so scripts and targets share one registry definition.
# --------------------------------------------------------------------------------------
load_city_modules <- function(envir = parent.frame()) {
  sys.source(here::here("src", "general_utilities", "process_data", "geo_ids.R"), envir)
  sys.source(here::here("src", "city_specific", "processing.R"), envir = envir)
  sys.source(here::here("src", "city_specific", "preparation.R"), envir = envir)
  for (id in c("bogota", "cdmx", "santiago", "sao_paulo")) {
    if (!id %in% list_cities()) {
      sys.source(here::here("src", "city_specific", paste0(id, ".R")), envir)
    }
  }
  invisible(list_cities())
}
