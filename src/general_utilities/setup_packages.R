# ============================================================================================
# IDB: Air monitoring — package setup mechanism
# ============================================================================================
#' @Goal: One implementation of "check the project library, then attach".
#
#' @Description: Sourced by each `config_utils_<stage>.R`, which calls `attach_packages()`
#   on its own `pkgs` vector. The mechanism is shared; the package list is declared in
#   each stage config next to the code that uses it. Defines functions only.
#
#' @Summary:
#   I.  ensure_installed — fail loudly, or install, when the project library is incomplete
#   II. attach_packages  — attach quietly
#
#' @Date: August 2026
#' @Author: Marcos Paulo
# ============================================================================================

# --------------------------------------------------------------------------------------------
# Function: ensure_installed
#
#' @param pkgs        character vector of package names the stage needs.
#
#' @return     invisible NULL. Installs anything missing from the project library.
#
#' @Purpose  : Report missing packages clearly before installing into the project library.
#
#' @details    `rnaturalearthhires` is hosted on the rOpenSci r-universe rather than CRAN,
#              so installing it temporarily overrides `repos` and restores it on exit.
#
#' @Written_by: Marcos Paulo
#' @Updated_on: August 2026
# --------------------------------------------------------------------------------------------
ensure_installed <- function(pkgs) {
  miss <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]

  if (!length(miss)) {
    return(invisible(NULL))
  }

  message(
    "Missing packages: ", paste(miss, collapse = ", "),
    ". Run renv::restore() (or install locally with renv::install() then renv::snapshot())."
  )

  if (identical(Sys.getenv("AIR_VERIFY_STRICT"), "1")) {
    stop("Verification cannot install dependencies: ", paste(miss, collapse = ", "))
  }

  old_repos <- getOption("repos")
  on.exit(options(repos = old_repos), add = TRUE)

  if ("rnaturalearthhires" %in% miss) {
    options(repos = c(CRAN = "https://ropensci.r-universe.dev"))
    renv::install("rnaturalearthhires")
    miss <- miss[miss != "rnaturalearthhires"]
  }

  if (length(miss)) {
    options(repos = c(CRAN = "https://cran.rstudio.com/"))
    renv::install(miss)
  }

  invisible(NULL)
}


# --------------------------------------------------------------------------------------------
# Function: attach_packages
#
#' @param pkgs        character vector of package names to attach.
#
#' @return     invisible NULL.
#
#' @Purpose  : Attach a stage's packages quietly without startup banners.
#' @details    Wraps `library()` in `suppressPackageStartupMessages()` so script console
#              output begins with pipeline diagnostics rather than package banners.
#
#' @Written_by: Marcos Paulo
#' @Updated_on: August 2026
# --------------------------------------------------------------------------------------------
attach_packages <- function(pkgs) {
  invisible(lapply(pkgs, function(p) {
    suppressPackageStartupMessages(library(p, character.only = TRUE))
  }))
}
