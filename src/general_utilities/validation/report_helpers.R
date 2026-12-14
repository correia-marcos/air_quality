# ========================================================================================
# IDB: Air monitoring — legacy validation Quarto report helpers
# ========================================================================================
#' @Goal: Support rendering and artifact reading for legacy validation Quarto reports.
#
#' @Description: Attaches installed report dependencies without installing packages, reads
#   optional Parquet comparison tables, formats status badges, and invokes the Quarto CLI
#   with the active R binary to produce self-contained HTML reports.
#
#' @Summary:
#   1. load_validation_report_packages
#   2. read_validation_parquet
#   3. validation_status_badge
#   4. render_validation_report
#
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ----------------------------------------------------------------------------------------
# Function: load_validation_report_packages
#
#' @return NULL invisibly; attaches required installed report packages.
#' @details Fails cleanly if a dependency is missing rather than installing packages
#   during report rendering.
# ----------------------------------------------------------------------------------------
load_validation_report_packages <- function() {
  packages <- c("here", "arrow", "dplyr", "ggplot2", "knitr", "kableExtra",
                "scales", "lubridate", "sf", "leaflet")
  for (package in packages) {
    if (!requireNamespace(package, quietly = TRUE)) {
      stop("Restore the report dependency before rendering: ", package)
    }
    library(package, character.only = TRUE)
  }
  invisible(NULL)
}

# ----------------------------------------------------------------------------------------
# Function: read_validation_parquet
#
#' @param city_dir character; directory holding the city's validation outputs.
#' @param subdir   character; comparison family subfolder within `city_dir`.
#' @param name     character; artifact basename without `.parquet`.
#' @return Data frame when the file exists, otherwise NULL.
#' @details Allows interactive Quarto chunks to mark absent comparison artifacts pending
#   instead of halting report rendering.
# ----------------------------------------------------------------------------------------
read_validation_parquet <- function(city_dir, subdir, name) {
  path <- file.path(city_dir, subdir, paste0(name, ".parquet"))
  if (file.exists(path)) arrow::read_parquet(path) else NULL
}

# ----------------------------------------------------------------------------------------
# Function: validation_status_badge
#
#' @param ok            logical; whether the comparison artifact is present.
#' @param label_ok      character; badge text when `ok` is TRUE.
#' @param label_pending character; badge text when `ok` is FALSE.
#' @return HTML `<span>` string used by the Quarto status table; writes nothing.
#' @details Formats visual completion indicators without modifying comparison tables.
# ----------------------------------------------------------------------------------------
validation_status_badge <- function(ok, label_ok = "Complete",
                                    label_pending = "Pending") {
  color <- if (ok) "#2e7d32" else "#9e9e9e"
  label <- if (ok) label_ok else label_pending
  sprintf(paste0('<span style="background:%s;color:white;padding:2px 8px;',
                 'border-radius:4px;font-size:.85em">%s</span>'), color, label)
}

# ----------------------------------------------------------------------------------------
# Function: render_validation_report
#
#' @param qmd_path  character; path to the report's `.qmd` source file.
#' @param html_dest character; destination path for the rendered self-contained HTML.
#' @param params    named list; report parameters passed via `-P name:value`.
#' @return `html_dest`, invisibly, after verifying the copied HTML checksum.
#' @details Calls the Quarto program directly. The quarto R package is not a project
#   dependency and only wraps the same program. RStudio ships Quarto and puts it on PATH;
#   a terminal needs Quarto installed. QUARTO_R makes the report's R chunks run with this
#   session's R, and so with the project library, not whichever Rscript is first on PATH.
#   No --output or --output-dir: Quarto 1.10 places --output in the working directory
#   while the support files stay beside the .qmd, so the resources are not embedded and
#   the page loses its theme. Rendered beside the .qmd, the HTML embeds them; it is then
#   copied to html_dest, checked, and removed from beside the .qmd.
# ----------------------------------------------------------------------------------------
render_validation_report <- function(qmd_path, html_dest, params) {
  quarto <- Sys.which("quarto")
  if (!nzchar(quarto)) stop("Quarto not found: render from RStudio or install Quarto.")
  param_args <- shQuote(paste0(names(params), ":", unlist(params)))
  args       <- c("render", shQuote(qmd_path), as.vector(rbind("-P", param_args)))
  r_binary   <- shQuote(file.path(R.home("bin"), "Rscript"))
  status     <- system2(quarto, args, env = paste0("QUARTO_R=", r_binary))
  if (status != 0L) stop("quarto render stopped with status ", status, ".")

  # Move the rendered HTML only after an identical copy exists at html_dest.
  html_beside_qmd <- sub("[.]qmd$", ".html", qmd_path)
  if (!file.copy(html_beside_qmd, html_dest, overwrite = TRUE) ||
      tools::md5sum(html_beside_qmd) != tools::md5sum(html_dest)) {
    stop("Validation report copy failed; the render stays at ", html_beside_qmd)
  }
  file.remove(html_beside_qmd)
  invisible(html_dest)
}
