# ========================================================================================
# IDB: Air monitoring — plot-layer data recording
# ========================================================================================
#' @Goal: Record the built data behind every ggplot figure as a comparable Parquet table.
#
#' @Description: Extracts the built layer data of a ggplot (or nested list of ggplots) so
#   verification can compare plotted values directly against a reviewed baseline, while
#   visual rendering is reviewed separately by page images.
#
#' @Summary:
#   1. write_plot_layers
#
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ----------------------------------------------------------------------------------------
# Function: write_plot_layers
#
#' @param plots One ggplot, or a list of them nested to any depth, as a plot target
#   returns it.
#' @param file  Parquet file to write.
#' @return The file path, invisibly. Writes one row per drawn row of every layer of every
#   plot: `plot` (its path in the list, such as `ci_edu/<name>.pdf`; empty when `plots`
#   is a single ggplot), `layer`, `geom` and `row`, then the layer's built columns.
#' @details
#   ggplot2::ggplot_build() computes the numbers a figure draws: stat output such as
#   densities and fitted lines, positions and mapped aesthetics. Since ggplot2 4.0 default
#   sizes and colours come from the active theme, so call this after set_paper_theme(),
#   as the figure writers do before ggsave(). Built columns are made comparable as
#   Parquet: PANEL becomes an integer, discrete positions plain doubles, other factors
#   text, and a geometry column its SHA-256 per feature, the rule
#   compare_registered_artifact() applies to GeoPackages, plus each feature's bounding
#   box (`geometry_xmin` ... `geometry_ymax`; ggplot's own `xmin` ... `ymax` hold the
#   layer's), which shows how far a feature moved when its hash differs. Colours stay
#   as hex text and compare exactly. A colour from a continuous scale (the ridge fills) is
#   an 8-bit sample of its value, so a rerun changes it only if a value lies within about
#   1e-11 of a rounding boundary of a channel. Within a layer, rows are sorted on every
#   column, exact ones first, and numbered, so `plot;layer;row` is a unique key that does
#   not depend on the input's row order. Layers are stacked with
#   data.table::rbindlist(fill = TRUE), which gives a column that changes type between
#   layers its widest type. A cowplot grid holds its panels as images, so only their
#   positions are recorded.
# ----------------------------------------------------------------------------------------
write_plot_layers <- function(plots, file) {
  flatten <- function(x, path) {
    if (inherits(x, "ggplot")) return(stats::setNames(list(x), path))
    if (is.null(x)) return(list())
    if (!is.list(x) || is.data.frame(x)) stop("Not a ggplot or a list of them: ", path)
    labels <- if (is.null(names(x))) as.character(seq_along(x)) else names(x)
    paths <- if (nzchar(path)) paste(path, labels, sep = "/") else labels
    do.call(c, lapply(seq_along(x), function(i) flatten(x[[i]], paths[i])))
  }
  plot_list <- flatten(plots, "")

  layers <- list()
  for (i in seq_along(plot_list)) {
    built <- ggplot2::ggplot_build(plot_list[[i]])
    for (j in seq_along(built$data)) {
      layer <- as.data.frame(built$data[[j]])
      for (column in names(layer)) {
        value <- layer[[column]]
        if (inherits(value, "sfc")) {
          box <- vapply(value, function(feature) as.numeric(sf::st_bbox(feature)),
                        numeric(4))
          sides <- paste0(column, c("_xmin", "_ymin", "_xmax", "_ymax"))
          for (k in 1:4) layer[[sides[k]]] <- box[k, ]
          layer[[paste0(column, "_sha256")]] <- vapply(sf::st_as_binary(value),
            digest::digest, character(1), algo = "sha256", serialize = FALSE)
          layer[[column]] <- NULL
        } else if (column == "PANEL") {
          layer[[column]] <- as.integer(value)
        } else if (inherits(value, "mapped_discrete")) {
          layer[[column]] <- as.numeric(unclass(value))
        } else if (is.factor(value)) {
          layer[[column]] <- as.character(value)
        } else if (is.list(value) || is.object(value)) {
          stop("Cannot record layer column ", column, " of ", names(plot_list)[i])
        }
      }

      # Sort on the exact columns first, then the doubles; see @details.
      layer <- data.table::as.data.table(layer)
      exact <- names(layer)[!vapply(layer, is.double, logical(1))]
      data.table::setorderv(layer, c(exact, setdiff(names(layer), exact)), na.last = TRUE)
      layers[[length(layers) + 1L]] <- cbind(
        data.table::data.table(
          plot  = names(plot_list)[i],
          layer = j,
          geom  = class(plot_list[[i]]$layers[[j]]$geom)[1],
          row   = seq_len(nrow(layer))),
        layer)
    }
  }

  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(data.table::rbindlist(layers, use.names = TRUE, fill = TRUE), file)
  invisible(file)
}
