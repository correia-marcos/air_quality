# ============================================================================================
# IDB: Air monitoring
# ============================================================================================
#' @Goal: Export exactly the manifest-selected manuscript artifacts.
#' @Description: Validate all paths, then copy and verify SHA-256 checksums. The artifacts
# come from this repository's results/ or, with --source, from a verified run folder
# (data/verification/<run>), which holds the same results/ tree built in the image.
#' @Summary:
#   I. Settings and inputs.
#   II. Validate and export.
#   III. Report.
#' @Date: September 2026
#' @Author: Marcos Paulo (implementation assisted by Codex)
# ============================================================================================

# ============================================================================================
# I: Settings and inputs
# ============================================================================================
source(here::here("src", "general_utilities", "reproducibility.R"))
args <- commandArgs(trailingOnly = TRUE)
if ("--help" %in% args) {
  cat(paste0("Rscript tools/reproduction/export_paper.R --destination DIR ",
             "[--source RUN_DIR] [--dry-run] [--overwrite]\n"))
  quit(status = 0L)
}
position <- match("--destination", args)
if (is.na(position) || position == length(args)) stop("Supply --destination DIR.")
destination <- args[position + 1L]
# The artifacts' root: this repository, or a verified run folder given by --source
source_at <- match("--source", args)
if (!is.na(source_at) && source_at == length(args)) stop("Supply --source RUN_DIR.")
source_root <- if (is.na(source_at)) here::here() else args[source_at + 1L]
remaining <- args[-c(position, position + 1L,
                     if (!is.na(source_at)) c(source_at, source_at + 1L))]
if (any(!remaining %in% c("--dry-run", "--overwrite"))) stop("Unknown export argument.")
manifest <- artifact_manifest(here::here("config", "paper_artifacts.csv"))

# ============================================================================================
# II: Validate and export
# ============================================================================================
plan <- export_paper_artifacts(manifest, source_root, destination,
                              dry_run = "--dry-run" %in% args,
                              overwrite = "--overwrite" %in% args,
                              code_root = here::here())

# ============================================================================================
# III: Report
# ============================================================================================
print(plan[, c("source_path", "paper_path", "sha256")], row.names = FALSE)
cat(if ("--dry-run" %in% args) "Validated" else "Exported", nrow(plan), "artifacts from",
    normalizePath(source_root), "\n")
