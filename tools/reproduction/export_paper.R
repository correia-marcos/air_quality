# ========================================================================================
# IDB: Air monitoring
# ========================================================================================
#' @Goal: Export exactly the manifest-selected manuscript artifacts from a verified run.
#' @Description: Validate all paths, confirm the source run passed isolated verification
# (`reproduction_verified: true`) unless `--allow-unverified` is given, then copy and
# verify SHA-256 checksums. With `--source`, artifacts come from a verified run folder
# (`data/verification/<run>`); omitting `--source` targets local `results/` (allowed only
# with `--dry-run` or `--allow-unverified`).
#' @Summary:
#   I. Settings and inputs.
#   II. Validate and export.
#   III. Report.
#' @Date: December 2026
#' @Author: Marcos Paulo (implementation assisted by Codex)
# ========================================================================================

# ========================================================================================
# I: Settings and inputs
# ========================================================================================
source(here::here("src", "general_utilities", "paper_export.R"))
args <- commandArgs(trailingOnly = TRUE)
if ("--help" %in% args) {
  cat(paste0("Rscript tools/reproduction/export_paper.R --destination DIR ",
             "[--source RUN_DIR] [--dry-run] [--overwrite] [--allow-unverified]\n"))
  quit(status = 0L)
}
position <- match("--destination", args)
if (is.na(position) || position == length(args)) stop("Supply --destination DIR.")
destination <- args[position + 1L]
# The artifacts' root: a verified run folder (--source) or this repository's local tree.
source_at <- match("--source", args)
if (!is.na(source_at) && source_at == length(args)) stop("Supply --source RUN_DIR.")
has_source <- !is.na(source_at)
source_root <- if (has_source) args[source_at + 1L] else here::here()
remaining <- args[-c(position, position + 1L,
                     if (has_source) c(source_at, source_at + 1L))]
allowed_flags <- c("--dry-run", "--overwrite", "--allow-unverified")
if (any(!remaining %in% allowed_flags)) stop("Unknown export argument.")
dry_run <- "--dry-run" %in% args
overwrite <- "--overwrite" %in% args
allow_unverified <- "--allow-unverified" %in% args
manifest <- artifact_manifest(here::here("config", "paper_artifacts.csv"))

# ========================================================================================
# II: Validate and export
# ========================================================================================
verification <- NULL
verification_note <- NULL
if (!dry_run && !allow_unverified) {
  if (!has_source) {
    stop("Refusing to export unverified local results/. Pass --source ",
         "data/verification/<verified-run> from a passing verify.R --full run, ",
         "or --allow-unverified to intentionally export a working draft.",
         call. = FALSE)
  }
  verification <- require_verified_export_source(source_root, manifest)
} else if (dry_run) {
  verification <- tryCatch({
    if (!has_source) stop("local working tree (no --source verified run)", call. = FALSE)
    require_verified_export_source(source_root, manifest)
  }, error = function(e) {
    verification_note <<- conditionMessage(e)
    NULL
  })
} else if (allow_unverified) {
  cat("WARNING: --allow-unverified set; exporting artifacts outside a verified",
      "baseline run.\n")
}

plan <- export_paper_artifacts(manifest, source_root, destination,
                               dry_run = dry_run,
                               overwrite = overwrite,
                               code_root = here::here())

# ========================================================================================
# III: Report
# ========================================================================================
print(plan[, c("source_path", "paper_path", "sha256")], row.names = FALSE)
cat(if (dry_run) "Validated" else "Exported", nrow(plan), "artifacts from",
    normalizePath(source_root), "\n")
if (!is.null(verification)) {
  cat("Verification status: verified (revision ", verification$revision,
      ", outputs inventory checked: ", verification$outputs_checked, ")\n", sep = "")
} else if (dry_run && !is.null(verification_note)) {
  cat("Verification status: UNVERIFIED (", verification_note, ")\n", sep = "")
  cat("Non-dry-run export will refuse without a verified --source run",
      "(or --allow-unverified).\n")
}
