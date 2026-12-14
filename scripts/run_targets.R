# ========================================================================================
# IDB: Air monitoring
# ========================================================================================
#' @Goal: Execute or inspect one stage of the manuscript dependency graph.
#' @Description: Uses an explicit cache and never installs packages or acquires inputs.
# scripts/run_pipeline.R builds everything; this launcher selects a stage or lists what
# would rerun. A stage that is not a manuscript target is looked up in the
# specification-sensitivity graph (_targets_specification.R), which has its own cache.
#' @Summary:
#   I. Settings and arguments.
#   II. Resolve target selection.
#   III. Execute and record metadata.
#' @Date: September 2026
#' @Author: Project contributors
# ========================================================================================

# ========================================================================================
# I: Settings and arguments
# ========================================================================================
# Parse the optional target name and --outdated flag, then check targets is installed
args <- commandArgs(trailingOnly = TRUE)
inspect <- "--outdated" %in% args
args <- setdiff(args, "--outdated")
if (length(args) > 1L) stop("Use run_targets.R [stage] [--outdated]")
if (!requireNamespace("targets", quietly = TRUE)) {
  stop("The targets dependency is unavailable. Restore the project renv library ",
       "before running this graph; no packages were installed.")
}

# ========================================================================================
# II: Resolve target selection
# ========================================================================================
# "all" adds the reported robustness checks and the verification records to the export.
selection <- if (length(args)) args else "paper_export"
if (identical(selection, "all")) {
  selection <- c("paper_export", "robustness", "verification_records")
}
script <- here::here("_targets.R")
store <- Sys.getenv("AIR_TARGETS_STORE", here::here("_targets"))
manifest <- targets::tar_manifest(fields = "name", script = script)
if (!all(selection %in% manifest$name)) {
  script <- here::here("_targets_specification.R")
  store <- Sys.getenv("AIR_TARGETS_SPECIFICATION_STORE",
                      here::here("_targets_specification"))
  manifest <- targets::tar_manifest(fields = "name", script = script)
}
if (!all(selection %in% manifest$name)) stop("Unknown stage: ", selection)
# Embed the selection as a literal: the child R process cannot see this caller's variables.

# ========================================================================================
# III: Execute and record metadata
# ========================================================================================
# List outdated targets or build the requested selection, recording run metadata if set
if (inspect) {
  print(eval(bquote(targets::tar_outdated(names = tidyselect::all_of(.(selection)),
                                         script = .(script), store = .(store)))))
} else {
  old <- Sys.getenv("AIR_VERIFY_STRICT", unset = NA_character_)
  Sys.setenv(AIR_VERIFY_STRICT = "1")
  tryCatch({
    eval(bquote(targets::tar_make(names = tidyselect::all_of(.(selection)),
                                  script = .(script), store = .(store))))
  }, finally = {
    if (is.na(old)) {
      Sys.unsetenv("AIR_VERIFY_STRICT")
    } else {
      Sys.setenv(AIR_VERIFY_STRICT = old)
    }
    run <- Sys.getenv("AIR_VERIFY_RUN")
    if (nzchar(run)) {
      tryCatch({
        metadata <- targets::tar_meta(store = store)
        saveRDS(metadata, here::here(run, "targets-metadata.rds"))
      }, error = function(e) warning("Could not save targets metadata: ",
                                     conditionMessage(e)))
      writeLines(c(paste("store:", store), paste("selection:", selection)),
                 here::here(run, "targets-run.txt"))
    }
  })
}
