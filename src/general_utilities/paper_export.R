# ========================================================================================
# IDB: Air monitoring — manuscript artifact manifest and export
# ========================================================================================
#' @Goal: Validate the paper artifact manifest, export files safely, and scan TeX inputs.
#
#' @Description: Powers manuscript export in `tools/reproduction/export_paper.R`, target
#   staging in `config/targets/export.R`, and reference audits in
#   `tools/reproduction/check_manuscript.R`. Every copy is checked for path containment
#   and SHA-256 integrity before delivery.
#
#' @Summary:
#   1. artifact_manifest
#   2. validate_artifact_manifest
#   3. contained_path
#   4. export_paper_artifacts
#   5. prepare_paper_export
#   6. manuscript_references
#   7. require_verified_export_source
#
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ----------------------------------------------------------------------------------------
# Function: artifact_manifest
#
#' @param path character; CSV manifest path (`config/paper_artifacts.csv`).
#' @return Validated data frame mapping `artifact_id`, `source_path`, `paper_path`, and
#   `producer_script`.
#' @details The manifest selects manuscript artifacts; producers retain their own logic.
# ----------------------------------------------------------------------------------------
artifact_manifest <- function(path) {
  x <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  validate_artifact_manifest(x)
}

# ----------------------------------------------------------------------------------------
# Function: validate_artifact_manifest
#
#' @param x data.frame; candidate manifest table.
#' @return The validated manifest data frame, or an error on schema or path violations.
#' @details Rejects missing fields, duplicate IDs or destinations, absolute or traversal
#   paths, paths outside `results/{figures,tables}/`, `{figures,tables}/`, or `scripts/`,
#   and destination ancestor collisions.
# ----------------------------------------------------------------------------------------
validate_artifact_manifest <- function(x) {
  required <- c("artifact_id", "source_path", "paper_path", "producer_script")
  if (!identical(names(x), required) || !nrow(x) || anyNA(x) || any(x == "")) {
    stop("Manifest requires nonempty artifact_id, source_path, paper_path,",
         " producer_script.")
  }
  if (anyDuplicated(x$artifact_id) || anyDuplicated(tolower(x$paper_path))) {
    stop("Duplicate artifact ID or manuscript destination.")
  }
  for (col in required[-1]) {
    bad <- grepl("(^/|^[A-Za-z]:|\\\\|(^|/)\\.\\.(/|$))", x[[col]])
    bad <- bad | grepl("(^|/)\\.(/|$)|//|/$", x[[col]])
    if (any(bad)) stop("Unsafe relative path in ", col)
  }
  if (any(!grepl("^results/(figures|tables)/", x$source_path)) ||
      any(!grepl("^(figures|tables)/", x$paper_path)) ||
      any(!grepl("^scripts/", x$producer_script))) {
    stop("Invalid manifest path scope.")
  }
  destinations <- tolower(x$paper_path)
  for (path in destinations) {
    if (any(startsWith(destinations, paste0(path, "/")))) {
      stop("Destination ancestor collision.")
    }
  }
  x
}

# ----------------------------------------------------------------------------------------
# Function: contained_path
#
#' @param root     character; permitted root directory.
#' @param relative character; relative path expected to stay inside `root`.
#' @return Absolute candidate path after verifying existing symlink ancestors stay inside.
#' @details Checking the nearest existing ancestor also covers new destination folders.
# ----------------------------------------------------------------------------------------
contained_path <- function(root, relative) {
  root <- normalizePath(root, mustWork = TRUE)
  candidate <- file.path(root, relative)
  parent <- candidate
  while (!file.exists(parent) && !dir.exists(parent)) parent <- dirname(parent)
  resolved <- normalizePath(parent, mustWork = TRUE)
  if (!(resolved == root || startsWith(resolved, paste0(root, "/")))) {
    stop("Path escapes root through a symlink: ", relative)
  }
  candidate
}

# ----------------------------------------------------------------------------------------
# Function: export_paper_artifacts
#
#' @param manifest    data.frame; validated manifest from `artifact_manifest()`.
#' @param root        character; root of the artifacts (the project, or a verified run
#   folder holding the same `results/` tree).
#' @param destination character; export root (created only after successful preflight).
#' @param dry_run     logical; validate and return the copy plan without writing.
#' @param overwrite   logical; allow replacement of mapped files; unrelated files remain
#   untouched.
#' @param code_root   character; repository holding producer scripts (defaults to `root`).
#   A run folder holds outputs only, so exporting from one checks scripts in the repo.
#' @return Copy plan data frame with `source`, `destination`, and `sha256`, invisibly.
#' @details All sources and destinations are checked before copying. Files are staged and
#   checksummed before delivery. This function never edits a manuscript or deletes files.
# ----------------------------------------------------------------------------------------
export_paper_artifacts <- function(manifest, root, destination,
                                   dry_run = FALSE, overwrite = FALSE,
                                   code_root = root) {
  manifest <- validate_artifact_manifest(manifest)
  root <- normalizePath(root, mustWork = TRUE)
  destination <- path.expand(destination)
  if (!nzchar(destination)) stop("A destination is required.")
  if (!grepl("^/", destination)) destination <- file.path(getwd(), destination)
  manifest$source <- vapply(manifest$source_path, function(p) {
    contained_path(root, p)
  }, character(1))
  missing <- !file.exists(manifest$source) | dir.exists(manifest$source)
  if (any(missing)) {
    stop("Missing artifact(s): ", paste(manifest$source_path[missing], collapse = ", "))
  }
  if (any(!file.exists(file.path(code_root, manifest$producer_script)))) {
    stop("Missing producer script.")
  }
  # Validate against the nearest existing destination ancestor without creating it.
  ancestor <- destination
  while (!dir.exists(ancestor)) {
    if (file.exists(ancestor)) stop("Destination ancestor is a file: ", ancestor)
    ancestor <- dirname(ancestor)
  }
  if (dir.exists(destination)) {
    dest <- vapply(manifest$paper_path, function(p) {
      contained_path(destination, p)
    }, character(1))
  } else {
    dest <- file.path(destination, manifest$paper_path)
  }
  for (p in dest) {
    parent <- dirname(p)
    while (!dir.exists(parent)) {
      if (file.exists(parent)) stop("Destination ancestor is a file: ", parent)
      parent <- dirname(parent)
    }
  }
  if (any(dir.exists(dest))) stop("A destination is a directory.")
  if (!overwrite && any(file.exists(dest))) stop("Destination exists; use --overwrite.")
  if (any(normalizePath(dest, mustWork = FALSE) ==
          normalizePath(manifest$source, mustWork = TRUE))) {
    stop("Export destination must differ from the canonical source.")
  }
  manifest$destination <- dest
  manifest$sha256 <- vapply(manifest$source, digest::digest, character(1),
                            algo = "sha256", file = TRUE)
  if (dry_run) return(invisible(manifest))
  staging <- tempfile("paper_export_")
  dir.create(staging)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)
  for (i in seq_len(nrow(manifest))) {
    stage <- file.path(staging, as.character(i))
    if (!file.copy(manifest$source[i], stage) ||
        digest::digest(stage, algo = "sha256", file = TRUE) != manifest$sha256[i]) {
      stop("Staging checksum failed: ", manifest$source_path[i])
    }
  }
  for (i in seq_len(nrow(manifest))) {
    dir.create(dirname(dest[i]), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(file.path(staging, as.character(i)), dest[i], overwrite = overwrite) ||
        digest::digest(dest[i], algo = "sha256", file = TRUE) != manifest$sha256[i]) {
      stop("Export/checksum failed: ", dest[i])
    }
  }
  invisible(manifest)
}

# ----------------------------------------------------------------------------------------
# Function: prepare_paper_export
#
#' @param artifacts     character; upstream figure and table file paths reported by targets.
#' @param manifest_file character; canonical export mapping tracked as a file target.
#' @return Exported manuscript files and integrity manifest under `data/processed/paper`.
#' @details Required files must be reported by current targets, even if old copies exist
#   on disk from an earlier run.
# ----------------------------------------------------------------------------------------
prepare_paper_export <- function(artifacts, manifest_file) {
  processing_files(artifacts, "manuscript artifacts")
  manifest <- artifact_manifest(manifest_file)
  required <- here::here(manifest$source_path)
  missing <- !normalizePath(required, mustWork = FALSE) %in%
    normalizePath(artifacts, mustWork = TRUE)
  if (any(missing)) {
    stop("Current targets did not report manuscript artifacts: ",
         paste(manifest$source_path[missing], collapse = ", "))
  }
  destination <- here::here("data", "processed", "paper")
  exported <- export_paper_artifacts(manifest, here::here(), destination,
                                     dry_run = FALSE, overwrite = TRUE)
  inventory <- here::here(destination, "export-manifest.csv")
  utils::write.csv(exported, inventory, row.names = FALSE)
  processing_files(c(exported$destination, inventory))
}

# ----------------------------------------------------------------------------------------
# Function: manuscript_references
#
#' @param path character; main TeX file path.
#' @return List with `artifacts` (literal figure/table paths), `files` (visited TeX files),
#   and `issues` (missing includes, dynamic paths, or unsupported directives).
#' @details Supports ordinary literal includes. Macro-built paths and missing includes
#   remain explicit issues; this is not a full TeX interpreter.
# ----------------------------------------------------------------------------------------
manuscript_references <- function(path) {
  visited <- character()
  refs <- character()
  issues <- character()
  read_tex <- function(p) {
    if (!file.exists(p)) {
      issues <<- c(issues, paste("Missing TeX include:", p))
      return(invisible(NULL))
    }
    p <- normalizePath(p)
    if (p %in% visited) return(invisible(NULL))
    visited <<- c(visited, p)
    lines <- readLines(p, warn = FALSE)
    lines <- vapply(lines, function(line) {
      # An even number of preceding backslashes leaves % as a comment delimiter.
      chars <- strsplit(line, "", fixed = TRUE)[[1]]
      for (i in which(chars == "%")) {
        n <- 0L
        j <- i - 1L
        while (j > 0L && chars[j] == "\\") {
          n <- n + 1L
          j <- j - 1L
        }
        if (n %% 2L == 0L) return(substr(line, 1L, i - 1L))
      }
      line
    }, character(1))
    txt <- paste(lines, collapse = "\n")
    if (grepl("\\\\(graphicspath|includeonly|newcommand|def)\\b", txt)) {
      issues <<- c(issues, paste("TeX macros/path directives need review:", p))
    }
    pat <- "\\\\(includegraphics|input|include)\\s*(?:\\[[^]]*\\])?\\s*\\{[^}]*\\}"
    calls <- regmatches(txt, gregexpr(pat, txt, perl = TRUE))[[1]]
    all_commands <- regmatches(txt, gregexpr("\\\\(includegraphics|input|include)\\b", txt,
                                              perl = TRUE))[[1]]
    if (length(all_commands) != length(calls)) {
      issues <<- c(issues, paste("Unsupported unbraced/starred TeX reference:", p))
    }
    for (call in calls) {
      value <- sub("^[^{]*\\{(.*)\\}$", "\\1", call)
      if (grepl("[\\\\#$\\{]", value)) {
        issues <<- c(issues, paste("Dynamic TeX reference:", value))
        next
      }
      if (startsWith(call, "\\includegraphics") || startsWith(value, "tables/")) {
        if (!grepl("\\.[A-Za-z0-9]+$", value)) {
          value <- paste0(value, if (startsWith(value, "tables/")) ".tex" else ".pdf")
        }
        refs <<- c(refs, value)
      } else {
        child <- if (grepl("\\.tex$", value)) value else paste0(value, ".tex")
        read_tex(file.path(dirname(p), child))
      }
    }
  }
  read_tex(path)
  list(artifacts = unique(refs), files = visited, issues = unique(issues))
}

# ----------------------------------------------------------------------------------------
# Function: require_verified_export_source
#
#' @param source_root character; run directory passed to `--source`, holding `report.json`.
#' @param manifest    optional validated manifest data frame; when supplied alongside a
#   recorded `outputs.csv`, checks every mapped artifact's on-disk SHA-256 against the
#   verified run inventory.
#' @return Named list with `revision`, `code_sha256`, `report_path`, and
#   `outputs_checked`, invisibly; stops if the run is unverified or artifacts drifted.
#' @details Enforces that manuscript exports come from a passing isolated verification run
#   (`reproduction_verified = TRUE` in both host and nested container reports when both
#   exist) whose exported artifacts still match the SHA-256 hashes recorded during the run.
# ----------------------------------------------------------------------------------------
require_verified_export_source <- function(source_root, manifest = NULL) {
  root <- normalizePath(source_root, mustWork = TRUE)
  outer_path <- file.path(root, "report.json")
  if (!file.exists(outer_path)) {
    stop("Export source has no verification report (", outer_path, "). ",
         "Run `Rscript tools/reproduction/verify.R --full` and pass ",
         "--source data/verification/<verified-run>, or pass --allow-unverified ",
         "to intentionally export a working draft.", call. = FALSE)
  }
  outer <- jsonlite::read_json(outer_path, simplifyVector = TRUE)
  if (!isTRUE(outer$reproduction_verified)) {
    stop("Export source is not a verified run (`reproduction_verified` is not TRUE in ",
         outer_path, "). Inspect its findings or pass --allow-unverified to ",
         "intentionally export a working draft.", call. = FALSE)
  }
  inner_path <- file.path(root, "report", "report.json")
  if (file.exists(inner_path)) {
    inner <- jsonlite::read_json(inner_path, simplifyVector = TRUE)
    if (!isTRUE(inner$reproduction_verified)) {
      stop("Nested container report is not verified (`reproduction_verified` is not TRUE ",
           "in ", inner_path, ").", call. = FALSE)
    }
  }
  outputs_path <- file.path(root, "report", "outputs.csv")
  if (!file.exists(outputs_path)) outputs_path <- file.path(root, "outputs.csv")
  outputs_checked <- FALSE
  if (!is.null(manifest) && file.exists(outputs_path)) {
    manifest <- validate_artifact_manifest(manifest)
    recorded <- utils::read.csv(outputs_path, stringsAsFactors = FALSE)
    if (!all(c("path", "sha256") %in% names(recorded))) {
      stop("Verified outputs inventory lacks required path/sha256 columns: ",
           outputs_path, call. = FALSE)
    }
    idx <- match(manifest$source_path, recorded$path)
    if (anyNA(idx)) {
      stop("Artifact(s) missing from verified run outputs inventory: ",
           paste(manifest$source_path[is.na(idx)], collapse = ", "), call. = FALSE)
    }
    paths <- vapply(manifest$source_path, function(p) {
      contained_path(root, p)
    }, character(1))
    missing <- !file.exists(paths) | dir.exists(paths)
    if (any(missing)) {
      stop("Missing artifact(s): ",
           paste(manifest$source_path[missing], collapse = ", "), call. = FALSE)
    }
    actual <- vapply(paths, digest::digest, character(1), algo = "sha256", file = TRUE)
    drifted <- actual != recorded$sha256[idx]
    if (any(drifted)) {
      stop("Artifact(s) changed after verification: ",
           paste(manifest$source_path[drifted], collapse = ", "), call. = FALSE)
    }
    outputs_checked <- TRUE
  }
  invisible(list(
    revision        = if (is.null(outer$revision)) "unrecorded" else outer$revision,
    code_sha256     = if (is.null(outer$code_sha256)) NA_character_ else outer$code_sha256,
    report_path     = outer_path,
    outputs_checked = outputs_checked))
}
