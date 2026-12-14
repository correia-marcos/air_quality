# ========================================================================================
# IDB: Air monitoring — verification CLI, code inventory, and report helpers
# ========================================================================================
#' @Goal: Support isolated verification runs, code/product inventories, and CLI reports.
#
#' @Description: Provides hashing, subprocess execution with container memory counters,
#   code and generated-product inventories, Git revision provenance, JSON report writing,
#   and terminal failure summaries for `tools/reproduction/verify.R` and
#   `tools/reproduction/install_baseline.R`.
#
#' @Summary:
#   1. verification_sha
#   2. verification_command
#   3. verification_capture
#   4. verification_inventory
#   5. verification_code_inventory
#   6. verification_product_paths
#   7. verification_save_report
#   8. verification_print_summary
#   9. verification_revision
#
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ----------------------------------------------------------------------------------------
# Function: verification_sha
#
#' @param p Input filename.
#' @return SHA-256 string.
#' @details Computes a streaming SHA-256 hex digest directly from disk without loading
#   file contents into memory or into verification reports.
# ----------------------------------------------------------------------------------------
verification_sha <- function(p) digest::digest(file = p, algo = "sha256",
  serialize = FALSE)

# ----------------------------------------------------------------------------------------
# Function: verification_command
#
#' @param cmd,args Command and argument vector.
#' @param log Output log filename.
#' @return Command, elapsed seconds, log basename, exit status, available memory events
#   and the container's peak memory in GB.
#' @details Linux cgroup counters describe the container, not an individual R process.
#   memory.peak is the container's highest memory use since it started, so after the
#   rebuild stage it records what the manuscript graph needed.
# ----------------------------------------------------------------------------------------
verification_command <- function(cmd, args, log) {
  started <- Sys.time()
  memory_events <- function() {
    path <- "/sys/fs/cgroup/memory.events"
    if (file.exists(path)) readLines(path, warn = FALSE) else NULL
  }
  memory_peak_gb <- function() {
    path <- "/sys/fs/cgroup/memory.peak"
    if (file.exists(path)) round(as.numeric(readLines(path, warn = FALSE)[1]) / 2^30, 2)
  }
  memory_before <- memory_events()
  status <- tryCatch(system2(cmd, args, stdout = log, stderr = log), error = function(e) {
    writeLines(conditionMessage(e), log); 127L
  })
  result <- list(command = cmd, args = args, exit_status = status,
       seconds = as.numeric(difftime(Sys.time(), started, units = "secs")),
         log = basename(log))
  if (!is.null(memory_before)) {
    result$memory_events_before <- memory_before
    result$memory_events_after <- memory_events()
  }
  result$memory_peak_gb <- memory_peak_gb()
  result
}

# ----------------------------------------------------------------------------------------
# Function: verification_capture
#
#' @param cmd,args Command and argument vector.
#' @return Character diagnostic output.
#' @details Captures stdout and stderr from a short diagnostic command, returning the
#   condition message instead of aborting if the command cannot be launched.
# ----------------------------------------------------------------------------------------
verification_capture <- function(cmd, args) tryCatch(system2(cmd, args, stdout = TRUE,
  stderr = TRUE),
                                      error = function(e) conditionMessage(e))

# ----------------------------------------------------------------------------------------
# Function: verification_inventory
#
#' @param paths Directories to inventory.
#' @param root Repository root used to express relative filenames.
#' @return Data frame of paths, bytes and hashes.
#' @details Recursively lists regular files beneath the requested directories without
#   modifying them, returning sorted paths relative to `root` with sizes and SHA-256.
# ----------------------------------------------------------------------------------------
verification_inventory <- function(paths, root) {
  files <- sort(unique(unlist(lapply(paths, list.files, recursive = TRUE,
    full.names = TRUE,
                                    all.files = TRUE, no.. = TRUE))))
  files <- files[!dir.exists(files)]
  data.frame(path = sub(paste0(root, "/"), "", files, fixed = TRUE),
             bytes = file.info(files)$size, sha256 = vapply(files, verification_sha,
               character(1)))
}

# ----------------------------------------------------------------------------------------
# Function: verification_code_inventory
#
#' @param root Repository root.
#' @return Stable path/size/hash table; excludes transient and image-excluded local files.
#' @details Inventories tracked code, config, tests, Dockerfiles, and graph definitions
#   shared by verification and baseline review while omitting transient caches and local
#   export wrappers.
# ----------------------------------------------------------------------------------------
verification_code_inventory <- function(root) {
  code <- verification_inventory(file.path(root, c("src", "scripts", "tools/reproduction",
    "tools/docker", "config", "tests", "doc/ai")), root)
  code <- code[!grepl("^tests/(harness|_cache|_out)/", code$path), ]
  code <- code[!grepl("(^|/)__pycache__(/|$)|[.]py[cod]$", code$path), ]
  code <- code[basename(code$path) != ".DS_Store" &
    code$path != "scripts/export/paper.local.sh", ]
  root_code <- c("Dockerfile", "renv.lock", "DESCRIPTION", ".Rprofile",
    "_targets.R", "_targets_specification.R", ".dockerignore", "docker-compose.yml",
    "docker-compose.release.yml", "docker-compose.verify.yml",
    "doc/planning/remaining-work.md")
  root_code <- root_code[file.exists(file.path(root, root_code))]
  paths <- file.path(root, root_code)
  rbind(code, data.frame(path = root_code, bytes = file.info(paths)$size,
    sha256 = vapply(paths, verification_sha, character(1))))
}

# ----------------------------------------------------------------------------------------
# Function: verification_product_paths
#
#' @param root Repository or isolated rebuild root.
#' @return Sorted relative paths, including station source manifests and coverage tables.
#' @details Original inputs and rendered PDFs are excluded; figures are compared through
#   their plot layers and a pixel review. `_audit/input_partitions.csv` is excluded too:
#   it fingerprints the interim files' bytes, which change whenever DuckDB writes rows in
#   another order, so it cannot match a baseline. So is the export inventory under
#   `data/processed/paper/`, which records absolute paths and the PDFs' checksums.
# ----------------------------------------------------------------------------------------
verification_product_paths <- function(root) {
  root <- normalizePath(root, mustWork = TRUE)
  patterns <- c("data/processed" = "[.](parquet|csv)$",
    "data/interim/geospatial_data" = "[.]gpkg$",
    "data/interim/monitoring_stations" = "[.]csv$",
    "results/tables" = "[.](csv|tex)$")
  files <- unlist(lapply(names(patterns), function(directory) {
    list.files(file.path(root, directory), pattern = patterns[[directory]],
      recursive = TRUE, full.names = TRUE)
  }), use.names = FALSE)
  files <- files[!grepl("/_audit/input_partitions[.]csv$", files)]
  files <- files[!grepl("/data/processed/paper/", files, fixed = TRUE)]
  sort(unique(substring(files, nchar(root) + 2L)))
}

# ----------------------------------------------------------------------------------------
# Function: verification_save_report
#
#' @param report Named verification results.
#' @param run Verification output directory.
#' @return Writer result; writes report.json in run.
#' @details Persists the verification report with pretty-printed JSON and explicit nulls
#   so each stage's recorded status can be inspected directly on disk.
# ----------------------------------------------------------------------------------------
verification_save_report <- function(report, run) {
  jsonlite::write_json(report, here::here(run, "report.json"), pretty = TRUE,
                       auto_unbox = TRUE, null = "null")
}

# ----------------------------------------------------------------------------------------
# Function: verification_print_summary
#
#' @param report Verification report for the current process.
#' @param run Directory containing that report and its stage logs.
#' @param status Exit status that the caller will return.
#' @return NULL, invisibly; prints diagnostic paths and available container-stage failures.
#' @details A quiet terminal is not acceptance evidence. Full verification redirects stage
#   output to logs; include the child report when the container produced one.
# ----------------------------------------------------------------------------------------
verification_print_summary <- function(report, run, status) {
  cat("Verification exit status:", status, "\n")
  cat("Recorded reproduction status:",
      if (isTRUE(report$reproduction_verified)) "verified" else "incomplete", "\n")
  cat("Report:", file.path(run, "report.json"), "\n")
  reports <- list(process = report)
  roots <- c(process = run)
  child <- file.path(run, "report", "report.json")
  if (file.exists(child)) {
    reports$container <- jsonlite::read_json(child)
    roots <- c(roots, container = file.path(run, "report"))
    cat("Container report:", child, "\n")
  }
  for (scope in names(reports)) {
    current <- reports[[scope]]
    for (name in names(current$stages)) {
      stage <- current$stages[[name]]
      if (isTRUE(stage$exit_status == 0L)) next
      cat("Failed stage:", paste(scope, name, sep = "/"),
          "(exit", stage$exit_status, ")\n")
      if (!is.null(stage$log)) cat("Log:", file.path(roots[[scope]], stage$log), "\n")
      oom_kills <- function(events) {
        count <- sub("^oom_kill ", "", grep("^oom_kill ", unlist(events), value = TRUE))
        if (length(count)) as.numeric(count) else 0
      }
      if (oom_kills(stage$memory_events_after) > oom_kills(stage$memory_events_before)) {
        cat("The container ran out of memory; see doc/HOW_TO_RUN.md, Machine memory.\n")
      }
    }
    if (!is.null(current$stages$rebuild$memory_peak_gb)) {
      cat("Container peak memory:", current$stages$rebuild$memory_peak_gb, "GB\n")
    }
    if (length(current$findings)) {
      cat(paste(current$findings, collapse = "\n"), "\n")
    }
  }
  invisible(NULL)
}

# ----------------------------------------------------------------------------------------
# Function: verification_revision
#
#' @param root     character; project directory (`.git` may be a directory or worktree).
#' @param revision character; explicit revision supplied by the host, when available.
#' @return List with `revision`, `git_available`, `changes`, and `patch`.
#' @details An image has a code inventory but no Git metadata. Missing Git information
#   is recorded explicitly, without invoking Git or fabricating a clean-tree claim.
# ----------------------------------------------------------------------------------------
verification_revision <- function(root, revision = Sys.getenv("AIR_CODE_REVISION")) {
  has_git <- file.exists(file.path(root, ".git")) && nzchar(Sys.which("git"))
  git <- function(args) {
    result <- system2("git", c("-C", shQuote(root), args), stdout = TRUE, stderr = TRUE)
    if (!is.null(attr(result, "status"))) stop("Cannot collect Git provenance.")
    result
  }
  if (!nzchar(revision)) {
    revision <- if (has_git) paste(git(c("rev-parse", "HEAD")), collapse = "\n") else {
      "unrecorded"
    }
  }
  list(revision = revision, git_available = has_git,
       changes = if (has_git) git(c("status", "--porcelain")) else NULL,
       patch = if (has_git) git(c("diff", "--binary", "HEAD")) else NULL)
}
