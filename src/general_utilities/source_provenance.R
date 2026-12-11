# ========================================================================================
# IDB: Air monitoring — preserved source provenance
# ========================================================================================
#' @Goal: Verify local source availability and record file provenance sidecars.
#
#' @Description: Keeps offline analytical processing separate from online acquisition.
#   Preparation scripts check that required local sources exist before reading them, and
#   acquisition helpers record SHA-256 checksums and retrieval/preservation timestamps in
#   `.source.json` sidecar files.
#
#' @Summary:
#   1. require_local_sources
#   2. record_source_acquisition
#   3. preserve_local_source
#   4. preparation_input_status
#
#' @Date: December 2026
#' @Author: Marcos Paulo
# ========================================================================================

# ----------------------------------------------------------------------------------------
# Function: require_local_sources
#
#' @param paths       character; required local source file paths.
#' @param acquisition character; instruction for acquiring missing inputs.
#' @return The paths, invisibly; stops before processing when any source is missing.
#' @details Fails fast with an actionable acquisition message so offline preparation
#   scripts never silently fall back to network calls or stale derived outputs.
# ----------------------------------------------------------------------------------------
require_local_sources <- function(paths, acquisition) {
  missing <- paths[!file.exists(paths)]
  if (length(missing)) {
    stop("Missing preserved source inputs: ", paste(missing, collapse = "; "),
         ". Acquire them first: ", acquisition, call. = FALSE)
  }
  invisible(paths)
}

# ----------------------------------------------------------------------------------------
# Function: record_source_acquisition
#
#' @param path     character; newly acquired source file path.
#' @param provider character; provider or package call used to acquire the file.
#' @param version  character; requested source year or version (including package version).
#' @return Sidecar path (`.source.json`), invisibly.
#' @details Records file identity, SHA-256 hash and UTC acquisition time, not scientific
#   approval. Existing inputs are never relabelled as newly acquired.
# ----------------------------------------------------------------------------------------
record_source_acquisition <- function(path, provider, version) {
  metadata <- list(
    provider          = provider,
    requested_version = as.character(version),
    retrieved_utc     = format(Sys.time(), tz = "UTC", usetz = TRUE),
    sha256            = digest::digest(file = path, algo = "sha256", serialize = FALSE))
  sidecar <- paste0(path, ".source.json")
  jsonlite::write_json(metadata, sidecar, pretty = TRUE, auto_unbox = TRUE)
  invisible(sidecar)
}

# ----------------------------------------------------------------------------------------
# Function: preserve_local_source
#
#' @param source      character; existing unfiltered provider file or package-cache file.
#' @param destination character; declared preserved source location.
#' @param provider    character; provider or package identity.
#' @param version     character; known year/release (state explicitly when unknown).
#' @param overwrite   logical; explicit permission to replace an existing preserved copy.
#' @return Destination path, invisibly, after verifying original and copied SHA-256 hashes.
#' @details Copies through a temporary staging file in the destination folder and leaves
#   `retrieved_utc` null because a preservation date does not establish original retrieval.
# ----------------------------------------------------------------------------------------
preserve_local_source <- function(source, destination, provider, version,
                                  overwrite = FALSE) {
  if (file.exists(destination) && !overwrite) return(invisible(destination))
  require_local_sources(source, "supply the existing unfiltered provider file")
  if (identical(normalizePath(source), normalizePath(destination, mustWork = FALSE))) {
    stop("Preserved destination must differ from the original source.")
  }
  hash <- function(path) digest::digest(file = path, algo = "sha256", serialize = FALSE)
  original_hash <- hash(source)
  dir.create(dirname(destination), recursive = TRUE, showWarnings = FALSE)
  staged <- tempfile("source-copy-", tmpdir = dirname(destination))
  on.exit(unlink(staged), add = TRUE)
  if (!file.copy(source, staged) || !identical(hash(staged), original_hash) ||
      !identical(hash(source), original_hash)) {
    stop("Source copy checksum mismatch.")
  }
  if (!file.rename(staged, destination)) stop("Cannot preserve local source.")
  metadata <- list(
    provider          = provider,
    requested_version = version,
    retrieved_utc     = NULL,
    preserved_utc     = format(Sys.time(), tz = "UTC", usetz = TRUE),
    original_path     = normalizePath(source),
    sha256            = original_hash,
    note              = paste("Original provider retrieval date is unknown;",
                              "local preservation only."))
  jsonlite::write_json(metadata, paste0(destination, ".source.json"),
                       pretty = TRUE, auto_unbox = TRUE, null = "null")
  invisible(destination)
}

# ----------------------------------------------------------------------------------------
# Function: preparation_input_status
#
#' @param path character; CSV source inventory containing `offline_preparation` rows.
#' @param root character; project root directory.
#' @return Data frame of required preparation inputs with a logical `present` column.
#' @details Covers declared geography and package-managed census prerequisites; does not
#   certify the availability or provenance of every analytical input.
# ----------------------------------------------------------------------------------------
preparation_input_status <- function(path, root) {
  sources <- utils::read.csv(path, stringsAsFactors = FALSE)
  sources <- sources[sources$role == "offline_preparation", , drop = FALSE]
  sources$present <- file.exists(file.path(root, sources$root))
  sources
}
