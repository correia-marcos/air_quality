# Independent temporary files exercise the export boundary without manuscript data.
test_that("export preflights all sources and preserves unrelated destinations", {
  root <- tempfile(); dir.create(root)
  dir.create(file.path(root, "results/figures/maps"), recursive = TRUE)
  dir.create(file.path(root, "scripts"))
  writeLines("producer", file.path(root, "scripts/plot.R"))
  source <- file.path(root, "results/figures/maps/toy.pdf")
  writeLines("known artifact bytes", source)
  m <- data.frame(artifact_id = "toy", source_path = "results/figures/maps/toy.pdf",
                  paper_path = "figures/old_name.pdf", producer_script = "scripts/plot.R")
  dest <- tempfile()
  expect_error(export_paper_artifacts(transform(m, source_path = "results/figures/maps/missing.pdf"),
                                       root, dest), "Missing artifact")
  expect_false(dir.exists(dest))
  plan <- export_paper_artifacts(m, root, dest, dry_run = TRUE)
  expect_false(dir.exists(dest))
  export_paper_artifacts(m, root, dest)
  expect_identical(readLines(file.path(dest, m$paper_path)), "known artifact bytes")
  writeLines("keep", file.path(dest, "unrelated.txt"))
  expect_error(export_paper_artifacts(m, root, dest), "--overwrite")
  export_paper_artifacts(m, root, dest, overwrite = TRUE)
  expect_identical(readLines(file.path(dest, "unrelated.txt")), "keep")
  expect_identical(plan$sha256, digest::digest(source, file = TRUE, algo = "sha256"))
})

test_that("export from a run folder checks producer scripts in the repository", {
  repo <- tempfile(); dir.create(file.path(repo, "scripts"), recursive = TRUE)
  writeLines("producer", file.path(repo, "scripts/plot.R"))
  run <- tempfile(); dir.create(file.path(run, "results/figures"), recursive = TRUE)
  writeLines("image bytes", file.path(run, "results/figures/toy.pdf"))
  m <- data.frame(artifact_id = "toy", source_path = "results/figures/toy.pdf",
                  paper_path = "figures/toy.pdf", producer_script = "scripts/plot.R")
  dest <- tempfile()
  expect_error(export_paper_artifacts(m, run, dest), "Missing producer script")
  export_paper_artifacts(m, run, dest, code_root = repo)
  expect_identical(readLines(file.path(dest, "figures/toy.pdf")), "image bytes")
})

test_that("manifest rejects path traversal and colliding destinations", {
  m <- data.frame(artifact_id = "a", source_path = "results/figures/maps/a.pdf",
                  paper_path = "figures/a.pdf", producer_script = "scripts/plot.R")
  file <- tempfile(fileext = ".csv")
  write.csv(rbind(m, transform(m, artifact_id = "b")), file, row.names = FALSE)
  expect_error(artifact_manifest(file), "Duplicate")
  write.csv(transform(m, paper_path = "figures/../../a"), file, row.names = FALSE)
  expect_error(artifact_manifest(file), "Unsafe")
})

test_that("TeX scanning ignores comments and identifies incomplete coverage", {
  root <- tempfile(); dir.create(root)
  writeLines(c("% \\includegraphics{figures/comment.pdf}",
               "\\includegraphics[width=2cm]{figures/a.pdf}",
               "\\input{child}", "\\input{absent}"), file.path(root, "main.tex"))
  writeLines(c("\\input{tables/b}", "\\includegraphics{\\dynamic}"),
             file.path(root, "child.tex"))
  r <- manuscript_references(file.path(root, "main.tex"))
  expect_setequal(r$artifacts, c("figures/a.pdf", "tables/b.tex"))
  expect_length(r$issues, 2L)
})

test_that("parity checks reject identifier, schema, missingness and numeric changes", {
  a <- data.frame(id = c("a", "b"), count = c(1L, 2L), value = c(1, NA))
  expect_equal(compare_numerical_tables(a, a[2:1, ], "id")$max_abs_diff, 0)
  b <- a; b$value[1] <- 1 + 2^-52
  expect_error(compare_numerical_tables(a, b, "id"), "differences")
  expect_equal(compare_numerical_tables(a, b, "id", 1L)$max_abs_diff, 2^-52)
  b$value[1] <- 1 + 1e-9
  expect_error(compare_numerical_tables(a, b, "id", 1000L), "differences")
  b$value[1] <- 2
  expect_error(compare_numerical_tables(a, b, "id"), "differences")
  b <- a; b$count <- as.double(b$count)
  expect_error(compare_numerical_tables(a, b, "id"), "classes")
  b <- a; b$id[1] <- "x"
  expect_error(compare_numerical_tables(a, b, "id"), "differences")
  b <- a; b$value[2] <- 0
  expect_error(compare_numerical_tables(a, b, "id"), "differences")
})

test_that("unsupported unbraced TeX references remain explicit", {
  p <- tempfile(fileext = ".tex")
  writeLines("\\input\\sectionmacro", p)
  expect_match(manuscript_references(p)$issues, "Unsupported")
})

test_that("export rejects symlink escapes before copying", {
  root <- tempfile(); dir.create(root)
  outside <- tempfile(); dir.create(outside)
  dir.create(file.path(root, "results/figures"), recursive = TRUE)
  file.symlink(outside, file.path(root, "results/figures/maps"))
  writeLines("artifact", file.path(outside, "a.pdf"))
  m <- data.frame(artifact_id = "a", source_path = "results/figures/maps/a.pdf",
                  paper_path = "figures/a.pdf", producer_script = "scripts/a.R")
  expect_error(export_paper_artifacts(m, root, tempfile()), "symlink")
  on.exit(unlink(c(root, outside), recursive = TRUE), add = TRUE)
})

test_that("verified export source guard checks reports and recorded output hashes", {
  run <- tempfile("verified-run-")
  dir.create(file.path(run, "results", "tables"), recursive = TRUE)
  dir.create(file.path(run, "report"), recursive = TRUE)
  on.exit(unlink(run, recursive = TRUE), add = TRUE)

  tbl <- file.path(run, "results", "tables", "sample.tex")
  writeLines("verified table", tbl)
  m <- data.frame(artifact_id = "tbl", source_path = "results/tables/sample.tex",
                  paper_path = "tables/sample.tex", producer_script = "scripts/t.R")
  sha <- digest::digest(tbl, algo = "sha256", file = TRUE)

  # Missing report.json is refused.
  expect_error(require_verified_export_source(run, m), "no verification report")

  # Unverified report.json is refused.
  jsonlite::write_json(list(reproduction_verified = FALSE, revision = "abc1234"),
                       file.path(run, "report.json"), auto_unbox = TRUE)
  expect_error(require_verified_export_source(run, m), "not a verified run")

  # Verified outer report with unverified nested container report is refused.
  jsonlite::write_json(list(reproduction_verified = TRUE, revision = "abc1234",
                            code_sha256 = "deadbeef"),
                       file.path(run, "report.json"), auto_unbox = TRUE)
  jsonlite::write_json(list(reproduction_verified = FALSE),
                       file.path(run, "report", "report.json"), auto_unbox = TRUE)
  expect_error(require_verified_export_source(run, m), "Nested container report")

  # Verified host + container reports with matching outputs.csv pass.
  jsonlite::write_json(list(reproduction_verified = TRUE),
                       file.path(run, "report", "report.json"), auto_unbox = TRUE)
  write.csv(data.frame(path = "results/tables/sample.tex", bytes = file.info(tbl)$size,
                       sha256 = sha),
            file.path(run, "report", "outputs.csv"), row.names = FALSE)
  info <- require_verified_export_source(run, m)
  expect_identical(info$revision, "abc1234")
  expect_true(info$outputs_checked)

  # Post-verification modification of an artifact is caught.
  writeLines("tampered table", tbl)
  expect_error(require_verified_export_source(run, m), "changed after verification")
})

test_that("export_paper.R refuses unverified non-dry-run export before writing", {
  dest <- tempfile("export-refused-")
  log <- tempfile("export-log-", fileext = ".txt")
  on.exit(unlink(c(dest, log), recursive = TRUE), add = TRUE)
  rscript <- file.path(R.home("bin"), "Rscript")
  status <- system2(rscript, c("--vanilla",
                               shQuote(here::here("tools/reproduction/export_paper.R")),
                               "--destination", shQuote(dest)),
                    stdout = log, stderr = log)
  expect_equal(status, 1L)
  expect_false(dir.exists(dest))
  expect_match(paste(readLines(log, warn = FALSE), collapse = "\n"),
               "--allow-unverified", fixed = TRUE)
})
