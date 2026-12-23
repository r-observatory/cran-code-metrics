# tests/testthat/test-list-reread-packages.R: tools/list-reread-packages.R over answers
# already collected, with two shell scripts in place of the builds. Nothing is asked of GitHub.

# Both print a summary with the number of patterns. The newer one also prints a record
# when the NAMESPACE has a single quote or a byte that is not ASCII.
.lrp_build <- function(path, newer) {
  writeLines(c(
    "#!/bin/sh",
    "n=$(grep -c exportPattern \"$1/NAMESPACE\")",
    "echo '{\"rec\":\"summary\",\"export_patterns\":'$n'}'",
    if (newer) c("odd=$(LC_ALL=C tr -d '\\000-\\046\\050-\\177' < \"$1/NAMESPACE\" | wc -c)",
                 "[ $odd -eq 0 ] || echo '{\"rec\":\"export\",\"symbol\":\"a\"}'")), path)
  Sys.chmod(path, "755")
  path
}

test_that("a package is listed when the builds differ on a NAMESPACE without a counted pattern", {
  dir <- withr::local_tempdir()
  for (d in c("answers", "raw")) dir.create(file.path(dir, d))
  # One package's answer: the text of its NAMESPACE at each ref, and its size if GitHub converted it.
  answer <- function(package, texts, size = nchar(texts, "bytes")) {
    refs <- lapply(seq_along(texts), function(i) {
      list(name = paste0(i, ".0"), target = list(file = list(
        oid = paste0(package, i), object = list(byteSize = size[[i]], text = texts[[i]]))))
    })
    saveRDS(refs, file.path(dir, "answers", paste0(package, ".rds")))
  }
  answer("plain",   c("export(a)", "export(\"a\")"))
  answer("quoted",  c("export(a)", "export('a')"))
  answer("pattern", "exportPattern('^a')")
  answer("latin",   "# caf\u00e9\nexport(a)", size = 15L)
  writeBin(c(charToRaw("# caf"), as.raw(0xe9), charToRaw("\nexport(a)")), file.path(dir, "raw", "latin1"))
  saveRDS(NULL, file.path(dir, "answers", "missing.rds"))

  packages <- file.path(dir, "packages.txt")
  writeLines(c("quoted", "plain", "pattern", "missing", "latin"), packages)
  err <- file.path(dir, "stderr")
  out <- system2(file.path(R.home("bin"), "Rscript"), stdout = TRUE, stderr = err, args = shQuote(c(
    file.path("..", "..", "tools", "list-reread-packages.R"), "cran", packages,
    .lrp_build(file.path(dir, "old"), FALSE), .lrp_build(file.path(dir, "new"), TRUE), dir)))
  expect_identical(out, c("latin", "quoted"))
  expect_identical(readLines(err), c(
    "not on GitHub: missing",
    "5 packages, 6 refs, 6 files; 3 read by both builds, which differ on 2"))
})
