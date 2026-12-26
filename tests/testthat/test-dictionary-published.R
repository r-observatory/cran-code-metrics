# tests/testthat/test-dictionary-published.R: data_dictionary in the databases a
# run publishes. Only the first and the last test read the real dictionary.csv.
if (!exists("read_dictionary", mode = "function")) {
  source(normalizePath(file.path("..", "..", "scripts", "dictionary.R")))
}
if (!exists("stream_dictionary", mode = "function")) {
  source(normalizePath(file.path("..", "..", "scripts", "analyzer_dictionary.R")))
}
.dictionary_csv <- normalizePath(file.path("..", "..", "dictionary.csv"), mustWork = FALSE)

# Columns that only databases from earlier builds of this pipeline have. A run
# that starts from one of those keeps them, so they are described too.
.NOT_IN_A_NEW_DATABASE <- sprintf("cran_code_summary..error.%s", c("legal", "meta", "docs", "tests"))

.dp_files <- function() c(DB_FILENAME, DATA_DB_FILENAME, RELEASE_TEXT_DB_FILENAME)

# Run `f` on a connection to each of the published databases, named by file.
.dp_each <- function(out, f) {
  lapply(stats::setNames(nm = .dp_files()), function(file) {
    con <- DBI::dbConnect(RSQLite::SQLite(), file.path(out, file))
    on.exit(DBI::dbDisconnect(con))
    f(con)
  })
}

# One run over package pkgA at version `latest`, with the rows `dictionary`
# returns. What it printed is its value.
.dp_run <- function(out, root, latest, dictionary) {
  .vst_local_run_env()
  withr::local_envvar(PREV_CODE_TAG = "", PREV_DATA_TAG = "", PREV_TEXT_TAG = "")
  io <- list(
    package_list = function() data.frame(package = "pkgA", latest_version = latest,
                                         stringsAsFactors = FALSE),
    clone = function(pkg, dest) clone_package(pkg, dest, base = root),
    dictionary = dictionary)
  utils::capture.output(suppressMessages(suppressWarnings(run_update(io, out, shard_size = 10L))))
}

# The rows of a small dictionary with one description per published file.
.dp_rows <- function(text = "One row per version.") {
  data.frame(table_name = c("cran_code_summary", "cran_dataset_versions", RELEASE_TEXT_VERSIONS_TABLE,
                            "cran_no_such_table"),
             column_name = "", description = text, unit = NA_character_,
             null_means = NA_character_, source = NA_character_, stringsAsFactors = FALSE)
}

.dp_dictionary_lines <- function(log) grep("data_dictionary", log, value = TRUE)

test_that("every published table and column is described", {
  # The daily job sets this: a missing description must not cost the day.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  skip_if(!nzchar(rpkg_analyzer_bin()), "rpkg-analyzer is not installed")
  root <- withr::local_tempdir()
  .vst_source(root, "pkgA", c("1.0", "1.9"))
  out <- withr::local_tempdir()
  rows <- stream_dictionary(.dictionary_csv, "cran_")
  log <- .dp_run(out, root, "1.9", function() rows)
  expect_length(.dp_dictionary_lines(log), 3L)

  tables <- .dp_each(out, DBI::dbListTables)
  problems <- .dp_each(out, function(con) {
    dictionary_problems(con, rows[rows$table_name %in% DBI::dbListTables(con), ])
  })
  expect_equal(unlist(problems, use.names = FALSE),
               sprintf("%s is described but not published", .NOT_IN_A_NEW_DATABASE))
  expect_equal(setdiff(rows$table_name, unlist(tables)), character(0))

  # What is published is all of it, each row in the file of its table.
  published <- do.call(rbind, .dp_each(out, function(con) DBI::dbReadTable(con, "data_dictionary")))
  name <- function(d) dictionary_name(d$table_name, d$column_name)
  expect_setequal(name(published), setdiff(name(rows), .NOT_IN_A_NEW_DATABASE))
  expect_equal(anyDuplicated(name(published)), 0L)
  expect_equal(published$description, rows$description[match(name(published), name(rows))])
})

test_that("a run that publishes writes the descriptions, and the manifests count and describe them", {
  root <- withr::local_tempdir()
  .vst_source(root, "pkgA", "1.0")
  out <- withr::local_tempdir()
  .vs_stub()
  log <- .dp_run(out, root, "1.0", .dp_rows)
  expect_equal(.dp_dictionary_lines(log),
               sprintf("data_dictionary of %s: 1 descriptions, written", .dp_files()))
  stored <- .dp_each(out, function(con) DBI::dbReadTable(con, "data_dictionary")$table_name)
  expect_equal(unname(unlist(stored)), .dp_rows()$table_name[1:3])
  for (series in c("code", "data", "text")) {
    m <- jsonlite::fromJSON(file.path(out, paste0(series, "-manifest.json")), simplifyVector = FALSE)
    expect_equal(m$tables$data_dictionary, 1L, info = series)
    expect_equal(m$db_bytes, file.size(file.path(out, m$db_filename)), info = series)
  }
})

test_that("a changed text waits for a run that publishes, and an unchanged one costs no write", {
  root <- withr::local_tempdir()
  repo <- .vst_source(root, "pkgA", "1.0")
  out <- withr::local_tempdir()
  .vs_stub()
  descriptions <- function() {
    unlist(.dp_each(out, function(con) DBI::dbReadTable(con, "data_dictionary")$description),
           use.names = FALSE)
  }
  # From a database that no dictionary was ever written to.
  .dp_run(out, root, "1.0", NULL)
  expect_false("data_dictionary" %in% unlist(.dp_each(out, DBI::dbListTables)))

  # Nothing to analyse: the run publishes nothing, for a new text either.
  log <- .dp_run(out, root, "1.0", .dp_rows)
  expect_false(jsonlite::fromJSON(file.path(out, "run-status.json"))$changed)
  expect_equal(.dp_dictionary_lines(log), character(0))
  expect_false("data_dictionary" %in% unlist(.dp_each(out, DBI::dbListTables)))

  # A new version: the text goes out with it.
  .vst_release(repo, "pkgA", "1.9")
  .dp_run(out, root, "1.9", .dp_rows)
  expect_equal(descriptions(), rep("One row per version.", 3))

  # The next one finds the text as it is.
  .vst_release(repo, "pkgA", "1.10")
  log <- .dp_run(out, root, "1.10", .dp_rows)
  expect_equal(.dp_dictionary_lines(log),
               sprintf("data_dictionary of %s: 1 descriptions, unchanged", .dp_files()))
})

test_that("a dictionary that cannot be read is a warning, and the run still publishes", {
  root <- withr::local_tempdir()
  .vst_source(root, "pkgA", "1.0")
  out <- withr::local_tempdir()
  .vs_stub()
  log <- .dp_run(out, root, "1.0", function() stop("dictionary.csv has no rows"))
  expect_equal(.dp_dictionary_lines(log),
               "::warning::data_dictionary not written: dictionary.csv has no rows")
  expect_true(jsonlite::fromJSON(file.path(out, "run-status.json"))$changed)
  expect_equal(jsonlite::fromJSON(file.path(out, "code-manifest.json"))$tables$data_dictionary, 0L)
})

# The file has fewer rows without the analyser's half, which no guard may take
# for lost data.
test_that("fewer descriptions than the last release do not stop a publish", {
  manifest <- function(n) list(db_bytes = 1e6, n_packages = 10L, n_versions = 10L,
                               tables = list(cran_code_summary = 10L, data_dictionary = n))
  expect_equal(retention_violations("code", manifest(5L), manifest(400L)), character(0))
})

test_that("a real run has a dictionary, and the daily job skips the tests of its text", {
  expect_true(is.function(default_io()$dictionary))
  step <- function(file) {
    lines <- readLines(file.path("..", "..", ".github", "workflows", file))
    at <- grep("- name: Run unit tests", lines, fixed = TRUE)
    end <- grep("Rscript tests/testthat.R", lines, fixed = TRUE)
    paste(lines[at:min(end[end > at])], collapse = "\n")
  }
  expect_match(step("update.yml"), 'SKIP_DICTIONARY_TEST: "true"', fixed = TRUE)
  expect_no_match(step("test.yml"), 'SKIP_DICTIONARY_TEST: "', fixed = TRUE)
})

test_that("a real run finds this stream's file and the analyser's, and joins them by its prefix", {
  # It reads the real dictionary.csv, so the daily job skips it like the first test.
  skip_if(nzchar(Sys.getenv("SKIP_DICTIONARY_TEST")), "SKIP_DICTIONARY_TEST is set")
  bin <- file.path(withr::local_tempdir(), "rpkg-analyzer")
  file.create(bin)
  utils::write.csv(data.frame(table_name = "functions", column_name = "loc", description = "Lines.",
                              unit = "", null_means = "", source = ""),
                   file.path(dirname(bin), "dictionary.csv"), row.names = FALSE)
  withr::local_envvar(RPKG_ANALYZER_BIN = bin)
  # The path as the command line sets it, from the folder of update.R.
  script_dir <- normalizePath(file.path("..", "..", "scripts"))
  set <- grep("^  DICTIONARY_FILE <- ", readLines(file.path(script_dir, "update.R")), value = TRUE)
  .local_global("DICTIONARY_FILE", eval(parse(text = set), list(.script_dir = script_dir)))
  rows <- default_io()$dictionary()
  loc <- rows[rows$table_name == "cran_functions" & rows$column_name %in% c("", "loc"), ]
  expect_equal(loc$column_name, c("", "loc"))
  expect_equal(loc$description[2], "Lines.")
})
