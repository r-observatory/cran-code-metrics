# tests/testthat/test-analyzer-dictionary.R: joining the stream's dictionary.csv
# with the analyser's. Every file here is the test's own, so a fault in the real
# ones cannot fail it. The same in every stream that has the script.
for (f in c("dictionary.R", "analyzer_dictionary.R")) {
  source(normalizePath(file.path("..", "..", "scripts", f)))
}

.ad_rows <- function(...) {
  rows <- as.data.frame(do.call(rbind, list(...)))
  names(rows) <- c("table_name", "column_name", "description")
  rows$unit <- rows$null_means <- rows$source <- ""
  rows
}

.ad_csv <- function(path, ...) {
  utils::write.csv(.ad_rows(...), path, row.names = FALSE)
  path
}

# An analyser in a folder of its own, with a dictionary.csv beside it unless
# `...` is empty.
.ad_analyzer <- function(..., frame = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = frame)
  file.create(file.path(dir, "rpkg-analyzer"))
  if (...length()) .ad_csv(file.path(dir, "dictionary.csv"), ...)
  file.path(dir, "rpkg-analyzer")
}

.ad_own <- function(..., frame = parent.frame()) {
  .ad_csv(file.path(withr::local_tempdir(.local_envir = frame), "dictionary.csv"), ...)
}

.ad_names <- function(rows) dictionary_name(rows$table_name, rows$column_name)

.ad_db <- function(..., frame = parent.frame()) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con), envir = frame)
  for (sql in c(...)) DBI::dbExecute(con, sql)
  con
}

test_that("the analyser's rows get the prefix, and only the stream's tables are taken", {
  bin <- .ad_analyzer(c("functions", "loc", "Lines."), c("datasets", "file", "A file."))
  own <- .ad_own(c("x_functions", "", "One row per function."),
                 c("x_functions", "package", "Package."))
  rows <- stream_dictionary(own, "x_", bin)
  expect_equal(.ad_names(rows), c("x_functions", "x_functions.package", "x_functions.loc"))
  expect_equal(rows$description, c("One row per function.", "Package.", "Lines."))
  expect_named(rows, DICTIONARY_COLUMNS)
})

test_that("the stream's own row wins over the analyser's, whatever the case of the name", {
  bin <- .ad_analyzer(c("functions", "loc", "Lines."), c("functions", "file", "A file."))
  own <- .ad_own(c("x_functions", "", "One row per function."),
                 c("x_functions", "LOC", "Lines, empty in old rows."))
  rows <- stream_dictionary(own, "x_", bin)
  expect_equal(.ad_names(rows), c("x_functions", "x_functions.LOC", "x_functions.file"))
  expect_equal(rows$description[2], "Lines, empty in old rows.")
})

test_that("without the analyser or its file the stream's own rows are all, and the log says so", {
  own <- .ad_own(c("x_functions", "", "One row per function."))
  for (bin in c("", .ad_analyzer())) {
    expect_output(rows <- stream_dictionary(own, "x_", bin),
                  "no dictionary.csv beside rpkg-analyzer")
    expect_equal(rows, read_dictionary(own))
  }
})

test_that("a broken file beside the analyser costs its rows only, and the warning names the file", {
  own <- .ad_own(c("x_functions", "", "One row per function."))
  bin <- .ad_analyzer(c("functions", "loc", ""))
  out <- capture.output(rows <- stream_dictionary(own, "x_", bin))
  expect_length(out, 1L)
  expect_match(out, "^::warning::")
  expect_match(out, normalizePath(file.path(dirname(bin), "dictionary.csv")), fixed = TRUE)
  expect_match(out, "has no description for functions.loc", fixed = TRUE)
  expect_match(out, "this stream's own rows only", fixed = TRUE)
  expect_equal(rows, read_dictionary(own))
})

test_that("a fault in the stream's own file is told with the path of the file", {
  bin <- .ad_analyzer(c("functions", "loc", "Lines."))
  gone <- file.path(withr::local_tempdir(), "dictionary.csv")
  expect_silent(e <- tryCatch(stream_dictionary(gone, "x_", bin), error = conditionMessage))
  expect_equal(e, paste0(gone, ": there is no such file"))
  broken <- .ad_own(c("x_functions", "", ""))
  expect_error(stream_dictionary(broken, "x_", bin),
               paste0(broken, ": dictionary.csv has no description for x_functions"), fixed = TRUE)
})

test_that("an analyser reached through a link is described by the file beside the analyser", {
  skip_on_os("windows")
  bin <- .ad_analyzer(c("functions", "loc", "Lines."))
  link <- file.path(withr::local_tempdir(), "rpkg-analyzer")
  file.symlink(bin, link)
  expect_equal(.ad_names(analyzer_dictionary(link, "x_")), "x_functions.loc")
})

test_that("a database gets the rows about its own columns, in the order it has them", {
  con <- .ad_db("CREATE TABLE b (y TEXT, x TEXT)", "CREATE TABLE a (z TEXT, w TEXT)")
  rows <- read_dictionary(.ad_own(
    c("b", "x", "X."), c("b", "y", "Y."), c("b", "", "Table b."), c("c", "", "Table c."),
    c("a", "z", "Z."), c("a", "gone", "Gone."), c("a", "", "Table a.")))
  held <- database_dictionary(con, rows)
  expect_equal(.ad_names(held), c("a", "a.z", "b", "b.y", "b.x"))
  expect_equal(rownames(held), as.character(1:5))
})

test_that("names are the same in any case everywhere, and the database's spelling is written", {
  bin <- .ad_analyzer(c("Functions", "loc", "Lines."), c("functions", "File", "A file."))
  own <- .ad_own(c("X_functions", "", "One row per function."),
                 c("x_functions", "LOC", "Lines, empty in old rows."))
  con <- .ad_db("CREATE TABLE x_Functions (loc INTEGER, file TEXT)")
  held <- database_dictionary(con, stream_dictionary(own, "x_", bin))
  expect_equal(.ad_names(held), c("x_Functions", "x_Functions.loc", "x_Functions.file"))
  expect_equal(held$description,
               c("One row per function.", "Lines, empty in old rows.", "A file."))
})

test_that("each database is written once, and an unchanged text leaves its file alone", {
  dir <- withr::local_tempdir()
  open <- function(name, sql) {
    con <- DBI::dbConnect(RSQLite::SQLite(), file.path(dir, name))
    DBI::dbExecute(con, sql)
    con
  }
  dbs <- list(one.db = open("one.db", "CREATE TABLE a (z TEXT)"),
              two.db = open("two.db", "CREATE TABLE b (y TEXT)"))
  withr::defer(for (con in dbs) DBI::dbDisconnect(con))
  rows <- read_dictionary(.ad_own(c("a", "", "Table a."), c("a", "z", "Z."), c("b", "", "Table b.")))

  out <- capture.output(write_dictionaries(dbs, function() rows))
  expect_equal(out, c("data_dictionary of one.db: 2 descriptions, written",
                      "data_dictionary of two.db: 1 descriptions, written"))
  expect_equal(DBI::dbReadTable(dbs$one.db, "data_dictionary"), rows[1:2, ])
  expect_equal(DBI::dbReadTable(dbs$two.db, "data_dictionary")$description, "Table b.")

  DBI::dbExecute(dbs$one.db, "VACUUM")
  before <- tools::md5sum(file.path(dir, names(dbs)))
  out <- capture.output(write_dictionaries(dbs, function() rows))
  expect_equal(out, c("data_dictionary of one.db: 2 descriptions, unchanged",
                      "data_dictionary of two.db: 1 descriptions, unchanged"))
  expect_equal(tools::md5sum(file.path(dir, names(dbs))), before)

  rows$description[2] <- "Another text."
  out <- capture.output(write_dictionaries(dbs, function() rows))
  expect_match(out[1], "written$")
  expect_match(out[2], "unchanged$")
})

test_that("a dictionary that cannot be read is a warning in the log, and the last one stays", {
  con <- .ad_db("CREATE TABLE a (z TEXT)")
  rows <- read_dictionary(.ad_own(c("a", "", "Table a.")))
  capture.output(write_dictionaries(list(one.db = con), function() rows))
  out <- capture.output(write_dictionaries(list(one.db = con), function() stop("no such file")))
  expect_equal(out, "::warning::data_dictionary not written: no such file")
  expect_equal(DBI::dbReadTable(con, "data_dictionary")$description, "Table a.")
})

test_that("a stream without a dictionary writes no table and says nothing", {
  con <- .ad_db("CREATE TABLE a (z TEXT)")
  expect_silent(write_dictionaries(list(one.db = con), NULL))
  expect_equal(DBI::dbListTables(con), "a")
})
