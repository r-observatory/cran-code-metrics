# tests/testthat/test-reread.R: the rows of listed builds that the running build
# writes differently (ANALYZER_REREAD) are read again, each once, and no others.

# The rule these tests run under, whatever scripts/config.R holds by then.
.RR_SAME <- c("0.5.0", "0.5.1", "0.5.2", "0.5.3")
.RR_RULE <- list(builds = c("0.5.0", "0.5.1", "0.5.2"), column = "export_patterns")

# A code and a text database over `rows` (package, build, patterns, and version
# and latest when given), each version recorded as read from the commit c1.
.rr_dbs <- function(rows, frame = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = frame)
  con <- open_or_init_db(file.path(dir, DB_FILENAME))
  text_con <- open_or_init_release_text_db(file.path(dir, RELEASE_TEXT_DB_FILENAME))
  withr::defer({ DBI::dbDisconnect(con); DBI::dbDisconnect(text_con) }, envir = frame)
  version <- rows$version %||% rep("1.0", nrow(rows))
  latest  <- rows$latest  %||% rep(TRUE, nrow(rows))
  DBI::dbWriteTable(con, SUMMARY_TABLE, data.frame(
    package = rows$package, version = version, analyzer_version = rows$build,
    export_patterns = rows$patterns, n_fns_r = 1L, detail_scanned = 1L,
    datasets_scanned = ifelse(latest, 1L, NA_integer_),
    latest_release_date = ifelse(latest, "2026-01-01", NA_character_),
    stringsAsFactors = FALSE))
  DBI::dbAppendTable(con, VERSION_STATE_TABLE, data.frame(
    package = rows$package, version = version, commit_sha = "c1", tree_sha = "t1",
    rows_generation = ROWS_GENERATION, stringsAsFactors = FALSE))
  list(con = con, text_con = text_con)
}

# The packages whose one version the plan reads because of its build.
.rr_planned <- function(d, pkgs, running) {
  prior <- .prior_state(d$con, d$text_con, pkgs, .analyzer_output_class(running, .RR_SAME),
                        build = running, reread = .RR_RULE)
  lv <- data.frame(version = "1.0", ref = "1.0", date = "2026-01-01", commit = "c1",
                   stringsAsFactors = FALSE)
  reason <- vapply(prior, function(p) .read_plan(lv, "t1", p)$reason, character(1L))
  names(reason)[reason %in% "class"]
}

test_that("the queue, the read plan and the count on the class give one answer for every row", {
  rows <- expand.grid(build = c("0.4.0", .RR_SAME, "0.6.0", NA), patterns = c(0L, 2L, NA),
                      stringsAsFactors = FALSE)
  rows$package <- sprintf("p%02d", seq_len(nrow(rows)))
  for (running in c(.RR_SAME, "0.6.0")) {
    d <- .rr_dbs(rows)
    class  <- .analyzer_output_class(running, .RR_SAME)
    # Only 0.5.3 writes the older builds' pattern rows differently, and a row
    # with no count may have a pattern.
    differs <- running == "0.5.3" & rows$build %in% .RR_RULE$builds & !rows$patterns %in% 0L
    stale   <- rows$package[!rows$build %in% class | differs]

    expect_setequal(.rr_planned(d, rows$package, running), stale)
    expect_identical(.n_latest_on_class(d$con, running, .RR_SAME, .RR_RULE),
                     c(on_class = nrow(rows) - length(stale), latest = nrow(rows)), info = running)
    # The queue is the packages that lost their scan marker and those to read again.
    .invalidate_stale_dataset_scans(d$con, running, .RR_SAME)
    queued <- union(
      .recollect_todo(d$con, rows$package, character(0L), sentinel = "datasets_scanned",
                      latest_only = TRUE),
      .reread_todo(d$con, running, rows$package, character(0L), .RR_RULE))
    expect_setequal(queued, stale)
  }
})

test_that("a package is queued for any of its versions, and left out when parked or gone from the universe", {
  d <- .rr_dbs(data.frame(
    package  = c("older", "older", "newest", "newest", "none", "parked", "gone"),
    version  = c("1.0", "1.1", "1.0", "1.1", "1.0", "1.0", "1.0"),
    latest   = c(FALSE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE),
    build    = "0.5.2", patterns = c(1L, 0L, 0L, 1L, 0L, 1L, 1L), stringsAsFactors = FALSE))
  universe <- c("older", "newest", "none", "parked", "new")
  expect_identical(.reread_todo(d$con, "0.5.3", universe, "parked", .RR_RULE),
                   c("newest", "older"))
})

test_that("nothing is read again without a rule, without a named build, or under a build the rule names", {
  d <- .rr_dbs(data.frame(package = "p", build = "0.5.2", patterns = 1L, stringsAsFactors = FALSE))
  expect_identical(.reread_todo(d$con, "0.5.3", "p", character(0L), .RR_RULE), "p")
  expect_identical(.reread_todo(d$con, "0.5.3", "p", character(0L), NULL), character(0L))
  # 0.5.2 would write the same row, so the package would never leave the queue.
  for (running in list("0.5.2", "0.5.0", NA_character_, "")) {
    expect_identical(.reread_todo(d$con, running, "p", character(0L), .RR_RULE), character(0L),
                     info = running)
  }
})

test_that("the scan marker of a row to read again is kept, as its datasets have not changed", {
  d <- .rr_dbs(data.frame(package = c("p", "q"), build = c("0.5.2", "0.4.0"), patterns = 1L,
                          stringsAsFactors = FALSE))
  expect_identical(.invalidate_stale_dataset_scans(d$con, "0.5.3", .RR_SAME), 1L)
  expect_identical(DBI::dbGetQuery(d$con, sprintf(
    'SELECT package FROM "%s" WHERE datasets_scanned IS NOT NULL', SUMMARY_TABLE))$package, "p")
})

test_that("a table without the count reads the listed builds' rows again, and one without a build none", {
  d <- .rr_dbs(data.frame(package = c("p", "q"), build = c("0.5.2", "0.5.3"), patterns = 0L,
                          stringsAsFactors = FALSE))
  DBI::dbExecute(d$con, sprintf('ALTER TABLE "%s" DROP COLUMN export_patterns', SUMMARY_TABLE))
  expect_identical(.reread_todo(d$con, "0.5.3", c("p", "q"), character(0L), .RR_RULE), "p")
  expect_identical(.rr_planned(d, c("p", "q"), "0.5.3"), "p")
  expect_identical(.n_latest_on_class(d$con, "0.5.3", .RR_SAME, .RR_RULE),
                   c(on_class = 1L, latest = 2L))
  DBI::dbExecute(d$con, sprintf('ALTER TABLE "%s" DROP COLUMN analyzer_version', SUMMARY_TABLE))
  expect_identical(.reread_todo(d$con, "0.5.3", c("p", "q"), character(0L), .RR_RULE), character(0L))
  empty <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(empty))
  expect_identical(.reread_todo(empty, "0.5.3", "p", character(0L), .RR_RULE), character(0L))
})

# ---- run_update under a build that reads patterns differently -------------------

# The calling test's analyzer: a stub of `build` that counts the exportPattern()
# lines of the NAMESPACE it is given.
.rr_stub <- function(build, reads = names(.VST_RELEASES), frame = parent.frame(), ...) {
  withr::local_envvar(
    RPKG_ANALYZER_BIN = .stub_analyzer_bin(
      withr::local_tempdir(.local_envir = frame), build, reads = c("0.0.1", reads),
      input_kind = ANALYZER_INPUT_KIND, stats = TRUE, detail = TRUE, content_by_version = TRUE,
      patterns = TRUE, ...),
    .local_envir = frame)
}

# The rule and one worker for the calling test, and sources for three packages:
# `older` has a pattern in 1.0 and 1.9 only, `every` in each version, `none` in none.
.rr_sources <- function(frame = parent.frame()) {
  .vst_local_run_env(frame)
  .local_global("ANALYZER_SAME_OUTPUT", .RR_SAME, frame = frame)
  .local_global("ANALYZER_REREAD", .RR_RULE, frame = frame)
  root <- withr::local_tempdir(.local_envir = frame)
  pattern <- "exportPattern(\"^a\")"
  spaces <- list(older = list(pattern, c(pattern, "export(b)"), "export(a)"),
                 every = list(pattern, pattern, pattern),
                 none  = list("export(a)", "export(a)", "export(a)"))
  for (p in names(spaces)) {
    src <- .vst_source(root, p, character(0L))
    for (i in 1:3) .vst_release(src, p, c("1.0", "1.9", "1.10")[[i]], spaces[[p]][[i]])
  }
  root
}
.RR_LATEST <- c(every = "1.10", none = "1.10", older = "1.10")

# "package version" of every row `build` wrote.
.rr_written_by <- function(out, build) {
  df <- .vst_query(out, sprintf('SELECT package, version FROM "%s" WHERE analyzer_version = ?',
                                SUMMARY_TABLE), params = list(build))
  sort(paste(df$package, df$version))
}

.rr_status <- function(out) jsonlite::fromJSON(file.path(out, "run-status.json"))

# .vs_rows() without the build that wrote each row, which a full walk changes.
.rr_rows <- function(out, pkg) {
  lapply(.vs_rows(out, pkg), function(df) df[, setdiff(names(df), "analyzer_version"), drop = FALSE])
}

test_that("the versions with a pattern are read again once, and no others", {
  root <- .rr_sources(); .rr_stub("0.5.2")
  out <- withr::local_tempdir()
  .vs_run(out, root, .RR_LATEST)
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.rr_status(out)$n_shard, 0L)
  full <- .vs_copy(out)

  .rr_stub("0.5.3")
  log <- attr(.vs_run(out, root, .RR_LATEST), "log")
  expect_true(any(grepl("^shard plan: 2 pkgs this shard", log)))
  expect_true(any(grepl(paste("^version skip: read 5 of 6 listed versions \\(class 5\\);",
                              "diffs redone: 0; queued with nothing read: 0$"), log)))
  expect_identical(.rr_written_by(out, "0.5.3"),
                   sort(c("every 1.0", "every 1.9", "every 1.10", "older 1.0", "older 1.9")))
  expect_identical(.rr_status(out)$n_latest_on_build, 3L)

  # Every table is as a walk of every version leaves it, the exports added and
  # removed by the version after a re-read one included.
  .vs_run(full, root, .RR_LATEST, skip = FALSE, requeue = names(.RR_LATEST))
  for (p in names(.RR_LATEST)) expect_identical(.rr_rows(out, p), .rr_rows(full, p), info = p)
  diff <- .vst_query(out, paste("SELECT exports_added, exports_removed FROM cran_api_history",
                                "WHERE package = 'older' AND version = '1.10'"))
  expect_identical(diff$exports_added, '["a"]')
  expect_identical(diff$exports_removed, '["pattern:^a","b"]')

  # Nothing is left for the next run, and a new release reads itself alone.
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.rr_status(out)$n_shard, 0L)
  expect_false(.rr_status(out)$changed)
  .vst_release(file.path(root, "every.git"), "every", "2.0", "exportPattern(\"^z\")")
  .vs_run(out, root, c(every = "2.0", none = "1.10", older = "1.10"))
  expect_identical(.vs_versions_read(out), 1L)
})

test_that("a pin moved back reads nothing again, and moved forward only what the old build wrote since", {
  root <- .rr_sources(); .rr_stub("0.5.3")
  out <- withr::local_tempdir()
  .vs_run(out, root, .RR_LATEST)
  .rr_stub("0.5.2")
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.rr_status(out)$n_shard, 0L)
  .vst_release(file.path(root, "every.git"), "every", "2.0", "exportPattern(\"^z\")")
  latest <- c(every = "2.0", none = "1.10", older = "1.10")
  .vs_run(out, root, latest)
  expect_identical(.rr_written_by(out, "0.5.2"), "every 2.0")
  .rr_stub("0.5.3")
  .vs_run(out, root, latest)
  expect_identical(.vs_versions_read(out), 1L)
  expect_identical(.rr_written_by(out, "0.5.2"), character(0L))
  .vs_run(out, root, latest)
  expect_identical(.rr_status(out)$n_shard, 0L)
})

test_that("a package the new build cannot read keeps its rows and is parked, and its row with no count is read again", {
  root <- .rr_sources(); .rr_stub("0.5.2")
  out <- withr::local_tempdir()
  .vs_run(out, root, .RR_LATEST)
  .vs_exec(out, sprintf('UPDATE "%s" SET export_patterns = NULL WHERE package = \'none\' AND version = \'1.0\'',
                        SUMMARY_TABLE))
  before <- .package_rows(out, "every")
  # 1.10 of `every` alone has a pattern in the newest version, so it alone fails.
  .rr_stub("0.5.3", reads = c("1.0", "1.9"))
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.rr_written_by(out, "0.5.3"), c("none 1.0", "older 1.0", "older 1.9"))
  expect_identical(.rr_status(out)$shard_failures, 1L)
  expect_identical(.package_rows(out, "every"), before)
  for (i in seq_len(MAX_TIMEOUT_FAILURES - 1L)) .vs_run(out, root, .RR_LATEST)
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.rr_status(out)$n_shard, 0L)
  expect_identical(.rr_status(out)$parked$timeout, 1L)
  expect_identical(.package_rows(out, "every"), before)
})

test_that("a version whose tag is gone, and one no analyzer has read, do not hold their package in the queue", {
  root <- .rr_sources(); .rr_stub("0.5.2", reads = c("1.9", "1.10"))
  out <- withr::local_tempdir()
  # 1.0 falls back to the R metrics until its read attempts run out.
  for (i in seq_len(MAX_ANALYZER_READ_ATTEMPTS)) .vs_run(out, root, .RR_LATEST)
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.rr_status(out)$n_shard, 0L)
  .vst_git(file.path(root, "every.git"), "tag", "-d", "1.9")

  .rr_stub("0.5.3", reads = c("1.9", "1.10"))
  # A shard at a time, as the workflow's loop takes them.
  for (left in 1:0) {
    .vs_run(out, root, .RR_LATEST, shard_size = 1L)
    expect_identical(.rr_status(out)[c("n_shard", "n_remaining")],
                     list(n_shard = 1L, n_remaining = left))
  }
  expect_identical(.rr_written_by(out, "0.5.3"), c("every 1.10", "older 1.9"))
  expect_identical(.rr_written_by(out, "0.5.2"), c("none 1.10", "none 1.9", "older 1.10"))
  expect_identical(.vst_query(out, sprintf(
    "SELECT version FROM \"%s\" WHERE package = 'every' ORDER BY version", SUMMARY_TABLE))$version,
    c("1.0", "1.10"))
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.rr_status(out)$n_shard, 0L)
})

test_that("an exported flag and export counts the analyzer leaves null are stored as NULL", {
  root <- .rr_sources(); .rr_stub("0.5.3", undecided = TRUE)
  out <- withr::local_tempdir()
  # Written whole first, then `older` is read again version by version.
  .vs_run(out, root, .RR_LATEST)
  .vs_exec(out, sprintf('UPDATE "%s" SET analyzer_version = \'0.5.2\', n_exports = 0 WHERE package = \'every\'',
                        SUMMARY_TABLE))
  .vs_exec(out, "UPDATE cran_functions SET exported = 0 WHERE package = 'every'")
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.vs_versions_read(out), 3L)
  counts <- .vst_query(out, sprintf(paste(
    "SELECT typeof(n_exports) a, typeof(n_internal) b, typeof(n_fns_r_exported) c,",
    "typeof(n_fns_r_not_exported) d, COUNT(*) n FROM \"%s\" GROUP BY 1, 2, 3, 4"), SUMMARY_TABLE))
  expect_identical(counts, data.frame(a = "null", b = "null", c = "null", d = "null", n = 9L))
  flags <- .vst_query(out, "SELECT package, typeof(exported) t FROM cran_functions ORDER BY package")
  expect_identical(flags, data.frame(package = c("every", "none", "older"), t = "null"))
})
