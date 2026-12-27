# tests/testthat/test-reread.R: a build of another output class reads every stored
# version again, once. Until it is done the database holds the rows of both builds.

.RR_OLD <- "0.5.3"
.RR_NEW <- "0.5.5"

# The calling test's analyzer: a stub of `build`.
.rr_stub <- function(build, reads = names(.VST_RELEASES), frame = parent.frame(), ...) {
  withr::local_envvar(
    RPKG_ANALYZER_BIN = .stub_analyzer_bin(
      withr::local_tempdir(.local_envir = frame), build, reads = c("0.0.1", reads),
      input_kind = ANALYZER_INPUT_KIND, stats = TRUE, detail = TRUE, content_by_version = TRUE,
      patterns = TRUE, ...),
    .local_envir = frame)
}

# Sources for the packages of `spaces`, each a list of its versions' NAMESPACE
# lines, and one worker for the calling test, with .RR_NEW alone in the class.
.rr_sources <- function(spaces, frame = parent.frame()) {
  .vst_local_run_env(frame)
  .local_global("ANALYZER_SAME_OUTPUT", .RR_NEW, frame = frame)
  root <- withr::local_tempdir(.local_envir = frame)
  for (p in names(spaces)) {
    src <- .vst_source(root, p, character(0L))
    for (i in seq_along(spaces[[p]])) {
      .vst_release(src, p, c("1.0", "1.9", "1.10")[[i]], spaces[[p]][[i]])
    }
  }
  root
}

# `short` has no 1.10.
.RR_SPACES <- list(
  pattern = list("exportPattern(\"^a\")", c("exportPattern(\"^a\")", "export(b)"), "export(a)"),
  plain   = list("export(a)", "export(a)", "export(a)"),
  short   = list("export(a)", "export(a, b)"))
.RR_LATEST <- c(pattern = "1.10", plain = "1.10", short = "1.9")

# "package version" of every row `build` wrote.
.rr_written_by <- function(out, build) {
  df <- .vst_query(out, sprintf('SELECT package, version FROM "%s" WHERE analyzer_version = ?',
                                SUMMARY_TABLE), params = list(build))
  sort(paste(df$package, df$version))
}

.rr_status <- function(out) jsonlite::fromJSON(file.path(out, "run-status.json"))

.rr_manifests <- function(out) {
  sapply(c("code", "data", "text"), function(series) {
    read_manifest_file(file.path(out, paste0(series, "-manifest.json")))
  }, simplify = FALSE)
}

# A package's rows without what a run changes in a row it does not read: the scan
# marker that queues the package, and the columns the new build adds, which are NULL.
.rr_kept <- function(out, pkg) {
  rows <- .package_rows(out, pkg)
  new <- names(.SUMMARY_054_COLS)
  lapply(rows, function(df) {
    expect_true(all(is.na(df[intersect(new, names(df))])))
    df[setdiff(names(df), c(new, "datasets_scanned"))]
  })
}

test_that("every version is read again once, a shard at a time, and no shard publishes less than the last", {
  root <- .rr_sources(.RR_SPACES); .rr_stub(.RR_OLD)
  out <- withr::local_tempdir()
  .vs_run(out, root, .RR_LATEST)
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.rr_status(out)$n_shard, 0L)
  full <- .vs_copy(out)
  # What an older parser of the NAMESPACE could have stored.
  .vs_exec(out, paste("UPDATE cran_api_history SET exports_removed = '[\"a\"]', n_exports = 0",
                      "WHERE package = 'plain' AND version = '1.9'"))
  before <- sapply(names(.RR_LATEST), function(p) .rr_kept(out, p), simplify = FALSE)
  published <- .rr_manifests(out)
  # The release before the first shard has no such table to count.
  published$code$tables$cran_external_calls <- NULL

  .rr_stub(.RR_NEW)
  for (k in 1:3) {
    log <- attr(.vs_run(out, root, .RR_LATEST, shard_size = 1L), "log")
    expect_true(any(grepl("^version skip: read [23] of [23] listed versions \\(class [23]\\)", log)))
    expect_true(any(grepl("1 functions, 1 edges, 1 external calls written", log, fixed = TRUE)))
    # How far the re-read is.
    status <- .rr_status(out)
    expect_identical(status[c("n_shard", "n_remaining", "n_latest_on_build")],
                     list(n_shard = 1L, n_remaining = 3L - k, n_latest_on_build = k))
    expect_true(status$changed)

    # The packages still to come have every row they had.
    read <- .vst_query(out, "SELECT DISTINCT package FROM cran_external_calls ORDER BY package")$package
    expect_length(read, k)
    for (p in setdiff(names(.RR_LATEST), read)) {
      expect_identical(.rr_kept(out, p)[names(before[[p]])], before[[p]], info = p)
    }

    now <- .rr_manifests(out)
    expect_identical(now$code$n_versions, 8L)
    expect_identical(now$code$tables$cran_external_calls, k)
    for (series in names(now)) {
      expect_identical(retention_violations(series, now[[series]], published[[series]]),
                       character(0L), info = paste(series, k))
    }
    published <- now
  }
  expect_length(.rr_written_by(out, .RR_NEW), 8L)
  expect_identical(.vst_query(out, "SELECT * FROM cran_external_calls ORDER BY package")$version,
                   unname(.RR_LATEST))
  expect_identical(.vst_query(out, sprintf('SELECT DISTINCT n_external_calls n FROM "%s"', SUMMARY_TABLE))$n, 2L)

  # Every table is as a walk of every version leaves it, and nothing is left to do.
  .vs_run(full, root, .RR_LATEST, skip = FALSE, requeue = names(.RR_LATEST))
  for (p in names(.RR_LATEST)) expect_identical(.vs_rows(out, p), .vs_rows(full, p), info = p)
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.rr_status(out)$n_shard, 0L)
  expect_false(.rr_status(out)$changed)
  # A new release then reads itself alone.
  .vst_release(file.path(root, "plain.git"), "plain", "2.0", "export(a)")
  .vs_run(out, root, c(pattern = "1.10", plain = "2.0", short = "1.9"))
  expect_identical(.vs_versions_read(out), 1L)
})

test_that("a package the new build cannot read keeps its rows and is parked", {
  root <- .rr_sources(.RR_SPACES); .rr_stub(.RR_OLD)
  out <- withr::local_tempdir()
  .vs_run(out, root, .RR_LATEST)
  before <- lapply(c("pattern", "plain"), function(p) .rr_kept(out, p))
  # 1.10 cannot be read, and `short` does not have it.
  .rr_stub(.RR_NEW, reads = c("1.0", "1.9"))
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.rr_written_by(out, .RR_NEW), c("short 1.0", "short 1.9"))
  expect_identical(.rr_status(out)$shard_failures, 2L)
  expect_identical(.rr_status(out)$n_latest_on_build, 1L)
  for (i in seq_len(MAX_TIMEOUT_FAILURES - 1L)) .vs_run(out, root, .RR_LATEST)
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.rr_status(out)$n_shard, 0L)
  expect_identical(.rr_status(out)$parked$timeout, 2L)
  after <- lapply(c("pattern", "plain"), function(p) .rr_kept(out, p))
  expect_identical(Map(function(now, then) now[names(then)], after, before), before)
})

test_that("a package that left the list is read again once, after the packages of the list", {
  root <- .rr_sources(.RR_SPACES); .rr_stub(.RR_OLD)
  out <- withr::local_tempdir()
  .vs_run(out, root, .RR_LATEST)
  before <- .rr_kept(out, "pattern")

  .rr_stub(.RR_NEW)
  listed <- .RR_LATEST[c("plain", "short")]
  for (k in 1:2) .vs_run(out, root, listed, shard_size = 1L)
  # `pattern` sorts first and is still to come.
  expect_identical(.rr_written_by(out, .RR_OLD), paste("pattern", c("1.0", "1.10", "1.9")))
  expect_identical(.rr_status(out)[c("n_universe", "n_remaining", "n_latest_on_build")],
                   list(n_universe = 2L, n_remaining = 1L, n_latest_on_build = 2L))
  expect_false(.rr_status(out)$bootstrap_complete)
  # A list that could not be fetched names nobody, and nobody has left it.
  .vs_run(out, root, .RR_LATEST[0L])
  expect_identical(.rr_status(out)$n_shard, 0L)
  expect_identical(.rr_kept(out, "pattern")[names(before)], before)

  .vs_run(out, root, listed, shard_size = 1L)
  expect_length(.rr_written_by(out, .RR_NEW), 8L)
  expect_identical(.rr_status(out)$n_latest_on_build, 3L)
  expect_true(.rr_status(out)$bootstrap_complete)
  .vs_run(out, root, listed)
  expect_identical(.rr_status(out)$n_shard, 0L)
  expect_false(.rr_status(out)$changed)
})

test_that("a package that left the list and cannot be fetched keeps its rows and is parked", {
  root <- .rr_sources(.RR_SPACES); .rr_stub(.RR_OLD)
  out <- withr::local_tempdir()
  .vs_run(out, root, .RR_LATEST)
  before <- .rr_kept(out, "pattern")
  file.rename(file.path(root, "pattern.git"), file.path(root, "taken-away.git"))

  .rr_stub(.RR_NEW)
  listed <- .RR_LATEST[c("plain", "short")]
  for (i in seq_len(MAX_CLONE_FAILURES)) {
    .vs_run(out, root, listed)
    expect_identical(.rr_status(out)$shard_failures, 1L)
  }
  expect_identical(.rr_status(out)$parked$fetch, 1L)
  .vs_run(out, root, listed)
  expect_identical(.rr_status(out)[c("n_shard", "n_remaining", "n_latest_on_build")],
                   list(n_shard = 0L, n_remaining = 0L, n_latest_on_build = 2L))
  expect_true(.rr_status(out)$bootstrap_complete)
  expect_identical(.rr_kept(out, "pattern")[names(before)], before)
})

test_that("a version whose tag is gone, and one no analyzer has read, do not hold their package in the queue", {
  root <- .rr_sources(.RR_SPACES[c("pattern", "plain")]); .rr_stub(.RR_OLD, reads = c("1.9", "1.10"))
  latest <- .RR_LATEST[c("pattern", "plain")]
  out <- withr::local_tempdir()
  # 1.0 falls back to the R metrics until its read attempts run out.
  for (i in seq_len(MAX_ANALYZER_READ_ATTEMPTS + 1L)) .vs_run(out, root, latest)
  expect_identical(.rr_status(out)$n_shard, 0L)
  .vst_git(file.path(root, "plain.git"), "tag", "-d", "1.9")

  # The new build has its own attempts at 1.0.
  .rr_stub(.RR_NEW, reads = c("1.9", "1.10"))
  for (i in seq_len(MAX_ANALYZER_READ_ATTEMPTS + 1L)) .vs_run(out, root, latest)
  expect_identical(.rr_status(out)$n_shard, 0L)
  expect_identical(.rr_written_by(out, .RR_NEW), c("pattern 1.10", "pattern 1.9", "plain 1.10"))
  expect_identical(.rr_written_by(out, .RR_OLD), character(0L))
})

test_that("an exported flag and export counts the analyzer leaves null are stored as NULL", {
  root <- .rr_sources(.RR_SPACES); .rr_stub(.RR_NEW, undecided = TRUE)
  out <- withr::local_tempdir()
  # Written whole first, then two versions of `plain` are read again beside the third.
  .vs_run(out, root, .RR_LATEST)
  .vs_exec(out, sprintf(paste('UPDATE "%s" SET analyzer_version = \'0.5.3\', n_exports = 0',
                              "WHERE package = 'plain' AND version != '1.0'"), SUMMARY_TABLE))
  .vs_exec(out, "UPDATE cran_functions SET exported = 0 WHERE package = 'plain'")
  .vs_run(out, root, .RR_LATEST)
  expect_identical(.vs_versions_read(out), 2L)
  counts <- .vst_query(out, sprintf(paste(
    "SELECT typeof(n_exports) a, typeof(n_internal) b, typeof(n_fns_r_exported) c,",
    "typeof(n_fns_r_not_exported) d, COUNT(*) n FROM \"%s\" GROUP BY 1, 2, 3, 4"), SUMMARY_TABLE))
  expect_identical(counts, data.frame(a = "null", b = "null", c = "null", d = "null", n = 8L))
  flags <- .vst_query(out, "SELECT package, typeof(exported) t FROM cran_functions ORDER BY package")
  expect_identical(flags, data.frame(package = names(.RR_LATEST), t = "null"))
})

# The API history of a package, and the summary columns computed from it.
.rr_api <- function(out, pkg) {
  list(.vst_query(out, paste("SELECT version, exports_added, exports_removed, n_exports",
                             "FROM cran_api_history WHERE package = ? ORDER BY version"), list(pkg)),
       .vst_query(out, sprintf('SELECT version, %s FROM "%s" WHERE package = ? ORDER BY version',
                               paste(.CROSS_VERSION_COLS, collapse = ", "), SUMMARY_TABLE), list(pkg)))
}

test_that("a NAMESPACE that is not UTF-8, or a name in backticks, shows no export as removed or added", {
  latin1 <- rawToChar(c(charToRaw("# caf"), as.raw(0xe9)))
  root <- .rr_sources(list(
    latin  = list("export(a)", c(latin1, "export(a)"), "export(a)"),
    ticks  = list("export(a)", "export(`a`)", "export(a)"),
    ticked = list(c("exportPattern(\"^z\")", "export(`a`)"), "export(a)", "export(a)"),
    plain  = .RR_SPACES$plain))
  .rr_stub(.RR_NEW)
  out <- withr::local_tempdir()
  .vs_run(out, root, c(latin = "1.10", plain = "1.10", ticked = "1.10", ticks = "1.10"))
  same <- .rr_api(out, "plain")
  expect_identical(same[[1L]]$n_exports, c(1L, 1L, 1L))
  expect_identical(same[[2L]]$is_breaking, c(0L, 0L, 0L))
  for (p in c("latin", "ticks")) expect_identical(.rr_api(out, p), same, info = p)
  expect_identical(.rr_api(out, "ticked")[[1L]]$exports_removed, c("[]", "[]", '["pattern:^z"]'))
})

# ---- The names of the deprecated functions -------------------------------------

test_that("the packages to read for their deprecated functions are those with a call and older rows", {
  con <- open_or_init_db(withr::local_tempfile(fileext = ".db"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_identical(.deprecations_todo(con), character(0L))
  state <- data.frame(
    package = c("counted", "done", "lifecycle", "named", "named", "none", "null"),
    version = c("1.0", "1.0", "1.0", "1.0", "1.1", "1.0", "1.0"),
    deprecated = c("[]", '["f"]', "[]", '["f"]', "[]", "[]", '["f"]'),
    uses_lifecycle = c(0L, 1L, 1L, 0L, 0L, 0L, 0L),
    rows_generation = c(2L, 3L, 2L, 2L, 2L, 2L, NA))
  DBI::dbAppendTable(con, VERSION_STATE_TABLE, state)
  rows <- state[c("package", "version")]
  DBI::dbWriteTable(con, SUMMARY_TABLE, rows)
  want <- c("lifecycle", "named", "null")
  expect_identical(.deprecations_todo(con), want)
  # The analyzer counts the functions with a call whose first argument has no quotes.
  rows$n_deprecated_functions <- c(1L, 1L, 0L, 0L, 0L, 0L, NA)
  DBI::dbWriteTable(con, SUMMARY_TABLE, rows, overwrite = TRUE)
  expect_identical(.deprecations_todo(con), c("counted", want))
})

test_that("packages with a deprecation call are read again once, and have no figures from the old names", {
  spaces <- list("export(a)", "export(a, b)", "export(a)")
  root <- .rr_sources(list(early = spaces, late = spaces, quiet = list("export(a)")))
  .rr_stub(.RR_NEW)
  latest <- c(early = "1.10", late = "1.10", quiet = "1.0")
  out <- withr::local_tempdir()
  .vs_run(out, root, latest)
  full <- .vs_copy(out)
  # The rows as they were: b is .Deprecated("a") in 1.9 and gone from 1.10.
  .vs_exec(out, c(
    "UPDATE cran_version_state SET rows_generation = 2",
    "UPDATE cran_version_state SET deprecated = '[\"a\"]' WHERE version != '1.0'",
    sprintf('UPDATE "%s" SET cold_removal_rate = 1 WHERE version = \'1.10\'', SUMMARY_TABLE)))
  figures <- function() {
    .vst_query(out, sprintf(paste(
      "SELECT cold_removal_rate rate, deprecation_infrastructure_maturity maturity",
      'FROM "%s" WHERE latest_release_date IS NOT NULL ORDER BY package'), SUMMARY_TABLE))
  }

  # A list that could not be fetched starts nothing.
  .vs_run(out, root, latest[0L], shard_size = 1L)
  expect_identical(.rr_status(out)$n_shard, 0L)

  # `late` has left CRAN's list.
  listed <- latest[c("early", "quiet")]
  .vs_run(out, root, listed, shard_size = 1L)
  expect_identical(.rr_status(out)[c("n_shard", "n_remaining")], list(n_shard = 1L, n_remaining = 1L))
  expect_false(.rr_status(out)$bootstrap_complete)
  expect_identical(figures(), data.frame(rate = c(0, NA, NA), maturity = c(2L, NA, 0L)))
  .vs_run(out, root, listed, shard_size = 1L)
  expect_identical(figures(), data.frame(rate = c(0, 0, NA), maturity = c(2L, 2L, 0L)))
  for (p in c("early", "late")) expect_identical(.vs_rows(out, p), .vs_rows(full, p), info = p)

  # `quiet` has no such call: its rows stand, and nothing is left to do.
  expect_identical(.vst_state(out, "quiet")$rows_generation, 2L)
  .vs_run(out, root, listed)
  expect_identical(.rr_status(out)[c("n_shard", "n_remaining")], list(n_shard = 0L, n_remaining = 0L))
  expect_false(.rr_status(out)$changed)
})

test_that("a version whose tag is gone leaves the queue for the deprecated functions", {
  root <- .rr_sources(list(plain = list("export(a)", "export(a, b)", "export(a)")))
  .rr_stub(.RR_NEW)
  out <- withr::local_tempdir()
  .vs_run(out, root, c(plain = "1.10"))
  .vs_exec(out, "UPDATE cran_version_state SET rows_generation = 2")
  .vst_git(file.path(root, "plain.git"), "tag", "-d", "1.9")
  .vs_run(out, root, c(plain = "1.10"))
  expect_identical(.rr_status(out)$n_shard, 1L)
  expect_identical(.vst_state(out, "plain")$rows_generation, c(3L, 3L))
  .vs_run(out, root, c(plain = "1.10"))
  expect_identical(.rr_status(out)[c("n_shard", "n_remaining")], list(n_shard = 0L, n_remaining = 0L))
})

test_that("a package that cannot be read for its deprecated functions stays without the figures", {
  root <- .rr_sources(list(plain = list("export(a)", "export(a, b)", "export(a)")))
  .rr_stub(.RR_NEW)
  out <- withr::local_tempdir()
  .vs_run(out, root, c(plain = "1.10"))
  .vs_exec(out, "UPDATE cran_version_state SET rows_generation = 2")
  file.rename(file.path(root, "plain.git"), file.path(root, "taken-away.git"))
  for (i in seq_len(MAX_CLONE_FAILURES)) .vs_run(out, root, c(plain = "1.10"))
  .vs_run(out, root, c(plain = "1.10"))
  expect_identical(.rr_status(out)$n_shard, 0L)
  expect_identical(.rr_status(out)$parked$fetch, 1L)
  expect_true(is.na(.vst_query(out, sprintf(
    'SELECT cold_removal_rate r FROM "%s" WHERE version = \'1.10\'', SUMMARY_TABLE))$r))
})

test_that("a repository without version tags is parked like one that cannot be fetched", {
  root <- .rr_sources(list(plain = list("export(a)", "export(a, b)", "export(a)")))
  .rr_stub(.RR_NEW)
  out <- withr::local_tempdir()
  .vs_run(out, root, c(plain = "1.10"))
  .vs_exec(out, "UPDATE cran_version_state SET rows_generation = 2")
  before <- .vst_state(out, "plain")
  for (v in c("1.0", "1.9", "1.10")) .vst_git(file.path(root, "plain.git"), "tag", "-d", v)
  for (i in seq_len(MAX_CLONE_FAILURES)) {
    log <- attr(.vs_run(out, root, c(plain = "1.10")), "log")
    expect_identical(.rr_status(out)$shard_failures, 1L)
    expect_true(any(grepl("FAIL plain: clone .*the repository has no version tags", log)))
  }
  .vs_run(out, root, c(plain = "1.10"))
  expect_identical(.rr_status(out)$n_shard, 0L)
  expect_identical(.rr_status(out)$parked$fetch, 1L)
  expect_identical(.vst_state(out, "plain"), before)
})

# What a run says is still to be read for its deprecated functions.
.rr_queue_line <- function(out, root, latest) {
  .local_global("WORK_DIR", withr::local_tempdir())
  .local_global("ANALYSIS_CORES", 1L)
  io <- list(
    package_list = function() data.frame(package = names(latest), latest_version = unname(latest)),
    clone = function(pkg, dest) clone_package(pkg, dest, base = root))
  capture.output(said <- capture_messages(suppressWarnings(run_update(io, out))))
  trimws(sub("^packages to re-read for their deprecated functions:", "",
             grep("their deprecated functions:", said, value = TRUE)))
}

test_that("the log counts the packages still to read, one that failed in this run included, and the parked", {
  spaces <- list("export(a)", "export(a, b)", "export(a)")
  root <- .rr_sources(list(gone = spaces, plain = spaces))
  .rr_stub(.RR_NEW)
  latest <- c(gone = "1.10", plain = "1.10")
  out <- withr::local_tempdir()
  .vs_run(out, root, latest)
  .vs_exec(out, "UPDATE cran_version_state SET rows_generation = 2")
  file.rename(file.path(root, "gone.git"), file.path(root, "taken-away.git"))
  in_run <- function(id) {
    withr::with_envvar(c(PIPELINE_RUN_ID = id), .rr_queue_line(out, root, latest))
  }
  expect_identical(in_run("r1"), "2, and 0 parked")
  # The next shard of the same run leaves `gone` for a later run.
  expect_identical(in_run("r1"), "1, and 0 parked")
  expect_identical(.rr_status(out)$n_shard, 0L)
  for (i in seq_len(MAX_CLONE_FAILURES - 1L)) in_run(paste0("again", i))
  expect_identical(in_run("last"), "0, and 1 parked")
})

test_that("a package with a call and no state row has no figures, and is not queued", {
  root <- .rr_sources(list(plain = list("export(a)", "export(a, b)", "export(a)")))
  .rr_stub(.RR_NEW)
  out <- withr::local_tempdir()
  .vs_run(out, root, c(plain = "1.10"))
  figures <- function() {
    .vst_query(out, sprintf(paste(
      "SELECT cold_removal_rate rate, deprecation_infrastructure_maturity maturity",
      'FROM "%s" WHERE version = \'1.10\''), SUMMARY_TABLE))
  }
  .vs_exec(out, sprintf('ALTER TABLE "%s" ADD COLUMN n_deprecated_functions INTEGER DEFAULT 0',
                        SUMMARY_TABLE))
  .vs_exec(out, "DELETE FROM cran_version_state")
  .vs_run(out, root, c(plain = "1.10"))
  expect_identical(figures(), data.frame(rate = 0, maturity = 2L))
  .vs_exec(out, sprintf('UPDATE "%s" SET n_deprecated_functions = 1 WHERE version != \'1.0\'',
                        SUMMARY_TABLE))
  .vs_run(out, root, c(plain = "1.10"))
  expect_identical(.rr_status(out)$n_shard, 0L)
  expect_identical(figures(), data.frame(rate = NA_real_, maturity = NA_integer_))
})

test_that("a rate over nothing but patterns goes, and one over a name stays", {
  con <- open_or_init_db(withr::local_tempfile(fileext = ".db"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_identical(.drop_pattern_rates(con), 0L)
  # Rows from before the two figures have nothing to take back.
  DBI::dbWriteTable(con, SUMMARY_TABLE, data.frame(package = "old", version = "1.0"))
  expect_identical(.drop_pattern_rates(con), 0L)
  expect_identical(.withdraw_deprecation_figures(con, "old"), 0L)
  DBI::dbRemoveTable(con, SUMMARY_TABLE)
  pkgs <- c("both", "named", "pattern")
  DBI::dbWriteTable(con, SUMMARY_TABLE,
                    data.frame(package = pkgs, version = "1.1", cold_removal_rate = 1,
                               deprecation_infrastructure_maturity = 0L))
  DBI::dbAppendTable(con, "cran_api_history", data.frame(
    package = pkgs, version = "1.1", exports_added = "[]",
    exports_removed = c('["pattern:^a","b"]', '["b"]', '["pattern:^a"]'), n_exports = 0L))
  expect_identical(.drop_pattern_rates(con), 1L)
  expect_identical(DBI::dbGetQuery(con, sprintf('SELECT cold_removal_rate r FROM "%s" ORDER BY package',
                                                SUMMARY_TABLE))$r, c(1, 1, NA))
  expect_identical(.drop_pattern_rates(con), 0L)
})
