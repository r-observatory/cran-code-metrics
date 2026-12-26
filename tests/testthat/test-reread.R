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
