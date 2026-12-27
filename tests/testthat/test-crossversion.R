# tests/testthat/test-crossversion.R
# Cross-version (temporal) metric tests for add_cross_version_metrics() and
# deprecation_signals().
#
# Run via:
#   Rscript -e 'library(testthat); source("scripts/config.R");
#     source("scripts/git.R"); source("scripts/context.R");
#     for (f in list.files("scripts/metrics", pattern="[.]R$", full.names=TRUE)) source(f);
#     source("scripts/analyze.R");
#     testthat::test_file("tests/testthat/test-crossversion.R")'

# ---------------------------------------------------------------------------
# Synthetic fixtures used across tests
# ---------------------------------------------------------------------------

.make_summary <- function() {
  data.frame(
    package  = "testpkg",
    version  = c("1.0.0", "1.0.1", "1.1.0", "2.0.0"),
    released = c("2020-01-01", "2020-02-01", "2020-04-01", "2021-01-01"),
    dep_list = c(
      '["rlang"]',
      '["rlang","cli"]',
      '["rlang","cli"]',
      '["rlang"]'
    ),
    authors = c(
      '[{"given":"Alice","family":"Smith","roles":["aut"]}]',
      '[{"given":"Alice","family":"Smith","roles":["aut"]}]',
      '[{"given":"Alice","family":"Smith","roles":["aut"]},{"given":"Bob","family":"Jones","roles":["ctb"]}]',
      '[{"given":"Alice","family":"Smith","roles":["aut"]},{"given":"Bob","family":"Jones","roles":["ctb"]}]'
    ),
    stringsAsFactors = FALSE
  )
}

.make_api <- function() {
  data.frame(
    package         = "testpkg",
    version         = c("1.0.0", "1.0.1", "1.1.0", "2.0.0"),
    exports_added   = c('["foo"]', '[]', '["bar"]', '[]'),
    exports_removed = c('[]',      '["baz"]', '[]', '["bar"]'),
    n_exports       = c(1L, 0L, 1L, 0L),
    stringsAsFactors = FALSE
  )
}

# Deprecation series:
#  v1 (1.0.0) : no deprecation signals
#  v2 (1.0.1) : removed "baz" - no prior deprecation -> cold
#  v3 (1.1.0) : deprecates "bar" via base .Deprecated
#  v4 (2.0.0) : removed "bar" - was deprecated in v3 -> warm
.make_dep_series <- function() {
  list(
    list(symbols = character(0L), uses_lifecycle = FALSE),
    list(symbols = character(0L), uses_lifecycle = FALSE),
    list(symbols = "bar",         uses_lifecycle = FALSE),
    list(symbols = character(0L), uses_lifecycle = FALSE)
  )
}

# ---------------------------------------------------------------------------
# 1. bump_type
# ---------------------------------------------------------------------------

test_that("bump_type is initial for first version, then correct for subsequent", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_equal(res$bump_type[1L], "initial")
  expect_equal(res$bump_type[2L], "patch")   # 1.0.0 -> 1.0.1
  expect_equal(res$bump_type[3L], "minor")   # 1.0.1 -> 1.1.0
  expect_equal(res$bump_type[4L], "major")   # 1.1.0 -> 2.0.0
})

test_that("bump_type classifies dash- and underscore-separated versions", {
  s <- data.frame(
    package  = "p",
    version  = c("1.0-0", "1.0-1", "1_1_0", "2_0_0"),
    released = c("2020-01-01", "2020-02-01", "2020-03-01", "2021-01-01"),
    stringsAsFactors = FALSE
  )
  a <- data.frame(
    package = "p", version = s$version,
    exports_added = rep('[]', 4L), exports_removed = rep('[]', 4L),
    n_exports = 0L, stringsAsFactors = FALSE
  )
  res <- add_cross_version_metrics(s, a, vector("list", 4L))
  expect_equal(res$bump_type[1L], "initial")
  expect_equal(res$bump_type[2L], "patch")
  expect_equal(res$bump_type[3L], "minor")
  expect_equal(res$bump_type[4L], "major")
})

test_that("malformed version string yields bump_type 'other'", {
  s <- data.frame(
    package = "p", version = c("1.0.0", "BROKEN"),
    released = c("2020-01-01", "2020-06-01"),
    stringsAsFactors = FALSE
  )
  a <- data.frame(
    package = "p", version = s$version,
    exports_added = rep('[]', 2L), exports_removed = rep('[]', 2L),
    n_exports = 0L, stringsAsFactors = FALSE
  )
  res <- add_cross_version_metrics(s, a, vector("list", 2L))
  expect_equal(res$bump_type[2L], "other")
})

# ---------------------------------------------------------------------------
# 2. exports counts, is_breaking, bump_fidelity_ok
# ---------------------------------------------------------------------------

test_that("exports_added_n and exports_removed_n match api_df JSON lengths", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_equal(res$exports_added_n[1L],   1L)  # ["foo"]
  expect_equal(res$exports_removed_n[2L], 1L)  # ["baz"]
  expect_equal(res$exports_added_n[3L],   1L)  # ["bar"]
  expect_equal(res$exports_removed_n[4L], 1L)  # ["bar"]
  expect_equal(res$exports_added_n[2L],   0L)  # []
})

test_that("is_breaking is TRUE only when exports are removed", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_false(res$is_breaking[1L])   # initial: no removals
  expect_true( res$is_breaking[2L])   # baz removed
  expect_false(res$is_breaking[3L])   # addition only
  expect_true( res$is_breaking[4L])   # bar removed
})

test_that("bump_fidelity_ok is NA for first version", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_true(is.na(res$bump_fidelity_ok[1L]))
})

test_that("bump_fidelity_ok is FALSE when removal occurs under a patch bump", {
  # v2 (1.0.1): patch bump but removes "baz" -> fidelity violation
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_false(res$bump_fidelity_ok[2L])
})

test_that("bump_fidelity_ok is TRUE when addition occurs under a minor bump", {
  # v3 (1.1.0): minor bump with addition -> OK
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_true(res$bump_fidelity_ok[3L])
})

test_that("bump_fidelity_ok is TRUE when removal occurs under a major bump", {
  # v4 (2.0.0): major bump with removal -> OK
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_true(res$bump_fidelity_ok[4L])
})

# ---------------------------------------------------------------------------
# 3. release_cadence_days
# ---------------------------------------------------------------------------

test_that("release_cadence_days is median of inter-release gaps in days", {
  # dates: 2020-01-01, 2020-02-01, 2020-04-01, 2021-01-01
  # diffs: 31, 60, 275  -> median = 60
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_equal(res$release_cadence_days[4L], 60)
  # NA on earlier rows
  expect_true(is.na(res$release_cadence_days[1L]))
  expect_true(is.na(res$release_cadence_days[2L]))
})

test_that("release_cadence_days is NA when fewer than 2 versions", {
  s <- data.frame(
    package = "p", version = "1.0.0", released = "2020-01-01",
    stringsAsFactors = FALSE
  )
  a <- data.frame(
    package = "p", version = "1.0.0",
    exports_added = '["x"]', exports_removed = '[]',
    n_exports = 1L, stringsAsFactors = FALSE
  )
  res <- add_cross_version_metrics(s, a, list(list(symbols = character(0L), uses_lifecycle = FALSE)))
  expect_true(is.na(res$release_cadence_days[1L]))
})

# ---------------------------------------------------------------------------
# 4. dependency_drift
# ---------------------------------------------------------------------------

test_that("dependency_drift counts dep additions and removals across history", {
  # 1.0.0 -> 1.0.1: added cli (+1)
  # 1.0.1 -> 1.1.0: no change  (0)
  # 1.1.0 -> 2.0.0: removed cli (+1)
  # Total = 2
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_equal(res$dependency_drift[4L], 2L)
  expect_true(is.na(res$dependency_drift[1L]))
})

test_that("dependency_drift is 0 when deps never change", {
  s <- .make_summary()
  s$dep_list <- rep('["rlang"]', 4L)
  res <- add_cross_version_metrics(s, .make_api(), .make_dep_series())
  expect_equal(res$dependency_drift[4L], 0L)
})

# ---------------------------------------------------------------------------
# 5. authors_added_later
# ---------------------------------------------------------------------------

test_that("authors_added_later counts identities new after the first version", {
  # Bob Jones appears first in v3 but not in v1
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_equal(res$authors_added_later[4L], 1L)
  expect_true(is.na(res$authors_added_later[1L]))
})

test_that("authors_added_later is 0 when authorship is stable", {
  s <- .make_summary()
  s$authors <- rep(
    '[{"given":"Alice","family":"Smith","roles":["aut"]}]', 4L
  )
  res <- add_cross_version_metrics(s, .make_api(), .make_dep_series())
  expect_equal(res$authors_added_later[4L], 0L)
})

# ---------------------------------------------------------------------------
# 6. cold_removal_rate
# ---------------------------------------------------------------------------

test_that("cold_removal_rate is 1 when all removals have no prior deprecation signal", {
  # Build a 2-version scenario: v1 has foo; v2 removes foo with no prior depr
  s <- data.frame(
    package = "p", version = c("1.0.0", "2.0.0"),
    released = c("2020-01-01", "2021-01-01"),
    stringsAsFactors = FALSE
  )
  a <- data.frame(
    package = "p", version = c("1.0.0", "2.0.0"),
    exports_added   = c('["foo"]', '[]'),
    exports_removed = c('[]',      '["foo"]'),
    n_exports = c(1L, 0L), stringsAsFactors = FALSE
  )
  dep <- list(
    list(symbols = character(0L), uses_lifecycle = FALSE),
    list(symbols = character(0L), uses_lifecycle = FALSE)
  )
  res <- add_cross_version_metrics(s, a, dep)
  expect_equal(res$cold_removal_rate[2L], 1.0)
})

test_that("cold_removal_rate is 0 when all removed exports were previously deprecated", {
  # v2 removes foo and foo was in v1's deprecation symbols
  s <- data.frame(
    package = "p", version = c("1.0.0", "2.0.0"),
    released = c("2020-01-01", "2021-01-01"),
    stringsAsFactors = FALSE
  )
  a <- data.frame(
    package = "p", version = c("1.0.0", "2.0.0"),
    exports_added   = c('["foo"]', '[]'),
    exports_removed = c('[]',      '["foo"]'),
    n_exports = c(1L, 0L), stringsAsFactors = FALSE
  )
  dep <- list(
    list(symbols = "foo", uses_lifecycle = FALSE),
    list(symbols = character(0L), uses_lifecycle = FALSE)
  )
  res <- add_cross_version_metrics(s, a, dep)
  expect_equal(res$cold_removal_rate[2L], 0.0)
})

test_that("cold_removal_rate is NA when there are no removals across all versions", {
  s <- data.frame(
    package = "p", version = c("1.0.0", "2.0.0"),
    released = c("2020-01-01", "2021-01-01"),
    stringsAsFactors = FALSE
  )
  a <- data.frame(
    package = "p", version = c("1.0.0", "2.0.0"),
    exports_added   = c('["foo"]', '["bar"]'),
    exports_removed = c('[]',      '[]'),
    n_exports = c(1L, 2L), stringsAsFactors = FALSE
  )
  res <- add_cross_version_metrics(s, a, vector("list", 2L))
  expect_true(is.na(res$cold_removal_rate[2L]))
})

test_that("cold_removal_rate is 0.5 when half the removals had prior deprecation", {
  # v2 removes foo (cold) and bar (warm, deprecated in v1)
  s <- data.frame(
    package = "p", version = c("1.0.0", "2.0.0"),
    released = c("2020-01-01", "2021-01-01"),
    stringsAsFactors = FALSE
  )
  a <- data.frame(
    package = "p", version = c("1.0.0", "2.0.0"),
    exports_added   = c('["foo","bar"]', '[]'),
    exports_removed = c('[]',            '["foo","bar"]'),
    n_exports = c(2L, 0L), stringsAsFactors = FALSE
  )
  dep <- list(
    list(symbols = "bar", uses_lifecycle = FALSE),  # only bar deprecated
    list(symbols = character(0L), uses_lifecycle = FALSE)
  )
  res <- add_cross_version_metrics(s, a, dep)
  expect_equal(res$cold_removal_rate[2L], 0.5)
})

# The rate of a package whose versions remove `removed`, one JSON array each, and
# whose versions before the last mark `marked` as deprecated.
.xv_rate <- function(removed, marked) {
  n <- length(removed)
  v <- sprintf("%d.0.0", seq_len(n))
  res <- add_cross_version_metrics(
    data.frame(package = "p", version = v, stringsAsFactors = FALSE),
    data.frame(package = "p", version = v, exports_added = "[]", exports_removed = removed,
               n_exports = 1L, stringsAsFactors = FALSE),
    lapply(marked, function(s) list(symbols = s, uses_lifecycle = FALSE)))
  res$cold_removal_rate[[n]]
}

test_that("only a mark in the version just before a removal counts for cold_removal_rate", {
  gone <- c("[]", "[]", '["foo"]')
  expect_identical(.xv_rate(gone, list(character(0L), "foo")), 0)
  expect_identical(.xv_rate(gone, list("foo", "foo")), 0)
  expect_identical(.xv_rate(gone, list("foo", character(0L))), 1)
})

test_that("a pattern that left NAMESPACE is no removed export for cold_removal_rate", {
  expect_identical(.xv_rate(c("[]", '["pattern:^[a-z]+"]'), list(character(0L))), NA_real_)
  expect_identical(.xv_rate(c("[]", '["pattern:^[a-z]+","foo"]'), list("foo")), 0)
})

# ---------------------------------------------------------------------------
# 7. deprecation_infrastructure_maturity
# ---------------------------------------------------------------------------

test_that("deprecation_infrastructure_maturity is 0 with no deprecation signals ever", {
  res <- add_cross_version_metrics(
    .make_summary(), .make_api(),
    replicate(4L, list(symbols = character(0L), uses_lifecycle = FALSE), simplify = FALSE)
  )
  expect_equal(res$deprecation_infrastructure_maturity[4L], 0L)
})

test_that("deprecation_infrastructure_maturity is 1 when only base .Deprecated used", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  # v3 has symbols = "bar", uses_lifecycle = FALSE
  expect_equal(res$deprecation_infrastructure_maturity[4L], 1L)
})

test_that("deprecation_infrastructure_maturity is 2 when lifecycle is used", {
  dep <- list(
    list(symbols = character(0L), uses_lifecycle = FALSE),
    list(symbols = character(0L), uses_lifecycle = FALSE),
    list(symbols = "bar",         uses_lifecycle = TRUE),   # lifecycle used in v3
    list(symbols = character(0L), uses_lifecycle = FALSE)
  )
  res <- add_cross_version_metrics(.make_summary(), .make_api(), dep)
  expect_equal(res$deprecation_infrastructure_maturity[4L], 2L)
})

# ---------------------------------------------------------------------------
# 8. Package-level columns on latest row, NA on earlier rows
# ---------------------------------------------------------------------------

test_that("n_versions and other package-level columns are on the latest row only", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  n   <- nrow(res)

  # Latest row has non-NA values
  expect_equal(res$n_versions[n], 4L)
  expect_false(is.na(res$first_release_date[n]))
  expect_false(is.na(res$latest_release_date[n]))

  # Earlier rows have NA
  for (i in seq_len(n - 1L)) {
    expect_true(is.na(res$n_versions[i]))
    expect_true(is.na(res$dependency_drift[i]))
    expect_true(is.na(res$authors_added_later[i]))
    expect_true(is.na(res$release_cadence_days[i]))
  }
})

test_that("first_release_date and latest_release_date are correct", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  n   <- nrow(res)
  expect_equal(res$first_release_date[n],  "2020-01-01")
  expect_equal(res$latest_release_date[n], "2021-01-01")
})

# ---------------------------------------------------------------------------
# 8b. detail_scanned convergence marker
# ---------------------------------------------------------------------------

test_that("detail_scanned marks the latest row TRUE and leaves older rows NA", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  n   <- nrow(res)
  expect_true(isTRUE(res$detail_scanned[n]))
  for (i in seq_len(n - 1L)) {
    expect_true(is.na(res$detail_scanned[i]))
  }
})

test_that("detail_scanned rides on the same latest row as latest_release_date", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  # The marker must sit on exactly the row db_analyzed_state keys on, so the
  # latest-row-scoped backfill query converges.
  marked <- which(!is.na(res$detail_scanned))
  dated  <- which(!is.na(res$latest_release_date))
  expect_equal(marked, dated)
})

test_that("detail_scanned is set unconditionally for a single-version package", {
  # A data-only package has zero functions; the marker is still set so the
  # detail backfill converges rather than re-flagging it forever.
  s <- data.frame(package = "solo", version = "1.0",
                  released = "2020-01-01", stringsAsFactors = FALSE)
  a <- data.frame(package = "solo", version = "1.0",
                  exports_added = "[]", exports_removed = "[]",
                  n_exports = 0L, stringsAsFactors = FALSE)
  res <- add_cross_version_metrics(s, a, vector("list", 1L))
  expect_true(isTRUE(res$detail_scanned[1L]))
})

# ---------------------------------------------------------------------------
# 9. assessed_at and assessed_with
# ---------------------------------------------------------------------------

test_that("assessed_at is present on every row as a non-NA character string", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_true(all(!is.na(res$assessed_at)))
  expect_true(all(nzchar(res$assessed_at)))
  # Check it looks like a date (YYYY-MM-DD)
  expect_true(all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", res$assessed_at)))
})

test_that("assessed_with carries a version stamp on every row", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_true(all(nzchar(res$assessed_with)))
  expect_true(all(grepl("cran-code-metrics", res$assessed_with)))
})

# ---------------------------------------------------------------------------
# 10. Empty summary_df: all expected columns present, zero rows
# ---------------------------------------------------------------------------

test_that("empty summary_df returns data.frame with all cross-version columns", {
  empty_s <- data.frame(stringsAsFactors = FALSE)
  empty_a <- data.frame(
    package = character(0L), version = character(0L),
    exports_added = character(0L), exports_removed = character(0L),
    n_exports = integer(0L), stringsAsFactors = FALSE
  )
  res <- add_cross_version_metrics(empty_s, empty_a, list())

  expected_cols <- c(
    "bump_type", "exports_added_n", "exports_removed_n",
    "is_breaking", "bump_fidelity_ok", "assessed_at", "assessed_with",
    "n_versions", "first_release_date", "latest_release_date",
    "release_cadence_days", "dependency_drift", "authors_added_later",
    "cold_removal_rate", "deprecation_infrastructure_maturity",
    "detail_scanned"
  )
  for (col in expected_cols) {
    expect_true(col %in% names(res), info = paste("missing column:", col))
  }
  expect_equal(nrow(res), 0L)
})

# ---------------------------------------------------------------------------
# 11. deprecation_signals() unit tests
# ---------------------------------------------------------------------------

# The signals of a package whose R code is `code`, one string per file.
.dep_signals <- function(..., namespace = "") {
  map <- c(list(NAMESPACE = namespace), list(...))
  if (is.null(names(list(...)))) names(map)[-1L] <- sprintf("R/f%d.R", seq_along(list(...)))
  deprecation_signals(build_context("p", "1.0", "1.0", "2020-01-01", names(map),
                                    function(p) map[[p]] %||% ""))
}

test_that("a deprecated function is the one whose body has the call, not the replacement it names", {
  sig <- .dep_signals('old_fn <- function(x) {\n  .Deprecated("new_fn")\n  new_fn(x)\n}\n',
                      'gone_fn = function(...) base::.Defunct("new_fn", package = "p")\n',
                      'told_fn <- function(x) .Deprecated(msg = "no longer needed")\n',
                      '"half<-" <- function(x, value) { if (is.null(x)) .Deprecated(); x }\n')
  expect_setequal(sig$symbols, c("old_fn", "gone_fn", "told_fn", "half<-"))
  expect_false(sig$uses_lifecycle)
})

test_that("old = names the deprecated function where it is a string", {
  sig <- .dep_signals('f.default <- function(x) .Deprecated(new = "g", old = "f")\n',
                      'h <- function(x) .Deprecated("g", "p", "h is going", "h_old")\n',
                      'k <- function(x) .Deprecated("g", old = as.character(sys.call())[1L])\n')
  expect_setequal(sig$symbols, c("f", "h_old", "k"))
})

test_that("old = is cleaned like lifecycle's what, and text that names no function is not taken", {
  sig <- .dep_signals('f <- function() .Deprecated("g()", old = "f_old()")\n',
                      'h <- function() .Defunct("g", old = "pkg::h_old")\n',
                      'k <- function() .Deprecated("g", old = "`half<-` ()")\n')
  expect_setequal(sig$symbols, c("f_old", "h_old", "half<-"))
  for (old in c("f(x = 1)", "Filter 'relief'", "stiff=TRUE", "use of f() in a formula", "")) {
    code <- sprintf('f <- function(x) .Deprecated("g", old = "%s")\n', old)
    expect_identical(.dep_signals(code)$symbols, "f", info = old)
  }
})

test_that("a function wrapped where it is defined goes by the name it is given", {
  sig <- .dep_signals('f <- structure(function(x) .Deprecated("g"), ex = function() f(1))\n',
                      'h <- memoise::memoise(function(x) {\n  .Deprecated("g")\n})\n',
                      'assign("k", function(x) .Deprecated("g"), envir = topenv())\n',
                      'm <- if (is.R()) function(x) .Deprecated("g") else function(x) x\n')
  expect_setequal(sig$symbols, c("f", "h", "k", "m"))
  # A variable in assign() gives no name.
  expect_identical(.dep_signals('assign(nm, function(x) .Deprecated("g"))\n')$symbols, character(0L))
  # A method keeps both names, wrapped or not.
  sig <- .dep_signals('Loader <- R6Class("Loader", public = list(\n  run = memoise(function() .Deprecated("go"))))\n')
  expect_identical(sig$symbols, "Loader$run")
})

test_that("setMethod() and its like give the generic wherever it stands in the call", {
  sig <- .dep_signals(
    'setMethod(signature = "A", f = "area", definition = function(x) .Deprecated("size"))\n',
    'setGeneric(def = function(x) .Deprecated("size"), "edge")\n',
    'setReplaceMethod(signature = "A", "width", function(x, value) .Defunct("size<-"))\n')
  expect_setequal(sig$symbols, c("area", "edge", "width<-"))
})

test_that("a call in a function within a function marks the one the package defines", {
  sig <- .dep_signals('f <- function(x) {\n  warn <- function() .Deprecated("g")\n  sapply(x[, 1], function(i) warn())\n}\n')
  expect_identical(sig$symbols, "f")
})

test_that("S4 generics and methods go by their generic, and a method in a list or class by both names", {
  sig <- .dep_signals(
    'setGeneric("area", function(x) standardGeneric("area"))\n',
    'setMethod("area", "Shape", function(x) .Deprecated("size"))\n',
    'setReplaceMethod("width", "Shape", function(x, value) .Defunct("size<-"))\n',
    'Loader <- R6Class("Loader", public = list(\n  stop = function() .Deprecated("close"), go = function() 1))\n')
  expect_setequal(sig$symbols, c("area", "width<-", "Loader$stop"))
})

test_that("a call in a comment or a string, and one outside a function, name nothing", {
  sig <- .dep_signals('# .Deprecated("a")\nf <- function() "lifecycle::deprecate_warn(1, \\"b()\\")"\n',
                      '.Defunct("gone_fn")\n')
  expect_identical(sig, list(symbols = character(0L), uses_lifecycle = FALSE))
})

test_that("a lifecycle call whose `what` is made from sys.call() names the function it stands in", {
  sig <- .dep_signals('f <- function(x) {\n  lifecycle::deprecate_warn("0.6.0", format(sys.call()[1]), "g()")\n}\n')
  expect_identical(sig$symbols, "f")
})

test_that("lifecycle's calls name the function in `what`, and none where it is an argument", {
  sig <- .dep_signals(
    'f <- function() lifecycle::deprecate_warn("1.0.0", "f()", "g()")\n',
    'lifecycle::deprecate_soft("2.0.0", "mypkg::bar()")\n',
    'h <- function(...) lifecycle::deprecate_stop(what = "h_old()", when = "2.0.0", ...)\n',
    'spaced <- function() lifecycle::deprecate_warn("1.0", "p::spaced ()")\n',
    'half <- function(x, by) {\n  lifecycle::deprecate_warn("1.0", "half(by)")\n  lifecycle::deprecate_warn("1.0", "half(x = \'must be a number\')")\n}\n',
    'k <- function(x) lifecycle::deprecate_soft("1.0", paste0("k(", x, ")"))\n')
  expect_setequal(sig$symbols, c("f", "bar", "h_old", "spaced"))
  expect_true(sig$uses_lifecycle)
  expect_identical(.dep_signals('half <- function(x, by) lifecycle::deprecate_warn("1.0", "half(by)")\n'),
                   list(symbols = character(0L), uses_lifecycle = TRUE))
})

test_that("lifecycle's calls count without lifecycle:: where NAMESPACE imports them", {
  code <- 'f <- function() deprecate_warn("1.0.0", "f()", "g()")\n'
  want <- list(symbols = "f", uses_lifecycle = TRUE)
  expect_identical(.dep_signals(code, namespace = "importFrom(lifecycle, deprecate_warn)\n"), want)
  expect_identical(.dep_signals(code, namespace = "import(lifecycle)\n"), want)
  # A function of the package's own by that name takes other arguments.
  expect_identical(.dep_signals('f <- function() deprecate_warn("f()", "g()")\n'),
                   list(symbols = character(0L), uses_lifecycle = FALSE))
})

test_that("a file that is not UTF-8 is read, and one R cannot parse is passed over", {
  latin1 <- rawToChar(c(charToRaw("# caf"), as.raw(0xe9), charToRaw('\nf <- function() .Deprecated("g", msg = "caf'),
                        as.raw(0xe9), charToRaw('")\n')))
  log <- capture.output(
    sig <- .dep_signals(latin1, 'g <- function( .Deprecated("h")\n', 'h <- function() .Deprecated("i")\n'))
  expect_setequal(sig$symbols, c("f", "h"))
  expect_identical(log, "  p 1.0: R/f2.R cannot be parsed, so its deprecation calls are not read")
})

test_that("deprecation_signals reads every file R reads as code, and no other", {
  map <- lapply(c("R/a.R" = "a", "R/b.r" = "b", "R/c.S" = "c", "R/d.s" = "d", "R/e.q" = "e",
                  "R/unix/f.R" = "f", "R/old/g.R" = "g", "R/h.txt" = "h"),
                function(sym) sprintf("%s <- function() .Deprecated(\"new\")\n", sym))
  expect_setequal(do.call(.dep_signals, map)$symbols, c("a", "b", "c", "d", "e", "f"))
})

test_that("deprecation_signals returns empty symbols and FALSE when no signals present", {
  file_map <- list("R/clean.R" = "foo <- function() 42\n")
  ctx <- build_context("p", "1.0", "1.0", "2020-01-01",
                       names(file_map), function(p) file_map[[p]] %||% "")
  sig <- deprecation_signals(ctx)
  expect_length(sig$symbols, 0L)
  expect_false(sig$uses_lifecycle)
})

# ---------------------------------------------------------------------------
# 12. Integration: analyze_package adds cross-version columns (requires network)
# ---------------------------------------------------------------------------

test_that("analyze_package adds cross-version columns (integration, requires network)", {
  git_ok <- tryCatch(
    system2("git", "--version", stdout = FALSE, stderr = FALSE) == 0L,
    error   = function(e) FALSE,
    warning = function(w) FALSE
  )
  skip_if(!git_ok, "git not available")

  net_ok <- tryCatch({
    con <- url("https://github.com", open = "r")
    close(con)
    TRUE
  }, warning = function(w) FALSE, error = function(e) FALSE)
  skip_if(!net_ok, "No network access")

  repo_dir <- tempfile("ccm_int_")
  on.exit(unlink(repo_dir, recursive = TRUE, force = TRUE), add = TRUE)

  rc <- suppressWarnings(
    system2("git",
            c("clone", "--quiet", "--depth", "30",
              "https://github.com/cran/jsonlite", repo_dir),
            stdout = FALSE, stderr = FALSE)
  )
  skip_if(rc != 0L, "Could not clone jsonlite (network issue)")

  result <- analyze_package(repo_dir, "jsonlite")
  sum_df <- result$summary
  last   <- nrow(sum_df)

  # Per-version columns exist on every row
  per_ver_cols <- c("bump_type", "exports_added_n", "exports_removed_n",
                    "is_breaking", "bump_fidelity_ok", "assessed_at", "assessed_with")
  for (col in per_ver_cols) {
    expect_true(col %in% names(sum_df), info = paste("missing column:", col))
  }

  # Package-level columns exist
  pkg_cols <- c("n_versions", "first_release_date", "latest_release_date",
                "release_cadence_days", "dependency_drift", "authors_added_later",
                "cold_removal_rate", "deprecation_infrastructure_maturity")
  for (col in pkg_cols) {
    expect_true(col %in% names(sum_df), info = paste("missing column:", col))
  }

  # First version is always "initial"
  expect_equal(sum_df$bump_type[1L], "initial")

  # Package-level columns are non-NA on the latest row
  expect_false(is.na(sum_df$n_versions[last]))
  expect_equal(sum_df$n_versions[last], last)
  expect_false(is.na(sum_df$first_release_date[last]))
  expect_false(is.na(sum_df$latest_release_date[last]))

  # release_cadence_days is non-NA when there are multiple versions
  if (last >= 2L) {
    expect_false(is.na(sum_df$release_cadence_days[last]))
    expect_gt(sum_df$release_cadence_days[last], 0)
  }

  # Package-level columns are NA on all but the last row
  if (last >= 2L) {
    expect_true(all(is.na(sum_df$n_versions[-last])))
  }
})

# ---------------------------------------------------------------------------
# datasets_scanned marks a scan that happened, not one that was attempted
# ---------------------------------------------------------------------------

test_that("the dataset marker stays unset when nothing read the datasets", {
  # The marker is a convergence sentinel: .recollect_todo re-queues a package
  # while it is NULL and stops for good once it is set. Setting it on a run
  # that read no datasets retires the package from the backfill pool with an
  # empty cran_datasets, which is exactly what a run without the analyzer
  # binary does to every package it touches.
  res <- add_cross_version_metrics(.make_summary(), .make_api(),
                                   .make_dep_series(), datasets_read = FALSE)
  expect_true(all(is.na(res$datasets_scanned)))
  # The detail marker is a statement about this code path finishing, not about
  # a reader, so it is unaffected.
  expect_true(isTRUE(res$detail_scanned[nrow(res)]))
})

test_that("the dataset marker lands on the latest row when the reader ran", {
  res <- add_cross_version_metrics(.make_summary(), .make_api(),
                                   .make_dep_series(), datasets_read = TRUE)
  last <- nrow(res)
  expect_true(isTRUE(res$datasets_scanned[last]))
  expect_true(all(is.na(res$datasets_scanned[-last])))
})

test_that("a caller that cannot say whether the reader ran does not claim it did", {
  # The default has to be the honest one. Everything downstream reads this
  # column as a statement of fact about what is in cran_datasets, and the
  # claim is permanent once made.
  res <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_true(all(is.na(res$datasets_scanned)))
})

# ---------------------------------------------------------------------------
# A cap swallowed in the cross-version step is evaluated again
# ---------------------------------------------------------------------------

test_that("a cap while parsing a version string still classifies the bump", {
  want <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  .local_global(".xv_parse_ver", .fires_cap_once(.xv_parse_ver,
    when = function(v) identical(v, "2.0.0")))
  got <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_identical(got, want)
  expect_identical(got$bump_type[[4L]], "major")
})

test_that("a cap while counting exports keeps the removal and so the breaking flag", {
  want <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  real <- jsonlite::fromJSON
  local_mocked_bindings(
    fromJSON = .fires_cap_once(real, when = function(txt, ...) identical(txt, '["baz"]')),
    .package = "jsonlite")
  got <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_identical(got, want)
  expect_true(got$is_breaking[[2L]])
})

test_that("a cap while reading a dependency list keeps dependency_drift", {
  want <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  real <- jsonlite::fromJSON
  # The first version's list, read as the previous side of the first transition.
  local_mocked_bindings(
    fromJSON = .fires_cap_once(real, when = function(txt, ...) identical(txt, '["rlang"]')),
    .package = "jsonlite")
  got <- add_cross_version_metrics(.make_summary(), .make_api(), .make_dep_series())
  expect_identical(got, want)
  expect_identical(got$dependency_drift[[4L]], 2L)
})

test_that("a cap while reading an author list keeps authors_added_later", {
  # Bob appears in the third version alone, so losing that list loses him.
  s <- .make_summary()
  s$authors[[4L]] <- s$authors[[2L]]
  want <- add_cross_version_metrics(s, .make_api(), .make_dep_series())
  real <- jsonlite::fromJSON
  local_mocked_bindings(
    fromJSON = .fires_cap_once(real, when = function(txt, ...) identical(txt, s$authors[[3L]])),
    .package = "jsonlite")
  got <- add_cross_version_metrics(s, .make_api(), .make_dep_series())
  expect_identical(got, want)
  expect_identical(got$authors_added_later[[4L]], 1L)
})

test_that("in a fork, the real cap inside .xv_json_to_chr still returns the vector", {
  skip_on_os("windows")
  real <- jsonlite::fromJSON
  job <- parallel::mcparallel({
    local_mocked_bindings(fromJSON = function(...) {
      .busy(0.6)
      real(...)
    }, .package = "jsonlite")
    setTimeLimit(elapsed = 0.2, transient = TRUE)
    .xv_json_to_chr('["a","b"]')
  })
  expect_identical(parallel::mccollect(job, wait = TRUE)[[1L]], c("a", "b"))
})
