# tests/testthat/helper-version-skip.R: runs with the version skip on or off.

# The suite runs in record mode whatever the shell exports; a skip test turns it on.
.local_global("VERSION_SKIP", FALSE, frame = testthat::teardown_env())
# The tests run from tests/testthat, and a run names the file from the root.
.local_global("ANALYZER_REREAD_FILE",
              normalizePath(test_path("..", "..", "scripts", basename(ANALYZER_REREAD_FILE))),
              frame = testthat::teardown_env())

# One .vst_run() with the version skip on, or off when skip is FALSE.
.vs_run <- function(out_dir, root, latest, skip = TRUE, ...) {
  .local_global("VERSION_SKIP", skip)
  .vst_run(out_dir, root, latest, ...)
}

# The profile_fp each dataset content id of out_dir links to, named by id.
.vs_profiles <- function(out_dir) {
  path <- file.path(out_dir, DATA_DB_FILENAME)
  if (!file.exists(path)) return(character(0L))
  con <- DBI::dbConnect(RSQLite::SQLite(), path)
  on.exit(DBI::dbDisconnect(con))
  if (!"cran_dataset_contents" %in% DBI::dbListTables(con)) return(character(0L))
  ids <- DBI::dbGetQuery(con, "SELECT content_id, profile_fp FROM cran_dataset_contents")
  stats::setNames(ids$profile_fp, ids$content_id)
}

# .package_rows() without the columns a run stamps with its own time, each
# content id read as the profile it links to (the ids are row numbers), and
# each frame ordered by the columns it keeps.
.vs_rows <- function(out_dir, pkg) {
  rows <- .package_rows(out_dir, pkg)
  fp <- .vs_profiles(out_dir)
  lapply(rows, function(df) {
    for (cn in intersect(c("content_id", "current_content_id"), names(df))) {
      id <- as.character(df[[cn]])
      df[[cn]] <- ifelse(is.na(id), NA_character_,
                         ifelse(id %in% names(fp), unname(fp[id]), paste("no content", id)))
    }
    df <- df[, setdiff(names(df), c("read_at", "assessed_at", "last_attempt")), drop = FALSE]
    df <- df[do.call(order, unname(as.list(df))), , drop = FALSE]
    rownames(df) <- NULL
    df
  })
}

# A copy of out_dir, for the full walk a skip run is compared with.
.vs_copy <- function(out_dir, frame = parent.frame()) {
  dest <- withr::local_tempdir(.local_envir = frame)
  file.copy(list.files(out_dir, full.names = TRUE, all.files = TRUE, no.. = TRUE),
            dest, recursive = TRUE)
  dest
}

.vs_exec <- function(out_dir, sql) {
  con <- DBI::dbConnect(RSQLite::SQLite(), file.path(out_dir, DB_FILENAME))
  on.exit(DBI::dbDisconnect(con))
  for (s in sql) DBI::dbExecute(con, s)
  invisible(NULL)
}

.vs_versions_read <- function(out_dir) {
  as.integer(jsonlite::fromJSON(file.path(out_dir, "run-status.json"))$worker_phases$versions_read)
}
