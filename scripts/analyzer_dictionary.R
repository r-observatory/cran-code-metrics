# scripts/analyzer_dictionary.R: joins this stream's dictionary.csv with the one
# that comes with rpkg-analyzer, which describes the columns the analyser fills.
# It needs scripts/dictionary.R. This file is the same in cran-code-metrics,
# bioc-code-metrics and r-base, so change it in all of them or in none.

#' The rows of the dictionary.csv beside the analyser `bin`, with `prefix` before
#' each table's name. NULL without that file: builds before 0.5.5 have none.
analyzer_dictionary <- function(bin, prefix) {
  path <- file.path(dirname(normalizePath(bin, mustWork = FALSE)), "dictionary.csv")
  if (!nzchar(bin) || !file.exists(path)) return(NULL)
  rows <- read_dictionary(path)
  rows$table_name <- paste0(prefix, rows$table_name)
  rows
}

#' Every description this stream has: the rows of its own file at `path`, and the
#' analyser's for the tables that file has a row about. The stream's own row wins
#' where both describe a column.
stream_dictionary <- function(path, prefix, bin = rpkg_analyzer_bin()) {
  own <- read_dictionary(path)
  analyzer <- analyzer_dictionary(bin, prefix)
  if (is.null(analyzer)) {
    cat("no dictionary.csv beside rpkg-analyzer: data_dictionary gets this stream's own rows only\n")
    return(own)
  }
  key <- function(rows) tolower(dictionary_name(rows$table_name, rows$column_name))
  tables <- own$table_name[!nzchar(own$column_name)]
  rows <- rbind(own, analyzer[analyzer$table_name %in% tables & !key(analyzer) %in% key(own), ])
  rownames(rows) <- NULL
  rows
}

#' The rows about the tables and columns that the database behind `con` has, in
#' the database's order. A column it does not have yet is left out until it does.
database_dictionary <- function(con, rows) {
  held <- DBI::dbGetQuery(con, "
    SELECT name AS table_name, '' AS column_name, -1 AS place
      FROM sqlite_master WHERE type = 'table'
     UNION ALL
    SELECT t.name, c.name, c.cid
      FROM sqlite_master t, pragma_table_info(t.name) c WHERE t.type = 'table'
     ORDER BY table_name, place")
  at <- match(dictionary_name(held$table_name, held$column_name),
              dictionary_name(rows$table_name, rows$column_name))
  rows <- rows[at[!is.na(at)], ]
  rownames(rows) <- NULL
  rows
}

#' Write data_dictionary into each of `databases`, open connections named by file.
#' `read` is a function that returns the rows, or NULL to write none. A database
#' that already holds its rows is not written to. A fault is a warning in the
#' log, never a lost run, and the table stays as it was.
write_dictionaries <- function(databases, read) {
  if (is.null(read)) return(invisible(NULL))
  tryCatch({
    rows <- read()
    for (file in names(databases)) {
      held <- database_dictionary(databases[[file]], rows)
      written <- write_dictionary(databases[[file]], held)
      cat(sprintf("data_dictionary of %s: %d descriptions, %s\n", file, nrow(held),
                  if (written) "written" else "unchanged"))
    }
  }, error = function(e) {
    cat("::warning::data_dictionary not written: ", conditionMessage(e), "\n", sep = "")
  })
  invisible(NULL)
}
