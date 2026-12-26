# scripts/analyzer_dictionary.R: joins this stream's dictionary.csv with the one
# that comes with rpkg-analyzer, which describes the columns the analyser fills.
# It needs scripts/dictionary.R. This file is the same in cran-code-metrics,
# bioc-code-metrics and r-base, so change it in all of them or in none.

# What a row is about, as text to compare. Upper and lower case count as the
# same, as they do in SQLite.
.dictionary_key <- function(rows) tolower(dictionary_name(rows$table_name, rows$column_name))

# read_dictionary(), with the path in the message of a fault: the stream's file
# and the analyser's have the same name.
.read_dictionary_at <- function(path) {
  if (!file.exists(path)) stop(path, ": there is no such file", call. = FALSE)
  tryCatch(read_dictionary(path),
           error = function(e) stop(path, ": ", conditionMessage(e), call. = FALSE))
}

#' The rows of the dictionary.csv beside the analyser `bin`, with `prefix` before
#' each table's name. NULL without that file: builds before 0.5.5 have none.
analyzer_dictionary <- function(bin, prefix) {
  path <- file.path(dirname(normalizePath(bin, mustWork = FALSE)), "dictionary.csv")
  if (!nzchar(bin) || !file.exists(path)) return(NULL)
  rows <- .read_dictionary_at(path)
  rows$table_name <- paste0(prefix, rows$table_name)
  rows
}

#' Every description this stream has: the rows of its own file at `path`, and the
#' analyser's for the tables that file has a row about. The stream's own row wins
#' where both describe a column. Without the analyser's file, or with one that
#' cannot be read, the stream's own rows are all, and the log says so.
stream_dictionary <- function(path, prefix, bin = rpkg_analyzer_bin()) {
  own <- .read_dictionary_at(path)
  analyzer <- tryCatch(analyzer_dictionary(bin, prefix), error = identity)
  if (!is.data.frame(analyzer)) {
    why <- if (is.null(analyzer)) "no dictionary.csv beside rpkg-analyzer" else
      paste0("::warning::", conditionMessage(analyzer))
    cat(why, ": data_dictionary gets this stream's own rows only\n", sep = "")
    return(own)
  }
  tables <- tolower(own$table_name[!nzchar(own$column_name)])
  taken <- tolower(analyzer$table_name) %in% tables &
    !.dictionary_key(analyzer) %in% .dictionary_key(own)
  rows <- rbind(own, analyzer[taken, ])
  rownames(rows) <- NULL
  rows
}

#' The rows about the tables and columns that the database behind `con` has, in
#' the database's order and with its spelling of the names. A column it does not
#' have yet is left out until it does.
database_dictionary <- function(con, rows) {
  held <- DBI::dbGetQuery(con, "
    SELECT name AS table_name, '' AS column_name, -1 AS place
      FROM sqlite_master WHERE type = 'table'
     UNION ALL
    SELECT t.name, c.name, c.cid
      FROM sqlite_master t, pragma_table_info(t.name) c WHERE t.type = 'table'
     ORDER BY table_name, place")
  at <- match(.dictionary_key(held), .dictionary_key(rows))
  found <- !is.na(at)
  rows <- rows[at[found], ]
  rows$table_name <- held$table_name[found]
  rows$column_name <- held$column_name[found]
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
