# Prints the packages for scripts/analyzer-reread-packages.txt: those with a version
# whose NAMESPACE two rpkg-analyzer builds read differently, though the older build
# counted no export pattern in it. A version with a counted pattern is read again
# without the list.
#
#   Rscript tools/list-reread-packages.R <cran|bioc> <packages.txt> <old build> <new build> <dir>
#
# packages.txt has one package a line. The two builds are paths to the binaries.
# GitHub's GraphQL API gives the NAMESPACE of every tag of github.com/cran, or of every
# release branch of github.com/bioc, through `gh`. Answers are kept in <dir>, so a second
# run asks only for what is missing. All of CRAN takes about 1,800 of the 5,000 points an
# hour allows; the script stops when fewer than 2,300 are left, and can be run again later.
# It names the packages GitHub does not have on standard error. Read those from
# code.bioconductor.org or from the source packages of each release. With a new list, set
# `since` in ANALYZER_REREAD to the day the collecting began.

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 5L, args[[1L]] %in% c("cran", "bioc"))
owner <- args[[1L]]; builds <- normalizePath(args[3:4]); dir <- args[[5L]]
packages <- unique(readLines(args[[2L]]))
for (d in c("answers", "raw")) dir.create(file.path(dir, d), recursive = TRUE, showWarnings = FALSE)

# ---- collect ------------------------------------------------------------------

refs <- if (owner == "cran") 'refPrefix:"refs/tags/"' else 'refPrefix:"refs/heads/", query:"RELEASE_"'
blob <- '... on Commit{file(path:"NAMESPACE"){oid object{... on Blob{byteSize text}}}}'
question <- function(pkg, after) {
  sprintf(paste0('repository(owner:"%s", name:"%s"){refs(%s, first:100%s){pageInfo{hasNextPage endCursor}',
                 " nodes{name target{%s ... on Tag{target{%s}}}}}}"),
          owner, pkg, refs, if (is.null(after)) "" else sprintf(', after:"%s"', after), blob, blob)
}
ask <- function(pkgs, after = NULL) {
  body <- tempfile()
  on.exit(unlink(body))
  query <- paste0("query{rateLimit{remaining} ",
                  paste0("p", seq_along(pkgs), ":", vapply(pkgs, question, "", after), collapse = " "), "}")
  writeLines(jsonlite::toJSON(list(query = query), auto_unbox = TRUE), body)
  for (try in 1:4) {
    # gh exits 1 when one repository is missing, and still prints the answer.
    out <- suppressWarnings(system2("gh", c("api", "graphql", "--input", body), stdout = TRUE, stderr = FALSE))
    d <- tryCatch(jsonlite::fromJSON(out, simplifyVector = FALSE), error = function(e) NULL)
    if (!is.null(d$data$rateLimit) && all(vapply(d$errors, function(e) identical(e$type, "NOT_FOUND"), NA))) {
      if (d$data$rateLimit$remaining < 2300) stop("fewer than 2,300 points are left: run this again later")
      return(d$data[-1L])
    }
    Sys.sleep(5 * try)
  }
  if (length(pkgs) == 1L) stop("no answer for ", pkgs)
  unlist(lapply(split(pkgs, seq_along(pkgs) > length(pkgs) / 2), ask), recursive = FALSE, use.names = FALSE)
}
# A list of name and file of every ref of one package, or NULL when it has no repository.
pages <- function(pkg, answer) {
  if (is.null(answer)) return(NULL)
  more <- answer$refs$pageInfo
  c(answer$refs$nodes, if (more$hasNextPage) pages(pkg, ask(pkg, more$endCursor)[[1L]]))
}
collect <- function(pkgs) {
  answers <- unname(ask(pkgs))
  for (i in seq_along(pkgs)) {
    f <- file.path(dir, "answers", paste0(pkgs[[i]], ".rds"))
    saveRDS(pages(pkgs[[i]], answers[[i]]), paste0(f, ".part"))
    file.rename(paste0(f, ".part"), f)
  }
}
todo <- packages[!file.exists(file.path(dir, "answers", paste0(packages, ".rds")))]
batches <- split(todo, (seq_along(todo) - 1L) %/% if (owner == "cran") 20L else 10L)
done <- parallel::mclapply(batches, collect, mc.cores = 3L, mc.preschedule = FALSE)
failed <- Filter(function(x) inherits(x, "try-error"), done)
if (length(failed)) stop(length(failed), " requests failed, the first with: ", failed[[1L]])

# One row per package and ref: the file's id, its size, and its text as GitHub gives it.
files <- do.call(rbind, lapply(packages, function(pkg) {
  nodes <- readRDS(file.path(dir, "answers", paste0(pkg, ".rds")))
  if (is.null(nodes)) message("not on GitHub: ", pkg)
  do.call(rbind, lapply(nodes, function(n) {
    file <- if (is.null(n$target$target)) n$target$file else n$target$target$file
    if (is.null(file)) return(NULL)
    data.frame(package = pkg, ref = n$name, oid = file$oid, size = file$object$byteSize,
               text = if (is.null(file$object$text)) NA_character_ else file$object$text)
  }))
}))

# ---- decide -------------------------------------------------------------------

# GitHub gives a file that is not UTF-8 converted, so its text is not as long as the file.
converted <- is.na(files$text) | nchar(files$text, "bytes") != files$size
# Without one of these two builds from 0.5.2 on read a name alike.
unusual <- converted | grepl("['`\\\\]|\\b[rR]\"", files$text)
own_bytes <- function(i) {
  if (!converted[[i]]) return(charToRaw(files$text[[i]]))
  raw <- file.path(dir, "raw", files$oid[[i]])
  if (!file.exists(raw)) {
    system2("gh", c("api", "-H", shQuote("Accept: application/vnd.github.raw"),
                    sprintf("repos/%s/%s/git/blobs/%s", owner, files$package[[i]], files$oid[[i]])), stdout = raw)
  }
  readBin(raw, "raw", file.size(raw))
}
records <- function(build, path) {
  out <- system2(build, c(shQuote(path), "--input-kind", "release"), stdout = TRUE, stderr = FALSE)
  out <- lapply(out, jsonlite::fromJSON, simplifyVector = FALSE)
  lapply(out, function(r) r[setdiff(names(r), "analyzer_version")])
}
# Whether the builds differ on a package that is this NAMESPACE and nothing else.
differ <- function(i) {
  path <- tempfile("package")
  on.exit(unlink(path, recursive = TRUE))
  dir.create(path)
  writeLines(c("Package: p", "Version: 1.0"), file.path(path, "DESCRIPTION"))
  writeBin(own_bytes(i), file.path(path, "NAMESPACE"))
  old <- records(builds[[1L]], path)
  old[[1L]]$export_patterns == 0L && !identical(old, records(builds[[2L]], path))
}
one_each <- which(unusual & !duplicated(files$oid))
differs <- unlist(parallel::mclapply(one_each, differ, mc.cores = 4L))
stopifnot(is.logical(differs), length(differs) == length(one_each))
listed <- unique(files$package[files$oid %in% files$oid[one_each][differs]])
message(length(packages), " packages, ", nrow(files), " refs, ", length(unique(files$oid)), " files; ",
        length(one_each), " read by both builds, which differ on ", sum(differs))
writeLines(sort(listed, method = "radix"))
