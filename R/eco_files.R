# Shared file helpers for writers: paths, names, copying partitions, query records.

#' Absolute path with symlinks resolved, also for paths that do not exist yet
#'
#' The existing part of `p` goes through [normalizePath()] (so `/tmp` becomes
#' `/private/tmp` on macOS), the missing rest is appended as it is.
#'
#' @param p One path.
#' @return The path, with `/` separators.
#' @examples
#' eco_real_path(file.path(tempdir(), "not", "there"))
#' @export
eco_real_path <- function(p) {
  p <- path.expand(p)
  rest <- character()
  while (!file.exists(p) && dirname(p) != p) {
    rest <- c(basename(p), rest)
    p <- dirname(p)
  }
  paste(c(normalizePath(p, winslash = "/"), rest), collapse = "/")
}

#' Check the name of a query (partition)
#'
#' The name becomes the folder `query=<name>`, so it must be a valid folder
#' name on all platforms (STANDARD.md L3): not empty, no reserved characters,
#' no trailing dot or space, no Windows device name. With `strict = TRUE` (the
#' importers' rule) it must also be one word of letters, digits, `_`, `.` or
#' `-`, starting with a letter or digit.
#'
#' @param name The name.
#' @param strict Also require the one-word form.
#' @return `name`, invisibly; stops otherwise.
#' @examples
#' eco_check_name("my_search")
#' try(eco_check_name("a b"))
#' eco_check_name("a b", strict = FALSE)
#' @export
eco_check_name <- function(name, strict = TRUE) {
  ok <- is.character(name) &&
    length(name) == 1L &&
    !is.na(name) &&
    !invalid_folder_name(name)
  if (strict && !(ok && grepl("^[A-Za-z0-9][A-Za-z0-9_.-]*$", name))) {
    stop(
      "`name` must be one word of letters, digits, `_`, `.` or `-` (L3).",
      call. = FALSE
    )
  }
  if (!ok) {
    stop(
      "`name` must be a valid folder name on all platforms (L3).",
      call. = FALSE
    )
  }
  invisible(name)
}

#' Copy query partitions of a project folder to another one
#'
#' Copies `<part>/query=<name>/` (for each of `parts`, by default `corpus` and
#' `links`) from `project_folder` to `output`, replacing partitions of the same
#' name there, e.g. to serve a subset or combine it with other corpora. `output`
#' must not be inside `project_folder`.
#'
#' @param project_folder Source project folder.
#' @param output Target project folder.
#' @param name Names of the queries; `NULL` for all in `project_folder/corpus`.
#' @param parts Sub folders to copy from.
#' @param skip_missing `TRUE` skips a partition missing in one of `parts`;
#'   `FALSE` stops.
#' @param marker `NULL`, or a function called with `output/corpus` after the copy
#'   (when that exists) to write its `_dataset.json` (the selection has its own
#'   fingerprint, D5), e.g. `function(d) write_dataset_json(d, ...)`.
#' @param hint Appended to the error for names that are not built, e.g.
#'   `"run zenodo_fetch() first."`.
#' @return The path `output/corpus`, invisibly.
#' @export
eco_copy_partitions <- function(
  project_folder,
  output,
  name = NULL,
  parts = c("corpus", "links"),
  skip_missing = FALSE,
  marker = NULL,
  hint = NULL
) {
  if (
    startsWith(
      paste0(eco_real_path(output), "/"),
      paste0(eco_real_path(project_folder), "/")
    )
  ) {
    stop("`output` must not be inside `project_folder`.", call. = FALSE)
  }
  built <- sub("^query=", "", partitions(file.path(project_folder, "corpus")))
  name <- name %||% built
  miss <- setdiff(name, built)
  if (length(miss)) {
    stop(
      "Not built: ",
      toString(miss),
      if (!is.null(hint)) paste0("; ", hint),
      call. = FALSE
    )
  }
  for (part in parts) {
    for (n in name) {
      from <- file.path(project_folder, part, paste0("query=", n))
      if (!dir.exists(from)) {
        if (skip_missing) {
          next
        }
        stop("Missing: ", from, call. = FALSE)
      }
      to <- file.path(output, part)
      dir.create(to, recursive = TRUE, showWarnings = FALSE)
      unlink(file.path(to, basename(from)), recursive = TRUE)
      if (!all(file.copy(from, to, recursive = TRUE))) {
        stop("Could not copy ", from, call. = FALSE)
      }
    }
  }
  corpus <- file.path(output, "corpus")
  if (!is.null(marker) && dir.exists(corpus)) {
    marker(corpus)
  }
  invisible(corpus)
}

#' Replace a file or folder by a freshly written one
#'
#' Renames `tmp` to `dest` (a folder `dest` is deleted first). If the rename
#' fails, `tmp` is deleted and an error raised, so no half-written file stays.
#'
#' @param tmp The new file or folder, next to `dest` (same file system).
#' @param dest The path to replace.
#' @return `dest`, invisibly.
#' @export
eco_replace_file <- function(tmp, dest) {
  if (dir.exists(dest)) {
    unlink(dest, recursive = TRUE)
  }
  if (!suppressWarnings(file.rename(tmp, dest))) {
    unlink(tmp, recursive = TRUE)
    stop(
      "Could not replace ",
      dest,
      " (is it open in another program?)",
      call. = FALSE
    )
  }
  invisible(dest)
}

#' Write `_query.json` (and `_query.html`) of a partition
#'
#' Writes `rec` as `<dir>/_query.json` (pretty, unboxed scalars, `NULL` as
#' `null`, all digits) and, when `html` is given, `html` as `<dir>/_query.html`
#' (STANDARD.md Q1-Q3). The version of the writing package is the field
#' `writer`, `"<package> <version>"` (e.g. `"openalexImportZenodo 0.3.0"`):
#' given `package`, it is set (or replaced) from the installed version.
#' Values that must stay JSON arrays when they have one element need [I()].
#'
#' @param rec A named list.
#' @param dir The partition folder (created if missing).
#' @param html `NULL`, or the lines of the HTML page (escape values with
#'   [eco_html_escape()]).
#' @param package Name of the writing package, for `writer`.
#' @return The path of `_query.json`, invisibly.
#' @examples
#' d <- tempfile()
#' eco_write_query_json(list(query = "x", records = 3), d, package = "openalexEcosystemCore")
#' readLines(file.path(d, "_query.json"))
#' @export
eco_write_query_json <- function(rec, dir, html = NULL, package = NULL) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (!is.null(package)) {
    rec$writer <- paste(package, utils::packageVersion(package))
  }
  f <- file.path(dir, "_query.json")
  jsonlite::write_json(
    rec,
    f,
    auto_unbox = TRUE,
    pretty = TRUE,
    null = "null",
    digits = NA
  )
  if (!is.null(html)) {
    writeLines(html, file.path(dir, "_query.html"), useBytes = FALSE)
  }
  invisible(f)
}

#' Escape text for HTML
#'
#' Replaces `&`, `<`, `>` and `"` by their entities.
#'
#' @param x Values (converted with `as.character()`).
#' @return Character vector.
#' @examples
#' eco_html_escape('a < b & "c"')
#' @export
eco_html_escape <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  gsub('"', "&quot;", x, fixed = TRUE)
}

#' Parquet files of a corpus folder
#'
#' All `*.parquet` files below `dir`, skipping files and folders whose name
#' starts with `_` or `.` (as DuckDB and arrow do).
#'
#' @param dir A folder.
#' @return Full paths.
#' @export
eco_parquet_files <- function(dir) {
  f <- list.files(dir, "\\.parquet$", recursive = TRUE, full.names = TRUE)
  rel <- substring(f, nchar(dir) + 2)
  f[!grepl("(^|/)[_.]", rel)]
}

#' Columns of a link table (STANDARD.md K1)
#'
#' @return Named character vector: column names and their DuckDB types, in
#'   the order [write_links()] writes them.
#' @examples
#' standard_link_columns()
#' @export
standard_link_columns <- function() {
  c(
    origin = "VARCHAR",
    target = "VARCHAR",
    link_type = "VARCHAR",
    relation = "VARCHAR",
    origin_in_corpus = "BOOLEAN",
    target_in_corpus = "BOOLEAN"
  )
}
