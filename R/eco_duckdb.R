# Shared DuckDB helpers: driver, configured connection, byte sizes, SQL literals.

#' DuckDB driver without the storage-location message
#'
#' duckdb >= 2.0.0 announces where it keeps extensions and secrets each time
#' `duckdb()` has to pick that location itself. This picks what duckdb would
#' pick -- the shared `~/.duckdb` if it exists, a per-session temporary folder
#' otherwise -- via `shared_home`, and leaves a user's own choice (option
#' `duckdb.home`, environment variable `DUCKDB_R_HOME`) alone. When duckdb
#' refuses `shared_home` (an instance for the same file is already open in this
#' session), that instance is opened as it is.
#'
#' @param dbdir Database file, or `":memory:"`.
#' @param read_only Open read-only.
#' @return A duckdb driver, for [DBI::dbConnect()].
#' @examples
#' con <- DBI::dbConnect(eco_duckdb())
#' DBI::dbDisconnect(con, shutdown = TRUE)
#' @export
eco_duckdb <- function(dbdir = ":memory:", read_only = FALSE) {
  user_chose <- !is.null(getOption("duckdb.home")) ||
    nzchar(Sys.getenv("DUCKDB_R_HOME"))
  if (user_chose || !"shared_home" %in% names(formals(duckdb::duckdb))) {
    return(duckdb::duckdb(dbdir = dbdir, read_only = read_only))
  }
  tryCatch(
    duckdb::duckdb(
      dbdir = dbdir,
      read_only = read_only,
      shared_home = dir.exists("~/.duckdb")
    ),
    error = function(e) duckdb::duckdb(dbdir = dbdir, read_only = read_only)
  )
}

#' Open a configured DuckDB connection
#'
#' DuckDB's defaults are wrong when several connections run at once: each
#' assumes it may use ~80% of RAM, and all spill to `.tmp` relative to the
#' working directory, corrupting each other's spill files. Parallel callers
#' should pass a `memory_limit` share and their own `temp_dir`.
#'
#' @param memory_limit `SET memory_limit`, e.g. `"4GB"`; `NULL` keeps DuckDB's default.
#' @param temp_dir Spill folder (`SET temp_directory`), created if missing;
#'   `NULL` keeps DuckDB's default.
#' @param threads `SET threads`; `NULL` keeps DuckDB's default.
#' @param preserve_order `SET preserve_insertion_order`. `FALSE` (default) for
#'   throughput; `TRUE` whenever an `ORDER BY` must survive into a written file.
#' @param ... Further settings as `name = value`, each run as `SET name = value`
#'   (strings quoted, numbers and logicals as they are); `NULL` values are
#'   skipped. E.g. `max_temp_directory_size = "100GB"`.
#' @param extensions Extensions to `INSTALL` and `LOAD` explicitly (e.g.
#'   `"json"`): autoloading cannot download them on a fresh machine.
#' @param dbdir,read_only Passed to [eco_duckdb()].
#' @return A DBI connection; the caller disconnects
#'   (`DBI::dbDisconnect(con, shutdown = TRUE)`).
#' @examples
#' con <- eco_con(memory_limit = "1GB", threads = 1)
#' DBI::dbGetQuery(con, "SELECT current_setting('threads') AS t")
#' DBI::dbDisconnect(con, shutdown = TRUE)
#' @export
eco_con <- function(
  memory_limit = NULL,
  temp_dir = NULL,
  threads = NULL,
  preserve_order = FALSE,
  ...,
  extensions = character(),
  dbdir = ":memory:",
  read_only = FALSE
) {
  more <- list(...)
  if (length(more) && (is.null(names(more)) || !all(nzchar(names(more))))) {
    stop("Settings in `...` must be named.", call. = FALSE)
  }
  con <- DBI::dbConnect(eco_duckdb(dbdir, read_only))
  set <- function(k, v) DBI::dbExecute(con, paste0("SET ", k, " = ", v))
  set(
    "preserve_insertion_order",
    if (isTRUE(preserve_order)) "true" else "false"
  )
  if (!is.null(memory_limit)) {
    set("memory_limit", eco_sql_str(memory_limit))
  }
  if (!is.null(threads)) {
    set("threads", as.integer(threads))
  }
  if (!is.null(temp_dir)) {
    dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)
    set("temp_directory", eco_sql_str(temp_dir))
  }
  for (k in names(more)) {
    v <- more[[k]]
    if (is.null(v)) {
      next
    }
    set(
      k,
      if (is.character(v)) {
        eco_sql_str(v)
      } else if (is.logical(v)) {
        tolower(v)
      } else {
        v
      }
    )
  }
  for (e in extensions) {
    DBI::dbExecute(con, paste0("INSTALL ", e, "; LOAD ", e, ";"))
  }
  con
}

#' Byte sizes: parse DuckDB size strings, total RAM
#'
#' `eco_parse_bytes()` parses sizes such as `"28.7 GiB"`, `"512MB"`, `"4G"` or
#' `"1024"` (binary units: K = 1024). `eco_total_ram_bytes()` is the physical
#' RAM, derived from DuckDB (a fresh connection's `memory_limit` is 80% of it),
#' so no platform-specific code is needed; cached for the session once known.
#'
#' @param x Character vector.
#' @return `eco_parse_bytes()`: bytes (double), `NA` where `x` is not a size.
#'   `eco_total_ram_bytes()`: bytes, or `NA_real_` if unknown.
#' @examples
#' eco_parse_bytes(c("28.7 GiB", "512MB", "x"))
#' eco_total_ram_bytes()
#' @export
eco_parse_bytes <- function(x) {
  x <- trimws(as.character(x))
  vapply(
    regmatches(
      x,
      regexec("^([0-9.]+)\\s*([KMGTP]?)i?B?$", x, ignore.case = TRUE)
    ),
    function(m) {
      if (length(m) != 3L) {
        return(NA_real_)
      }
      mult <- switch(
        toupper(m[[3L]]),
        K = 1024,
        M = 1024^2,
        G = 1024^3,
        T = 1024^4,
        P = 1024^5,
        1
      )
      as.numeric(m[[2L]]) * mult
    },
    0
  )
}

#' @rdname eco_parse_bytes
#' @export
eco_total_ram_bytes <- local({
  cached <- NULL
  function() {
    if (!is.null(cached)) {
      return(cached)
    }
    out <- tryCatch(
      {
        con <- DBI::dbConnect(eco_duckdb())
        on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
        v <- DBI::dbGetQuery(
          con,
          "SELECT current_setting('memory_limit') AS v"
        )$v[[1L]]
        eco_parse_bytes(v) / 0.8
      },
      error = function(e) NA_real_
    )
    if (!is.na(out)) {
      cached <<- out
    }
    out
  }
})

#' SQL string and list literals
#'
#' `eco_sql_str()` quotes each value as a SQL string literal (`'it''s'`), `NA`
#' as `NULL`. `eco_sql_list()` gives one list literal of all values
#' (`['a', 'b']`), e.g. for `read_parquet()`.
#'
#' @param x Values (converted with `as.character()`).
#' @param paths For `eco_sql_list()`: turn `\` into `/` first (DuckDB wants
#'   forward slashes in paths on all platforms).
#' @return `eco_sql_str()`: a character vector as long as `x`.
#'   `eco_sql_list()`: one string.
#' @examples
#' eco_sql_str("it's")
#' eco_sql_list(c("a.parquet", "b.parquet"))
#' @export
eco_sql_str <- function(x) {
  x <- as.character(x)
  if (!length(x)) {
    return(character())
  }
  out <- paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
  out[is.na(x)] <- "NULL"
  out
}

#' @rdname eco_sql_str
#' @export
eco_sql_list <- function(x, paths = FALSE) {
  x <- as.character(x)
  if (paths) {
    x <- gsub("\\", "/", x, fixed = TRUE)
  }
  paste0("[", paste(eco_sql_str(x), collapse = ", "), "]")
}
