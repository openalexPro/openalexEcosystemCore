# Settings of the ecosystem packages: kept in an environment (not options()),
# saved to the user's config folder on every change.

.eco <- new.env(parent = emptyenv())
.eco$spec <- list() # registered settings, per package
.eco$values <- list() # set values, per package

#' Define one setting
#'
#' Used with [eco_register()] in a package's `.onLoad()`.
#'
#' @param default Value when nothing is set. Its type is used to convert
#'   values from environment variables.
#' @param check `NULL`, or a function that returns `TRUE` for a valid value.
#' @param description One line shown by [eco_list()].
#' @return A setting definition.
#' @seealso [eco_register()]
#' @export
eco_setting <- function(default = NULL, check = NULL, description = "") {
  if (!is.null(check) && !is.function(check)) {
    stop("`check` must be a function or NULL.", call. = FALSE)
  }
  structure(
    list(default = default, check = check, description = description),
    class = "eco_setting"
  )
}

#' Register a package's settings
#'
#' Call from the package's `.onLoad()`. Values saved earlier are loaded and
#' checked; invalid ones are dropped with a warning.
#'
#' @param pkg Package name.
#' @param ... Named [eco_setting()] definitions.
#' @return `pkg`, invisibly.
#' @examples
#' eco_register("myPkg",
#'   verbose = eco_setting(TRUE, eco_is_flag, "Print progress messages"),
#'   api_key = eco_setting("API_myservice", eco_is_string, "Keyring entry of the API key")
#' )
#' eco_get("myPkg", "verbose")
#' @export
eco_register <- function(pkg, ...) {
  spec <- list(...)
  if (!length(spec) || is.null(names(spec)) || !all(nzchar(names(spec)))) {
    stop("All settings must be named.", call. = FALSE)
  }
  if (!all(vapply(spec, inherits, TRUE, "eco_setting"))) {
    stop("Settings must be created with eco_setting().", call. = FALSE)
  }
  .eco$spec[[pkg]] <- spec
  saved <- read_settings(eco_config_file())[[pkg]]
  .eco$values[[pkg]] <- valid_values(pkg, saved, warn = TRUE)
  invisible(pkg)
}

#' Get a setting
#'
#' Order: value set in this session (or loaded from the saved settings), then
#' the environment variable `<PKG>_<NAME>` (upper case, e.g.
#' `OPENALEXPRO_VERBOSE`), then the default.
#'
#' @param pkg Package name.
#' @param name Setting name.
#' @return The value.
#' @export
eco_get <- function(pkg, name) {
  s <- spec_of(pkg, name)
  ev <- Sys.getenv(env_name(pkg, name))
  v <- .eco$values[[pkg]][[name]]
  if (!is.null(v)) {
    return(v)
  }
  if (nzchar(ev)) {
    return(from_env(ev, s, pkg, name))
  }
  s$default
}

#' Change settings
#'
#' Checks the values and saves all settings to [eco_config_file()]. `NULL`
#' unsets a setting.
#'
#' @param pkg Package name.
#' @param ... `name = value` pairs.
#' @param .save Save to the settings file (default `TRUE`).
#' @return The previous values, invisibly.
#' @export
eco_set <- function(pkg, ..., .save = TRUE) {
  new <- list(...)
  if (!length(new) || is.null(names(new)) || !all(nzchar(names(new)))) {
    stop("Give settings as `name = value`.", call. = FALSE)
  }
  old <- lapply(names(new), function(n) eco_get(pkg, n))
  names(old) <- names(new)
  for (n in names(new)) {
    v <- new[[n]]
    if (is.null(v)) {
      .eco$values[[pkg]][[n]] <- NULL
    } else {
      check_value(pkg, n, v)
      .eco$values[[pkg]][n] <- list(v)
    }
  }
  if (.save) {
    write_settings()
  }
  invisible(old)
}

#' Reset settings to their defaults
#'
#' @param pkg Package name.
#' @param names Settings to reset; `NULL` for all of `pkg`.
#' @inheritParams eco_set
#' @return `NULL`, invisibly.
#' @export
eco_reset <- function(pkg, names = NULL, .save = TRUE) {
  if (is.null(names)) {
    .eco$values[[pkg]] <- list()
  } else {
    for (n in names) {
      spec_of(pkg, n)
    }
    .eco$values[[pkg]][names] <- NULL
  }
  if (.save) {
    write_settings()
  }
  invisible()
}

#' List settings
#'
#' @param pkg Package name; `NULL` for all registered packages.
#' @return A data frame: `package`, `name`, `value` (as text), `source`
#'   (`"set"`, `"env"` or `"default"`) and `description`.
#' @export
eco_list <- function(pkg = NULL) {
  pkgs <- pkg %||% names(.eco$spec)
  rows <- lapply(pkgs, function(p) {
    sp <- .eco$spec[[p]]
    if (is.null(sp)) {
      stop("No settings registered for ", p, ".", call. = FALSE)
    }
    do.call(
      rbind,
      lapply(names(sp), function(n) {
        s <- sp[[n]]
        env_set <- nzchar(Sys.getenv(env_name(p, n)))
        src <- if (!is.null(.eco$values[[p]][[n]])) {
          "set"
        } else if (env_set) {
          "env"
        } else {
          "default"
        }
        data.frame(
          package = p,
          name = n,
          value = format_value(eco_get(p, n)),
          source = src,
          description = s$description,
          stringsAsFactors = FALSE
        )
      })
    )
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(
      package = character(),
      name = character(),
      value = character(),
      source = character(),
      description = character()
    )
  }
  out
}

#' Save or load settings
#'
#' `eco_save()` writes the settings to a JSON file, e.g. to keep
#' them with a project; `eco_load()` reads such a file, checks the values and
#' saves them as the current settings.
#'
#' @param file JSON file.
#' @param pkg Packages to save or load; `NULL` for all.
#' @inheritParams eco_set
#' @return `file`, invisibly.
#' @export
eco_save <- function(file, pkg = NULL) {
  v <- all_values()
  if (!is.null(pkg)) {
    v <- v[intersect(names(v), pkg)]
  }
  write_json_atomic(v, file)
  invisible(file)
}

#' @rdname eco_save
#' @export
eco_load <- function(file, pkg = NULL, .save = TRUE) {
  v <- read_settings(file, must_exist = TRUE)
  for (p in pkg %||% names(v)) {
    if (is.null(.eco$spec[[p]])) {
      warning("No settings registered for ", p, "; skipped.", call. = FALSE)
      next
    }
    .eco$values[[p]] <- utils::modifyList(
      .eco$values[[p]] %||% list(),
      valid_values(p, v[[p]], warn = TRUE)
    )
  }
  if (.save) {
    write_settings()
  }
  invisible(file)
}

#' Settings file
#'
#' `tools::R_user_dir("openalexEcosystemCore", "config")/settings.json`. The
#' environment variable `OPENALEX_ECO_CONFIG_DIR` overrides the folder; under
#' testthat (env var `TESTTHAT`) it defaults to a folder in [tempdir()], so
#' tests never touch the user's settings.
#'
#' @return The path.
#' @export
eco_config_file <- function() {
  dir <- Sys.getenv("OPENALEX_ECO_CONFIG_DIR")
  if (!nzchar(dir)) {
    dir <- if (identical(Sys.getenv("TESTTHAT"), "true")) {
      file.path(tempdir(), "openalexEcosystemCore")
    } else {
      tools::R_user_dir("openalexEcosystemCore", "config")
    }
  }
  file.path(dir, "settings.json")
}

#' API key from the keyring
#'
#' The setting `name` of `pkg` holds the name of a keyring entry (e.g.
#' `"API_openalex"`), not the key; this reads the key with
#' [keyring::key_get()]. Keys are never stored by this package: add them with
#' `keyring::key_set()`. Without a system keyring (CI, servers) use keyring's
#' environment backend: `R_KEYRING_BACKEND=env` and the key in an environment
#' variable named like the entry.
#'
#' @param pkg Package name.
#' @param name Setting that holds the keyring entry name.
#' @return The key, or `NULL` if the entry, the key or the keyring package is
#'   missing.
#' @export
eco_key <- function(pkg, name = "api_key") {
  entry <- eco_get(pkg, name)
  if (!(is.character(entry) && length(entry) == 1 && nzchar(entry))) {
    return(NULL)
  }
  if (!requireNamespace("keyring", quietly = TRUE)) {
    return(NULL)
  }
  key <- tryCatch(keyring::key_get(entry), error = function(e) NULL)
  if (is.character(key) && length(key) == 1 && nzchar(key)) key
}

#' Check an API key argument
#'
#' For the `api_key` argument of a package function, usually defaulting to
#' [eco_key()]. A missing key (`NULL` or `""`) is an error when `required`,
#' with a message that names the keyring entry to fill.
#'
#' @param key The key given.
#' @param pkg Package name.
#' @param name Setting that holds the keyring entry name.
#' @param required Whether a key is needed.
#' @return `key`, or `NULL` when it is missing and not `required`.
#' @export
eco_check_key <- function(key, pkg, name = "api_key", required = TRUE) {
  if (!is.null(key) && !(is.character(key) && length(key) == 1)) {
    stop("`api_key` must be NULL or a single string.", call. = FALSE)
  }
  if (!is.null(key) && !is.na(key) && nzchar(key)) {
    return(key)
  }
  if (!required) {
    return(NULL)
  }
  entry <- eco_get(pkg, name)
  stop(
    "No API key: give `api_key`, store it with `keyring::key_set(\"",
    entry,
    "\")`, or choose another keyring entry with `openalexEcosystemCore::eco_set(\"",
    pkg,
    "\", ",
    name,
    " = \"<entry>\")`.",
    call. = FALSE
  )
}

#' Check helpers for [eco_setting()]
#'
#' @param x Value.
#' @return `TRUE` or `FALSE`.
#' @name eco_checks
NULL

#' @rdname eco_checks
#' @export
eco_is_flag <- function(x) is.logical(x) && length(x) == 1 && !is.na(x)

#' @rdname eco_checks
#' @export
eco_is_string <- function(x) is.character(x) && length(x) == 1 && !is.na(x)

#' @rdname eco_checks
#' @export
eco_is_count <- function(x) {
  is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 0 && x == round(x)
}

# -- internals ---------------------------------------------------------------

spec_of <- function(pkg, name) {
  sp <- .eco$spec[[pkg]]
  if (is.null(sp)) {
    stop("No settings registered for ", pkg, ".", call. = FALSE)
  }
  s <- sp[[name]]
  if (is.null(s)) {
    stop(
      "Unknown setting `",
      name,
      "` of ",
      pkg,
      ". Known: ",
      paste(names(sp), collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  s
}

env_name <- function(pkg, name) {
  toupper(gsub("[^A-Za-z0-9]", "_", paste(pkg, name, sep = "_")))
}

check_value <- function(pkg, name, v) {
  s <- spec_of(pkg, name)
  if (!is.null(s$check) && !isTRUE(s$check(v))) {
    stop(
      "Invalid value for `",
      name,
      "` of ",
      pkg,
      ": ",
      format_value(v),
      call. = FALSE
    )
  }
  invisible(TRUE)
}

valid_values <- function(pkg, v, warn = FALSE) {
  out <- list()
  for (n in names(v)) {
    s <- .eco$spec[[pkg]][[n]]
    ok <- !is.null(s) && (is.null(s$check) || isTRUE(s$check(v[[n]])))
    if (ok) {
      out[n] <- list(v[[n]])
    } else if (warn) {
      warning(
        "Saved setting `",
        n,
        "` of ",
        pkg,
        " is unknown or invalid; ignored.",
        call. = FALSE
      )
    }
  }
  out
}

from_env <- function(ev, s, pkg, name) {
  v <- switch(
    typeof(s$default),
    logical = as.logical(ev),
    integer = suppressWarnings(as.integer(ev)),
    double = suppressWarnings(as.numeric(ev)),
    ev
  )
  if (!is.character(v) && is.na(v)) {
    stop(
      "Environment variable ",
      env_name(pkg, name),
      " = \"",
      ev,
      "\" is not a valid ",
      typeof(s$default),
      ".",
      call. = FALSE
    )
  }
  check_value(pkg, name, v)
  v
}

format_value <- function(v) {
  if (is.null(v)) {
    return("NULL")
  }
  paste(format(v), collapse = ", ")
}

# Saved values of all packages: registered ones from the session, the rest
# (packages not loaded) as they are in the file.
all_values <- function() {
  v <- read_settings(eco_config_file())
  for (p in names(.eco$spec)) {
    v[p] <- list(.eco$values[[p]])
  }
  Filter(length, v)
}

write_settings <- function() write_json_atomic(all_values(), eco_config_file())

write_json_atomic <- function(x, file) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(".settings", tmpdir = dirname(file), fileext = ".json")
  on.exit(unlink(tmp))
  x <- if (length(x)) x else structure(list(), names = character())
  jsonlite::write_json(
    x,
    tmp,
    auto_unbox = TRUE,
    pretty = TRUE,
    digits = NA,
    null = "null"
  )
  if (!file.rename(tmp, file)) {
    stop("Could not write ", file, ".", call. = FALSE)
  }
  invisible(file)
}

read_settings <- function(file, must_exist = FALSE) {
  if (!file.exists(file)) {
    if (must_exist) {
      stop("No such file: ", file, call. = FALSE)
    }
    return(list())
  }
  tryCatch(
    jsonlite::read_json(file, simplifyVector = TRUE),
    error = function(e) {
      warning(
        "Could not read settings file ",
        file,
        ": ",
        conditionMessage(e),
        call. = FALSE
      )
      list()
    }
  )
}
