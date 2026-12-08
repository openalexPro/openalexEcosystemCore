#' Agent skills of the ecosystem
#'
#' Skills are folders with a `SKILL.md` (Agent Skills format, read by Claude
#' Code, Codex, Gemini CLI and others). There are three kinds:
#' - **package** skills ship with a package in `inst/skills/<name>/`: usage
#'   scenarios of that package (alone and with others);
#' - **development** skills (writing and checking ecosystem packages) and
#' - **problem** skills (entry points: "build a corpus", "export to Zotero",
#'   ...) live in `skills/` of the ecosystem root repository and are downloaded,
#'   as they change more often than packages are released.
#'
#' `skill_list()` lists skills and whether they are installed for `target`;
#' `skill_install()` copies them there.
#'
#' @param which `"package"` (the skills of `package`), `"packages"` (of all
#'   installed ecosystem packages: those with `Config/openalexPro/standard` in
#'   `DESCRIPTION`), `"ecosystem"` (downloaded from the root repository) or
#'   `"all"` (`"packages"` and `"ecosystem"`).
#' @param package Package name, for `which = "package"`.
#' @param target Agent to install for: `"claude"`, `"codex"`, `"gemini"`,
#'   `"agents"` (the shared `.agents/skills`, read by Codex and Gemini CLI), or
#'   `"zip"` (one archive per skill in `output`, e.g. to upload to claude.ai).
#' @param scope `"user"` (the agent's folder in the home directory) or
#'   `"project"` (below `project`).
#' @param project Project folder, for `scope = "project"`.
#' @param rev Git ref (branch, tag or commit) of the root repository to
#'   download ecosystem skills from. The setting `skills_source`
#'   (`eco_set("openalexEcosystemCore", skills_source = "<root>/skills")`, or the
#'   environment variable `OPENALEXECOSYSTEMCORE_SKILLS_SOURCE`) uses a local
#'   folder instead, e.g. offline or before changes reach `main`; its version is
#'   the last commit that changed the folder (`-dirty` with uncommitted
#'   changes), or `"local"` outside git.
#' @return `skill_list()`: a data frame with `name`, `type`, `source` (package
#'   or `"ecosystem"`), `version` (package version, or the commit of the root
#'   repository), `description`, `status` (`"not installed"`, `"installed"`,
#'   `"outdated"`, or `"other"` for a folder of that name not installed by
#'   `skill_install()`) and `path` (the source folder).
#' @examples
#' skill_list("package", package = "openalexEcosystemCore")
#' \dontrun{
#' skill_list("all")
#' skill_install("openalex-pro", which = "packages", target = "codex")
#' }
#' @export
skill_list <- function(
  which = c("package", "packages", "ecosystem", "all"),
  package = NULL,
  target = c("claude", "codex", "gemini", "agents", "zip"),
  scope = c("user", "project"),
  project = ".",
  rev = "main"
) {
  which <- match.arg(which)
  target <- match.arg(target)
  scope <- match.arg(scope)
  s <- switch(
    which,
    package = {
      if (is.null(package)) {
        stop("Give `package` for `which = \"package\"`.", call. = FALSE)
      }
      package_skills(package)
    },
    packages = do.call(rbind, lapply(ecosystem_packages(), package_skills)),
    ecosystem = ecosystem_skills(rev),
    all = rbind(
      do.call(rbind, lapply(ecosystem_packages(), package_skills)),
      ecosystem_skills(rev)
    )
  )
  if (is.null(s)) {
    s <- skill_frame()
  }
  dest <- if (target == "zip") NULL else skill_dir(target, scope, project)
  s$status <- vapply(
    seq_len(nrow(s)),
    function(i) skill_status(dest, s$name[i], s$version[i]),
    ""
  )
  s[
    order(s$type, s$name),
    c("name", "type", "source", "version", "description", "status", "path"),
    drop = FALSE
  ]
}

#' @rdname skill_list
#' @param skill Names of the skills to install; `NULL` for all of `which`.
#' @param output Folder for the archives of `target = "zip"`.
#' @param overwrite Replace installed copies (`"installed"`, `"outdated"`).
#'   A folder not installed by `skill_install()` (`"other"`) is never replaced.
#' @return `skill_install()`: the installed folders (or archives), invisibly.
#' @export
skill_install <- function(
  skill = NULL,
  which = c("package", "packages", "ecosystem", "all"),
  package = NULL,
  target = c("claude", "codex", "gemini", "agents", "zip"),
  scope = c("user", "project"),
  project = ".",
  output = ".",
  overwrite = FALSE,
  rev = "main"
) {
  which <- match.arg(which)
  target <- match.arg(target)
  scope <- match.arg(scope)
  s <- skill_list(which, package, target, scope, project, rev)
  if (!is.null(skill)) {
    miss <- setdiff(skill, s$name)
    if (length(miss)) {
      stop(
        "No skill ",
        toString(miss),
        " in `which = \"",
        which,
        "\"`.",
        call. = FALSE
      )
    }
    s <- s[s$name %in% skill, , drop = FALSE]
  }
  if (target == "zip") {
    dir.create(output, recursive = TRUE, showWarnings = FALSE)
    out <- vapply(
      seq_len(nrow(s)),
      function(i) {
        z <- file.path(normalizePath(output), paste0(s$name[i], ".zip"))
        unlink(z)
        old <- setwd(dirname(s$path[i]))
        on.exit(setwd(old))
        if (utils::zip(z, s$name[i], flags = "-r9Xq") != 0) {
          stop("Could not write ", z, call. = FALSE)
        }
        z
      },
      ""
    )
    return(invisible(out))
  }
  dest <- skill_dir(target, scope, project)
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  out <- character()
  for (i in seq_len(nrow(s))) {
    to <- file.path(dest, s$name[i])
    st <- s$status[i]
    if (st == "other") {
      warning(
        "Skipped ",
        s$name[i],
        ": ",
        to,
        " exists and was not installed by skill_install().",
        call. = FALSE
      )
      next
    }
    if (st %in% c("installed", "outdated") && !overwrite) {
      message(
        "Skipped ",
        s$name[i],
        " (",
        st,
        "); use `overwrite = TRUE` to replace it."
      )
      next
    }
    tmp <- tempfile("skill_", tmpdir = dest)
    dir.create(tmp)
    file.copy(
      list.files(s$path[i], full.names = TRUE, all.files = TRUE, no.. = TRUE),
      tmp,
      recursive = TRUE
    )
    jsonlite::write_json(
      list(
        source = s$source[i],
        version = s$version[i],
        installed_by = "openalexEcosystemCore"
      ),
      file.path(tmp, ".openalex_skill.json"),
      auto_unbox = TRUE
    )
    eco_replace_file(tmp, to)
    out <- c(out, to)
  }
  invisible(out)
}

#' Check skill folders
#'
#' Checks each `<dir>/<name>/SKILL.md`: frontmatter with `name` equal to the
#' folder name (lowercase letters, digits and `-`, starting with `openalex`)
#' and a `description`, and that every skill name it mentions in backticks
#' (`` `openalex-...` ``) is one of `known` or of the skills in `dir`.
#' `expect_valid_skills()` is the testthat expectation for package tests.
#'
#' @param dir Folder of skill folders (`inst/skills` in a package source).
#' @param known Other skill names that may be mentioned (e.g. the ecosystem
#'   skills); `NULL` skips checking mentions.
#' @return `check_skills()`: a data frame of problems (`skill`, `problem`);
#'   no rows when all is fine.
#' @export
check_skills <- function(dir, known = NULL) {
  probs <- skill_problem_frame()
  folders <- list.dirs(dir, recursive = FALSE)
  names <- basename(folders)
  add <- function(s, p) probs[nrow(probs) + 1L, ] <<- list(s, p)
  for (f in folders) {
    n <- basename(f)
    md <- file.path(f, "SKILL.md")
    if (!file.exists(md)) {
      add(n, "no SKILL.md")
      next
    }
    fm <- skill_frontmatter(md)
    if (is.null(fm)) {
      add(n, "no frontmatter (--- ... ---)")
      next
    }
    if (!identical(fm$name, n)) {
      add(
        n,
        paste0("`name` is ", fm$name %||% "missing", ", not the folder name")
      )
    }
    if (!grepl("^openalex[a-z0-9-]*$", n)) {
      add(
        n,
        "name must be lowercase letters, digits and `-`, starting with `openalex`"
      )
    }
    if (!nzchar(fm$description %||% "")) {
      add(n, "no `description`")
    }
    if (!is.null(known)) {
      txt <- paste(
        readLines(md, warn = FALSE, encoding = "UTF-8"),
        collapse = "\n"
      )
      ment <- unique(gsub(
        "`",
        "",
        unlist(regmatches(txt, gregexpr("`openalex-[a-z0-9-]+`", txt)))
      ))
      bad <- setdiff(ment, c(known, names))
      if (length(bad)) {
        add(n, paste("mentions unknown skills:", toString(bad)))
      }
    }
  }
  probs
}

#' @rdname check_skills
#' @param ecosystem Also accept mentions of the ecosystem skills (downloaded
#'   from `rev`; skipped offline). Mentions of openalexEcosystemCore's own skills
#'   are always accepted.
#' @param rev Git ref of the root repository.
#' @export
expect_valid_skills <- function(
  dir = "inst/skills",
  ecosystem = TRUE,
  rev = "main"
) {
  known <- character()
  if (ecosystem) {
    eco <- tryCatch(ecosystem_skills(rev), error = function(e) NULL)
    if (is.null(eco)) {
      testthat::skip("ecosystem skills not reachable")
    }
    known <- eco$name
  }
  # every ecosystem package depends on the core, so its skills may be named too
  known <- c(
    known,
    read_skills(
      system.file("skills", package = "openalexEcosystemCore"),
      "package",
      "",
      ""
    )$name
  )
  p <- check_skills(dir, known)
  testthat::expect(
    nrow(p) == 0L,
    paste0(
      "Invalid skills in ",
      dir,
      ":\n",
      paste0("  ", p$skill, ": ", p$problem, collapse = "\n")
    )
  )
  invisible(p)
}

# ---- internals -------------------------------------------------------------

skill_repo <- "openalexPro/openalexPro_Ecosystem"

skill_frame <- function() {
  data.frame(
    name = character(),
    type = character(),
    source = character(),
    version = character(),
    description = character(),
    path = character()
  )
}
skill_problem_frame <- function() {
  data.frame(skill = character(), problem = character())
}

# Agent skill folder for `target` and `scope`.
skill_dir <- function(target, scope, project = ".") {
  sub <- c(
    claude = ".claude",
    codex = ".codex",
    gemini = ".gemini",
    agents = ".agents"
  )[[target]]
  file.path(
    if (scope == "user") {
      path.expand("~")
    } else {
      normalizePath(project, mustWork = FALSE)
    },
    sub,
    "skills"
  )
}

skill_status <- function(dest, name, version) {
  if (is.null(dest)) {
    return("not installed")
  }
  d <- file.path(dest, name)
  if (!dir.exists(d)) {
    return("not installed")
  }
  m <- file.path(d, ".openalex_skill.json")
  if (!file.exists(m)) {
    return("other")
  }
  if (identical(jsonlite::read_json(m)$version, version)) {
    "installed"
  } else {
    "outdated"
  }
}

# Frontmatter of a SKILL.md: top-level `key: value` pairs, and `metadata:`'s
# indented pairs as `metadata` (a list); NULL without frontmatter.
skill_frontmatter <- function(md) {
  l <- readLines(md, warn = FALSE, encoding = "UTF-8")
  end <- which(l == "---")
  if (length(end) < 2L || end[1] != 1L) {
    return(NULL)
  }
  l <- l[2:(end[2] - 1L)]
  unq <- function(v) sub("^([\"'])(.*)\\1$", "\\2", trimws(v))
  out <- list()
  meta <- list()
  in_meta <- FALSE
  for (x in l) {
    if (grepl("^[A-Za-z_-]+:", x)) {
      k <- sub(":.*$", "", x)
      v <- sub("^[^:]*:\\s*", "", x)
      in_meta <- k == "metadata" && !nzchar(v)
      if (!in_meta) out[[k]] <- unq(v)
    } else if (in_meta && grepl("^\\s+[A-Za-z_-]+:", x)) {
      meta[[sub(":.*$", "", trimws(x))]] <- unq(sub("^[^:]*:\\s*", "", x))
    }
  }
  if (length(meta)) {
    out$metadata <- meta
  }
  out
}

# Skills below `dir` as a skill_frame().
read_skills <- function(dir, type, source, version) {
  f <- list.dirs(dir, recursive = FALSE)
  f <- f[file.exists(file.path(f, "SKILL.md"))]
  if (!length(f)) {
    return(skill_frame())
  }
  do.call(
    rbind,
    lapply(f, function(x) {
      fm <- skill_frontmatter(file.path(x, "SKILL.md")) %||% list()
      data.frame(
        name = basename(x),
        type = fm$metadata$type %||% type,
        source = source,
        version = version,
        description = fm$description %||% "",
        path = x
      )
    })
  )
}

package_skills <- function(package) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Package ", package, " is not installed.", call. = FALSE)
  }
  read_skills(
    system.file("skills", package = package),
    "package",
    package,
    as.character(utils::packageVersion(package))
  )
}

# Installed packages that follow the standard (P2a) and ship skills.
ecosystem_packages <- function() {
  ip <- utils::installed.packages(fields = "Config/openalexPro/standard")
  p <- unique(ip[!is.na(ip[, "Config/openalexPro/standard"]), "Package"])
  p[vapply(p, function(x) nzchar(system.file("skills", package = x)), TRUE)]
}

.skills_cache <- new.env(parent = emptyenv())

# Version of a local skills folder: the last commit that changed it, with
# "-dirty" when it has uncommitted changes; "local" outside git.
local_skills_version <- function(dir) {
  git <- function(...) {
    suppressWarnings(tryCatch(
      system2(
        "git",
        c("-C", shQuote(normalizePath(dir)), ...),
        stdout = TRUE,
        stderr = FALSE
      ),
      error = function(e) character()
    ))
  }
  sha <- git("log", "-1", "--format=%H", "--", ".")
  if (length(sha) != 1L || !nzchar(sha)) {
    return("local")
  }
  if (length(git("status", "--porcelain", "--", "."))) {
    paste0(sha, "-dirty")
  } else {
    sha
  }
}

# The root repository's skills/ at `rev`, downloaded once per session.
ecosystem_skills <- function(rev = "main") {
  local <- eco_get("openalexEcosystemCore", "skills_source")
  if (nzchar(local) && is.null(.skills_cache[[rev]])) {
    if (!dir.exists(local)) {
      stop("Setting `skills_source` is not a folder: ", local, call. = FALSE)
    }
    return(read_skills(
      local,
      "problem",
      "ecosystem",
      local_skills_version(local)
    ))
  }
  src <- .skills_cache[[rev]] %||%
    (.skills_cache[[rev]] <- download_skills(rev))
  read_skills(src$dir, "problem", "ecosystem", src$commit)
}

download_skills <- function(rev) {
  sha_file <- tempfile()
  ok <- tryCatch(
    utils::download.file(
      sprintf("https://api.github.com/repos/%s/commits/%s", skill_repo, rev),
      sha_file,
      quiet = TRUE,
      mode = "wb",
      headers = c(Accept = "application/vnd.github.sha")
    ) ==
      0,
    error = function(e) FALSE,
    warning = function(w) FALSE
  )
  if (!ok) {
    stop(
      "Could not reach github.com/",
      skill_repo,
      " for `rev = \"",
      rev,
      "\"` (offline, or no such ref).",
      call. = FALSE
    )
  }
  sha <- trimws(readLines(sha_file, warn = FALSE)[1])
  tgz <- tempfile(fileext = ".tar.gz")
  utils::download.file(
    sprintf("https://codeload.github.com/%s/tar.gz/%s", skill_repo, sha),
    tgz,
    quiet = TRUE,
    mode = "wb"
  )
  exdir <- tempfile("eco_skills_")
  files <- utils::untar(tgz, list = TRUE)
  utils::untar(
    tgz,
    files = grepv("^[^/]+/skills/", files),
    exdir = exdir
  )
  list(
    dir = file.path(list.dirs(exdir, recursive = FALSE)[1], "skills"),
    commit = sha
  )
}

# The `metadata: type:` of each skill below `dir` (root repository check).
skill_list_types <- function(dir) read_skills(dir, NA_character_, "", "")$type
