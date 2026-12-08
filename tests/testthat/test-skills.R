make_skill <- function(
  dir,
  name,
  description = "Does things.",
  body = "",
  type = NULL
) {
  dir.create(file.path(dir, name), recursive = TRUE, showWarnings = FALSE)
  writeLines(
    c(
      "---",
      paste0("name: ", name),
      paste0("description: ", description),
      if (!is.null(type)) c("metadata:", paste0("  type: ", type)),
      "---",
      "",
      body
    ),
    file.path(dir, name, "SKILL.md")
  )
}

local_ecosystem <- function(env = parent.frame()) {
  d <- withr::local_tempdir(.local_envir = env)
  make_skill(d, "openalex-build-corpus", "Build a corpus.", type = "problem")
  make_skill(
    d,
    "openalex-compliance-fix",
    "Fix compliance.",
    type = "development"
  )
  assign("test", list(dir = d, commit = "abc123"), envir = .skills_cache)
  withr::defer(rm("test", envir = .skills_cache), envir = env)
  d
}

test_that("frontmatter is read, with metadata", {
  d <- withr::local_tempdir()
  make_skill(d, "openalex-x", "\"Quoted: yes\"", type = "problem")
  fm <- skill_frontmatter(file.path(d, "openalex-x", "SKILL.md"))
  expect_equal(fm$name, "openalex-x")
  expect_equal(fm$description, "Quoted: yes")
  expect_equal(fm$metadata$type, "problem")
})

test_that("ecosystem skills are listed with type and commit", {
  local_ecosystem()
  s <- skill_list("ecosystem", rev = "test", target = "zip")
  expect_equal(s$name, c("openalex-compliance-fix", "openalex-build-corpus"))
  expect_equal(s$type, c("development", "problem"))
  expect_true(all(
    s$version == "abc123" &
      s$source == "ecosystem" &
      s$status == "not installed"
  ))
})

test_that("skill_install installs, reports status, refuses foreign folders", {
  local_ecosystem()
  proj <- withr::local_tempdir()
  p <- skill_install(
    "openalex-build-corpus",
    "ecosystem",
    target = "codex",
    scope = "project",
    project = proj,
    rev = "test"
  )
  expect_equal(
    p,
    file.path(normalizePath(proj), ".codex", "skills", "openalex-build-corpus")
  )
  expect_true(file.exists(file.path(p, "SKILL.md")))
  s <- skill_list(
    "ecosystem",
    target = "codex",
    scope = "project",
    project = proj,
    rev = "test"
  )
  expect_equal(s$status[s$name == "openalex-build-corpus"], "installed")
  # a newer commit makes it outdated; overwrite refreshes
  .skills_cache$test$commit <- "def456"
  s <- skill_list(
    "ecosystem",
    target = "codex",
    scope = "project",
    project = proj,
    rev = "test"
  )
  expect_equal(s$status[s$name == "openalex-build-corpus"], "outdated")
  expect_message(
    skill_install(
      "openalex-build-corpus",
      "ecosystem",
      target = "codex",
      scope = "project",
      project = proj,
      rev = "test"
    ),
    "outdated"
  )
  skill_install(
    "openalex-build-corpus",
    "ecosystem",
    target = "codex",
    scope = "project",
    project = proj,
    rev = "test",
    overwrite = TRUE
  )
  expect_equal(
    jsonlite::read_json(file.path(p, ".openalex_skill.json"))$version,
    "def456"
  )
  # a folder of the same name not installed by skill_install() is left alone
  make_skill(file.path(proj, ".codex", "skills"), "openalex-compliance-fix")
  expect_warning(
    skill_install(
      which = "ecosystem",
      target = "codex",
      scope = "project",
      project = proj,
      rev = "test",
      overwrite = TRUE
    ),
    "not installed by skill_install"
  )
  expect_error(
    skill_install("nope", "ecosystem", rev = "test"),
    "No skill nope"
  )
})

test_that("zip target writes one archive per skill", {
  skip_if(Sys.which("zip") == "", "no zip program")
  local_ecosystem()
  out <- withr::local_tempdir()
  z <- skill_install(
    which = "ecosystem",
    target = "zip",
    output = out,
    rev = "test"
  )
  expect_equal(
    basename(z),
    c("openalex-compliance-fix.zip", "openalex-build-corpus.zip")
  )
  expect_true(
    "openalex-build-corpus/SKILL.md" %in% utils::unzip(z[2], list = TRUE)$Name
  )
})

test_that("which = 'package' needs a package; packages are found by Config/openalexPro/standard", {
  expect_error(skill_list("package"), "Give `package`")
  expect_s3_class(
    skill_list("package", package = "openalexEcosystemCore", target = "zip"),
    "data.frame"
  )
  expect_false("stats" %in% ecosystem_packages())
})

test_that("check_skills finds bad names, missing descriptions and unknown mentions", {
  d <- withr::local_tempdir()
  make_skill(
    d,
    "openalex-good",
    body = "See `openalex-build-corpus` and `openalex-other`."
  )
  make_skill(d, "Bad_Name")
  make_skill(d, "openalex-nodesc", description = "")
  dir.create(file.path(d, "openalex-empty"))
  p <- check_skills(d, known = "openalex-build-corpus")
  expect_setequal(
    p$skill,
    c("openalex-good", "Bad_Name", "openalex-nodesc", "openalex-empty")
  )
  expect_match(p$problem[p$skill == "openalex-good"], "openalex-other")
  expect_equal(
    nrow(check_skills(d, known = NULL)[
      check_skills(d)$skill == "openalex-good",
    ]),
    0
  )
})

test_that("the package's own skills are valid", {
  expect_equal(
    nrow(check_skills(system.file(
      "skills",
      package = "openalexEcosystemCore"
    ))),
    0
  )
  root <- normalizePath(test_path("../../../../skills"), mustWork = FALSE)
  skip_if_not(dir.exists(root), "not run inside openalexPro_Ecosystem")
  assign("root", list(dir = root, commit = "local"), envir = .skills_cache)
  withr::defer(rm("root", envir = .skills_cache))
  expect_valid_skills(test_path("../../inst/skills"), rev = "root")
})

test_that("the root repository's skills are valid", {
  root <- normalizePath(test_path("../../../../skills"), mustWork = FALSE)
  skip_if_not(dir.exists(root), "not run inside openalexPro_Ecosystem")
  # root skills may name the base skill of each ecosystem package (P11)
  tsv <- utils::read.delim(
    test_path("../../../../repos.tsv"),
    comment.char = "#",
    header = FALSE
  )
  pkgs <- c(tsv$V1[tsv$V4 == "r-package"], "openalexEcosystemCore")
  known <- paste0("openalex-", tolower(sub("^openalex", "", pkgs)))
  p <- check_skills(root, known = known)
  expect(nrow(p) == 0, paste0(p$skill, ": ", p$problem, collapse = "\n"))
  # installed side by side, a root skill must not share a package skill's name
  expect_length(
    intersect(basename(list.dirs(root, recursive = FALSE)), known),
    0
  )
  expect_true(all(skill_list_types(root) %in% c("development", "problem")))
})

test_that("the setting skills_source uses a local folder", {
  d <- withr::local_tempdir()
  make_skill(d, "openalex-local", type = "problem")
  withr::local_envvar(OPENALEXECOSYSTEMCORE_SKILLS_SOURCE = d)
  s <- skill_list("ecosystem", target = "zip", rev = "anything")
  expect_equal(s$name, "openalex-local")
  expect_equal(s$version, "local")
})

test_that("a local skills folder in git is versioned by its last commit", {
  skip_if(Sys.which("git") == "", "no git")
  d <- withr::local_tempdir()
  make_skill(d, "openalex-local", type = "problem")
  git <- function(...) {
    system2("git", c("-C", d, ...), stdout = TRUE, stderr = TRUE)
  }
  git("init", "-q")
  git("add", ".")
  git("-c", "user.name=t", "-c", "user.email=t@t", "commit", "-q", "-m", "x")
  sha <- git("rev-parse", "HEAD")
  expect_equal(local_skills_version(d), sha)
  cat(
    "changed\n",
    file = file.path(d, "openalex-local", "SKILL.md"),
    append = TRUE
  )
  expect_equal(local_skills_version(d), paste0(sha, "-dirty"))
})
