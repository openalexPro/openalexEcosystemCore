# The rule data must match STANDARD.md (only when run inside the ecosystem repo).
std <- function() {
  f <- normalizePath(test_path("../../../../STANDARD.md"), mustWork = FALSE)
  if (!file.exists(f)) {
    skip("STANDARD.md not found (not run inside openalexPro_Ecosystem)")
  }
  readLines(f, encoding = "UTF-8")
}

test_that("rule ids match STANDARD.md", {
  s <- std()
  ids <- unique(unlist(regmatches(
    s,
    gregexpr(
      "(?<=^- \\*\\*|^  - \\*\\*)[A-Z][0-9]+[a-z]?(?=\\*\\*)",
      s,
      perl = TRUE
    )
  )))
  expect_setequal(setdiff(standard_rules()$rule, "API"), ids)
})

test_that("prefixes and schemes match STANDARD.md", {
  s <- paste(std(), collapse = "\n")
  i5 <- regmatches(
    s,
    regexpr("(?s)\\*\\*I5\\*\\*.*?\\n- \\*\\*I6", s, perl = TRUE)
  )
  pre <- sub(
    "^\\s*\\| `([a-z0-9]+)`.*$",
    "\\1",
    grepv("^\\s*\\| `[a-z0-9]+`", strsplit(i5, "\n")[[1]])
  )
  expect_setequal(standard_prefixes()$prefix, pre)
  i7 <- regmatches(s, regexpr("(?s)\\*\\*I7\\*\\*.*?\\n\\n", s, perl = TRUE))
  sch <- setdiff(
    gsub("`", "", unlist(regmatches(i7, gregexpr("`[a-z0-9]+`", i7)))),
    "ids"
  )
  expect_setequal(standard_schemes(), sch)
  expect_equal(
    standard_version(),
    sub(
      "^\\*\\*Version:\\*\\* ([0-9.]+).*$",
      "\\1",
      grepv("^\\*\\*Version", std())
    )
  )
})

test_that("section headings exist in STANDARD.md", {
  h <- sub("^#+ ", "", grepv("^## ", std()))
  s <- openalexEcosystemCore:::sections()
  expect_true(all(stats::na.omit(s$heading) %in% h))
})

test_that("rule levels match STANDARD.md (first MUST/SHOULD/MAY in each rule)", {
  s <- paste(std(), collapse = "\n")
  m <- gregexpr(
    "(?ms)^\\s*- \\*\\*([A-Z][0-9]+[a-z]?)\\*\\*(.*?)(?=^\\s*- \\*\\*[A-Z]|\\n\\n)",
    s,
    perl = TRUE
  )
  blocks <- regmatches(s, m)[[1]]
  id <- sub(
    "(?s)^\\s*- \\*\\*([A-Z][0-9]+[a-z]?)\\*\\*.*$",
    "\\1",
    blocks,
    perl = TRUE
  )
  lvl <- regmatches(blocks, regexpr("\\b(MUST|SHOULD|MAY)\\b", blocks))
  r <- standard_rules()
  expect_equal(
    r$level[match(id, r$rule)],
    lvl,
    label = paste(id, collapse = " ")
  )
})
