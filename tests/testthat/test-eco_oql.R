# the built-in settings only: nothing is read or written
fmt <- function(...) eco_oql_format(..., config = NULL)

q_flat <- c(
  "get works from 2019-2027",
  'where title-abstract-keywords has (value* or (behaviour OR behavior) OR "a or b")',
  "and type is (article or review)"
)

# as OpenAlex's /query returns it
q_oa <- paste(
  "get works where full text has (climate and change within 5 words of each other)",
  "  and source is [Nature](S137773608)",
  "  and published in 2020",
  sep = "\n"
)

q_doi <- paste(
  "get works where DOI is (",
  '    "https://doi.org/10.1016/1043-4542(95)90148-5"',
  "    or https://doi.org/10.1017/cbo9780511494659.021",
  "    or https://doi.org/10.1017/cbo9780511720871.010",
  ")",
  sep = "\n"
)

# no character is lost or added, apart from whitespace and case
same_chars <- function(a, b) {
  f <- function(x) toupper(gsub("\\s+", "", paste(x, collapse = "")))
  expect_identical(f(a), f(b))
}

test_that("eco_oql_format() lays out the flat form", {
  out <- fmt(q_flat)
  expect_identical(
    out,
    c(
      "get works from 2019-2027",
      "where title-abstract-keywords has (",
      "      value*",
      "  OR  (behaviour OR behavior)",
      '  OR  "a or b"',
      ")",
      "AND type is (article OR review)"
    )
  )
  same_chars(out, q_flat)
  # one string with line breaks, notes and empty lines
  expect_identical(
    fmt(paste(
      c("# note", q_flat[1], "", q_flat[-1]),
      collapse = "\n"
    )),
    out
  )
})

test_that("eco_oql_format() reads OQL as OpenAlex returns it", {
  out <- fmt(q_oa)
  expect_identical(
    out,
    c(
      "get works",
      "where full text has (climate and change within 5 words of each other)",
      "AND source is [Nature](S137773608)",
      "AND published in 2020"
    )
  )
  same_chars(out, q_oa)
  expect_identical(
    fmt("works where title has (coral)"),
    c("works", "where title has (coral)")
  )
})

test_that("multi-line lists are joined; long is-lists are broken", {
  out <- fmt(q_doi)
  expect_identical(
    out,
    c(
      "get works",
      "where DOI is (",
      '      "https://doi.org/10.1016/1043-4542(95)90148-5"',
      "  OR  https://doi.org/10.1017/cbo9780511494659.021",
      "  OR  https://doi.org/10.1017/cbo9780511720871.010",
      ")"
    )
  )
  same_chars(out, q_doi)
  expect_identical(
    fmt(q_doi, width = 1000)[2],
    paste0(
      'where DOI is ("https://doi.org/10.1016/1043-4542(95)90148-5"',
      " OR https://doi.org/10.1017/cbo9780511494659.021",
      " OR https://doi.org/10.1017/cbo9780511720871.010)"
    )
  )
})

test_that("other lines are kept and do not fail", {
  expect_identical(
    fmt("title has not (x or y)\nfoo or bar"),
    c("title has not (", "      x", "  OR  y", ")", "foo OR bar")
  )
  expect_identical(fmt(character()), character())
  expect_identical(fmt("# only a note"), character())
})

test_that("the HTML renderer escapes and marks the roles", {
  out <- fmt(q_flat, eco_oql_render_html())
  expect_identical(out[1], '<pre class="oql">')
  expect_identical(out[length(out)], "</pre>")
  expect_match(
    out[2],
    '^<span class="oql-keyword">get works from</span> 2019-2027$'
  )
  expect_match(
    out[3],
    '<span class="oql-field">title-abstract-keywords</span> <span class="oql-verb">has</span>',
    fixed = TRUE
  )
  expect_true(any(grepl("&quot;a or b&quot;", out, fixed = TRUE)))
  expect_match(
    fmt("get works where title has (a<b)", eco_oql_render_html())[3],
    "a&lt;b",
    fixed = TRUE
  )
  expect_match(
    fmt(
      "get works where title has stemmed (a)",
      eco_oql_render_html()
    )[3],
    "stemmed"
  )
})

test_that("the pandoc renderer escapes Markdown and indents with U+00A0", {
  out <- fmt(
    "get works where title has (MPA* or [x](1))",
    eco_oql_render_pandoc()
  )
  expect_identical(out[1], '::: {custom-style="OQL"}')
  expect_identical(out[length(out)], ":::")
  expect_true(all(startsWith(out[2:(length(out) - 1)], "| ")))
  expect_identical(out[4], "| \u00a0\u00a0\u00a0\u00a0\u00a0\u00a0MPA\\*")
  expect_match(out[5], '[OR]{custom-style="OQL operator"}', fixed = TRUE)
  expect_match(out[5], "\\[x\\](1)", fixed = TRUE)
})

test_that("eco_oql_docx_styles() holds the paragraph and character styles", {
  x <- eco_oql_docx_styles(size_pt = 10, config = NULL)
  expect_match(x, 'w:styleId="OQL"', fixed = TRUE)
  expect_match(x, '<w:sz w:val="20"/>', fixed = TRUE)
  for (r in c("keyword", "operator", "field", "verb", "modifier")) {
    expect_match(
      x,
      sprintf('w:styleId="OQL%s"><w:name w:val="OQL %s"/>', r, r),
      fixed = TRUE
    )
  }
  expect_true(startsWith(x, "<w:style"))
})

test_that("formatted OQL translates to the same OQO (live, free /query)", {
  skip_on_cran()
  skip_if_not_installed("httr2")
  skip_if_offline("api.openalex.org")
  tr <- function(oql) {
    httr2::request("https://api.openalex.org/query") |>
      httr2::req_body_json(list(oql = paste(oql, collapse = "\n"))) |>
      httr2::req_perform() |>
      httr2::resp_body_json()
  }
  for (q in list(q_flat, q_oa, q_doi)) {
    a <- tr(q)
    b <- tr(fmt(q))
    expect_true(isTRUE(a$validation$valid))
    expect_identical(b$oqo, a$oqo)
  }
})

test_that("a missing settings file is written with the defaults", {
  withr::local_dir(withr::local_tempdir())
  expect_message(
    out <- eco_oql_format(q_flat, indent_first = 3),
    "Wrote the default OQL format settings"
  )
  expect_identical(out[3], "   value*")
  cfg <- jsonlite::read_json("oql_format.json", simplifyVector = TRUE)
  expect_identical(cfg$indent_first, 6L)
  expect_identical(cfg$word$font, "Courier New")
  expect_setequal(names(cfg), names(eco_oql_config(NULL)))
  # second call: no message, file unchanged
  before <- readLines("oql_format.json")
  expect_no_message(eco_oql_format(q_flat))
  expect_identical(readLines("oql_format.json"), before)
})

test_that("arguments win over the file, the file over the defaults", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    '{"indent_first": 4, "indent_or": 1, "word": {"colours": {"verb": "FF0000"}}}',
    "oql_format.json"
  )
  out <- eco_oql_format(q_flat)
  expect_identical(out[3:4], c("    value*", " OR (behaviour OR behavior)"))
  out <- eco_oql_format(q_flat, indent_first = 2)
  expect_identical(out[3], "  value*")
  expect_identical(
    eco_oql_format(q_flat, break_is_lists = "always")[7:9],
    c("AND type is (", "    article", " OR review")
  )
  x <- eco_oql_docx_styles()
  expect_match(
    x,
    'OQLverb"><w:name w:val="OQL verb"/><w:rPr><w:b/><w:color w:val="FF0000"/>',
    fixed = TRUE
  )
  expect_match(x, 'w:val="1F4E79"', fixed = TRUE) # default keyword colour kept
  expect_match(
    eco_oql_docx_styles(colours = c(verb = "00FF00")),
    'w:val="00FF00"',
    fixed = TRUE
  )
  cfg <- eco_oql_config(width = 100)
  expect_identical(cfg$width, 100)
  expect_identical(cfg$indent_or, 1L)
})

test_that("unknown settings warn, invalid ones stop", {
  withr::local_dir(withr::local_tempdir())
  writeLines(
    '{"width": 60, "colour": 1, "word": {"size": 3}}',
    "oql_format.json"
  )
  expect_warning(
    expect_warning(cfg <- eco_oql_config(), "`colour`"),
    "`word.size`"
  )
  expect_identical(cfg$width, 60L)
  expect_error(eco_oql_config(NULL, width = -1), "`width`.*whole number")
  expect_error(eco_oql_config(NULL, break_is_lists = "x"), "break_is_lists")
  expect_error(
    eco_oql_config(NULL, word = list(shading = "#FFFFFF")),
    "word.shading"
  )
  expect_error(
    eco_oql_config(NULL, word = list(colours = list(field = "red"))),
    "word.colours.field"
  )
  writeLines('{"width": ', "oql_format.json")
  expect_error(eco_oql_config(), "Could not read the OQL format settings")
  writeLines("[1, 2]", "oql_format.json")
  expect_error(eco_oql_config(), "must be named")
})

test_that("config = NULL reads and writes nothing", {
  withr::local_dir(withr::local_tempdir())
  expect_no_message(fmt(q_flat))
  expect_false(file.exists("oql_format.json"))
})
