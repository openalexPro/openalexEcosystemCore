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
  out <- eco_oql_format(q_flat)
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
    eco_oql_format(paste(
      c("# note", q_flat[1], "", q_flat[-1]),
      collapse = "\n"
    )),
    out
  )
})

test_that("eco_oql_format() reads OQL as OpenAlex returns it", {
  out <- eco_oql_format(q_oa)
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
    eco_oql_format("works where title has (coral)"),
    c("works", "where title has (coral)")
  )
})

test_that("multi-line lists are joined; long is-lists are broken", {
  out <- eco_oql_format(q_doi)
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
    eco_oql_format(q_doi, width = 1000)[2],
    paste0(
      'where DOI is ("https://doi.org/10.1016/1043-4542(95)90148-5"',
      " OR https://doi.org/10.1017/cbo9780511494659.021",
      " OR https://doi.org/10.1017/cbo9780511720871.010)"
    )
  )
})

test_that("other lines are kept and do not fail", {
  expect_identical(
    eco_oql_format("title has not (x or y)\nfoo or bar"),
    c("title has not (", "      x", "  OR  y", ")", "foo OR bar")
  )
  expect_identical(eco_oql_format(character()), character())
  expect_identical(eco_oql_format("# only a note"), character())
})

test_that("the HTML renderer escapes and marks the roles", {
  out <- eco_oql_format(q_flat, eco_oql_render_html())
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
    eco_oql_format("get works where title has (a<b)", eco_oql_render_html())[3],
    "a&lt;b",
    fixed = TRUE
  )
  expect_match(
    eco_oql_format(
      "get works where title has stemmed (a)",
      eco_oql_render_html()
    )[3],
    "stemmed"
  )
})

test_that("the pandoc renderer escapes Markdown and indents with U+00A0", {
  out <- eco_oql_format(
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
  x <- eco_oql_docx_styles(size_pt = 10)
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
    b <- tr(eco_oql_format(q))
    expect_true(isTRUE(a$validation$valid))
    expect_identical(b$oqo, a$oqo)
  }
})
