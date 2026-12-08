test_that("eco_con() applies settings, extra SETs and extensions", {
  td <- withr::local_tempdir()
  con <- eco_con(
    memory_limit = "1GB",
    temp_dir = file.path(td, "spill"),
    threads = 1,
    max_temp_directory_size = "2GB",
    partitioned_write_max_open_files = 10,
    skipped = NULL
  )
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  s <- function(k) {
    DBI::dbGetQuery(con, paste0("SELECT current_setting('", k, "') AS v"))$v[[
      1
    ]]
  }
  expect_equal(as.integer(s("threads")), 1L)
  expect_false(as.logical(s("preserve_insertion_order")))
  expect_true(dir.exists(file.path(td, "spill")))
  expect_equal(as.integer(s("partitioned_write_max_open_files")), 10L)
  expect_lt(abs(eco_parse_bytes(s("memory_limit")) - 1e9), 1e8)
  expect_error(eco_con(NULL, NULL, NULL, FALSE, "x"), "named")
  ro <- file.path(td, "x.duckdb")
  c2 <- DBI::dbConnect(eco_duckdb(ro))
  DBI::dbDisconnect(c2, shutdown = TRUE)
  c3 <- eco_con(dbdir = ro, read_only = TRUE, preserve_order = TRUE)
  expect_true(as.logical(
    DBI::dbGetQuery(
      c3,
      "SELECT current_setting('preserve_insertion_order') AS v"
    )$v
  ))
  DBI::dbDisconnect(c3, shutdown = TRUE)
})

test_that("byte helpers parse sizes and find the RAM", {
  expect_equal(
    eco_parse_bytes(c("1 KiB", "2MB", "1.5G", "10", "x", NA)),
    c(1024, 2 * 1024^2, 1.5 * 1024^3, 10, NA, NA)
  )
  ram <- eco_total_ram_bytes()
  expect_true(is.na(ram) || ram > 1e8)
})

test_that("SQL literals quote, map NA to NULL and fix path separators", {
  expect_equal(eco_sql_str(c("it's", NA)), c("'it''s'", "NULL"))
  expect_equal(eco_sql_str(character()), character())
  expect_equal(eco_sql_list(c("a", "b")), "['a', 'b']")
  expect_equal(
    eco_sql_list("C:\\x\\y.parquet", paths = TRUE),
    "['C:/x/y.parquet']"
  )
})

test_that("DOIs are normalised", {
  expect_equal(
    eco_normalize_doi(c(
      "https://doi.org/10.1/ABC",
      "http://dx.doi.org/10.1/abc",
      " DOI: 10.1/Abc ",
      "doi:10.1/abc",
      "10.1/abc",
      "",
      NA
    )),
    c(rep("10.1/abc", 5), NA, NA)
  )
})

test_that("OpenAlex ids are recognised and normalised", {
  x <- c(
    "https://openalex.org/w123",
    "W123",
    "http://www.openalex.org/A1",
    " i5 ",
    "zenodo:1",
    "https://openalex.org/domains/2",
    "wZ12",
    NA
  )
  expect_equal(
    eco_is_oa_id(x),
    c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  )
  expect_equal(eco_oa_id(x), c("W123", "W123", "A1", "I5", NA, NA, NA, NA))
  expect_equal(eco_oa_id(x[1:2], "url"), rep("https://openalex.org/W123", 2))
  expect_equal(
    eco_oa_id(c("openalex:W1", "OpenAlex:w2"), "url"),
    c("https://openalex.org/W1", "https://openalex.org/W2")
  )
  expect_true(eco_is_oa_id("openalex:W1"))
})

test_that("eco_id_key() gives one key for ids in any form", {
  expect_equal(
    eco_id_key(c(
      "https://openalex.org/W123",
      "HTTP://OpenAlex.org/w123",
      "w123",
      "openalex:W123",
      "zenodo:10.5281/zenodo.1",
      "https://openalex.org/domains/2",
      NA
    )),
    c("W123", "W123", "W123", "W123", "ZENODO.1", "2", NA)
  )
})

test_that("eco_id_block() matches openalexPro::id_block()", {
  expect_identical(
    eco_id_block(c(
      "W2741809807",
      "https://openalex.org/W2741809807",
      "https://openalex.org/domains/2",
      "A123456789"
    )),
    c(274180L, 274180L, 0L, 12345L)
  )
})

test_that("names are checked", {
  expect_invisible(eco_check_name("a_b.1-c"))
  for (bad in list(
    "a b",
    "_a",
    "",
    "con",
    "a.",
    c("a", "b"),
    1,
    NA_character_
  )) {
    expect_error(eco_check_name(bad), "L3")
  }
  expect_equal(eco_check_name("a b", strict = FALSE), "a b")
  expect_error(eco_check_name("../x", strict = FALSE), "valid folder name")
})

test_that("eco_real_path() resolves the existing part", {
  td <- withr::local_tempdir()
  expect_equal(
    eco_real_path(file.path(td, "a", "b")),
    paste0(normalizePath(td, winslash = "/"), "/a/b")
  )
})

test_that("eco_copy_partitions() copies, skips, checks and writes the marker", {
  pf <- withr::local_tempdir()
  out <- withr::local_tempdir()
  for (p in c("corpus/query=a", "corpus/query=b", "links/query=a")) {
    dir.create(file.path(pf, p), recursive = TRUE)
    writeLines(p, file.path(pf, p, "f.txt"))
  }
  expect_error(eco_copy_partitions(pf, file.path(pf, "sub")), "inside")
  expect_error(
    eco_copy_partitions(pf, out, "zz", hint = "run x() first."),
    "Not built: zz; run x\\(\\) first."
  )
  expect_error(eco_copy_partitions(pf, out), "Missing")
  seen <- NULL
  r <- eco_copy_partitions(pf, out, skip_missing = TRUE, marker = function(d) {
    seen <<- d
  })
  expect_equal(r, file.path(out, "corpus"))
  expect_equal(seen, file.path(out, "corpus"))
  expect_true(file.exists(file.path(out, "corpus/query=b/f.txt")))
  expect_true(file.exists(file.path(out, "links/query=a/f.txt")))
  expect_false(dir.exists(file.path(out, "links/query=b")))
  writeLines("old", file.path(out, "corpus/query=a/stale.txt"))
  eco_copy_partitions(pf, out, "a")
  expect_false(file.exists(file.path(out, "corpus/query=a/stale.txt")))
})

test_that("eco_replace_file() replaces files and folders", {
  td <- withr::local_tempdir()
  dest <- file.path(td, "d.txt")
  writeLines("old", dest)
  writeLines("new", tmp <- file.path(td, "d.txt.part"))
  eco_replace_file(tmp, dest)
  expect_equal(readLines(dest), "new")
  expect_false(file.exists(tmp))
  dir.create(file.path(td, "dir", "x"), recursive = TRUE)
  dir.create(file.path(td, "dir.tmp"))
  writeLines("1", file.path(td, "dir.tmp", "y"))
  eco_replace_file(file.path(td, "dir.tmp"), file.path(td, "dir"))
  expect_equal(list.files(file.path(td, "dir")), "y")
  expect_error(
    eco_replace_file(file.path(td, "missing"), dest),
    "Could not replace"
  )
})

test_that("eco_write_query_json() writes the record, the writer and the page", {
  d <- file.path(withr::local_tempdir(), "q")
  eco_write_query_json(
    list(n = 1L, x = NULL, a = I("one"), big = 12345678901),
    d,
    html = "<p>x</p>",
    package = "openalexEcosystemCore"
  )
  j <- jsonlite::read_json(file.path(d, "_query.json"))
  expect_equal(
    j$writer,
    paste(
      "openalexEcosystemCore",
      utils::packageVersion("openalexEcosystemCore")
    )
  )
  expect_null(j$x)
  expect_true("x" %in% names(j))
  expect_equal(j$a, list("one"))
  expect_true(any(grepl("12345678901", readLines(file.path(d, "_query.json")))))
  expect_equal(readLines(file.path(d, "_query.html")), "<p>x</p>")
  eco_write_query_json(list(writer = "kept"), d)
  expect_equal(jsonlite::read_json(file.path(d, "_query.json"))$writer, "kept")
})

test_that("eco_html_escape() escapes the four characters", {
  expect_equal(
    eco_html_escape('a & <b> "c"'),
    "a &amp; &lt;b&gt; &quot;c&quot;"
  )
})

test_that("eco_parquet_files() skips _ and . files; standard_link_columns() is K1", {
  td <- withr::local_tempdir()
  for (f in c("a/x.parquet", "_b/y.parquet", "a/.z.parquet", "a/_w.parquet")) {
    dir.create(
      dirname(file.path(td, f)),
      recursive = TRUE,
      showWarnings = FALSE
    )
    file.create(file.path(td, f))
  }
  expect_equal(eco_parquet_files(td), file.path(td, "a/x.parquet"))
  expect_equal(
    names(standard_link_columns()),
    c(
      "origin",
      "target",
      "link_type",
      "relation",
      "origin_in_corpus",
      "target_in_corpus"
    )
  )
})

test_that("eco_request() throttles per realm, retries and counts", {
  skip_if_not_installed("httr2")
  req <- eco_request(
    "https://example.org/api",
    q = "x",
    type = c("a", "b"),
    skip = NULL,
    rate = 1 / 2,
    realm = "test",
    max_tries = 3
  )
  expect_equal(req$url, "https://example.org/api?q=x&type=a&type=b")
  expect_equal(req$policies$retry_max_tries, 3)
  expect_equal(req$policies$throttle_realm, "test")
  expect_null(eco_request("https://example.org")$policies$throttle_realm)
  r <- function(status, headers = list()) {
    httr2::response(status, headers = headers)
  }
  expect_equal(eco_retry_after(r(429, list(`Retry-After` = "7"))), 7)
  reset <- as.numeric(Sys.time()) + 30
  expect_gt(
    eco_retry_after(r(429, list(`x-ratelimit-reset` = as.character(reset)))),
    25
  )
  expect_true(is.na(eco_retry_after(r(503))))
  expect_true(req$policies$retry_is_transient(r(429)))
  expect_false(req$policies$retry_is_transient(r(404)))
  n0 <- eco_requests("test")
  expect_equal(eco_requests("test", 2), n0 + 2)
  expect_equal(eco_requests("other-realm"), 0)
})
