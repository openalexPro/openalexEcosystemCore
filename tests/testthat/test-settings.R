local_settings <- function(env = parent.frame()) {
  withr::local_envvar(OPENALEX_ECO_CONFIG_DIR = withr::local_tempdir(.local_envir = env), .local_envir = env)
  old_spec <- .eco$spec
  old_values <- .eco$values
  withr::defer({
    .eco$spec <- old_spec
    .eco$values <- old_values
  }, envir = env)
  eco_register("tpkg",
    verbose = eco_setting(TRUE, eco_is_flag, "Messages"),
    workers = eco_setting(2L, eco_is_count, "Workers"),
    api_key = eco_setting(secret = TRUE, keyring = "API_tpkg")
  )
}

test_that("defaults, set, reset, unset", {
  local_settings()
  expect_true(eco_get("tpkg", "verbose"))
  eco_set("tpkg", verbose = FALSE)
  expect_false(eco_get("tpkg", "verbose"))
  eco_set("tpkg", verbose = NULL)
  expect_true(eco_get("tpkg", "verbose"))
  eco_set("tpkg", workers = 5)
  eco_reset("tpkg")
  expect_identical(eco_get("tpkg", "workers"), 2L)
})

test_that("unknown names and invalid values are refused", {
  local_settings()
  expect_error(eco_get("tpkg", "nope"), "Unknown setting")
  expect_error(eco_set("tpkg", verbose = "yes"), "Invalid value")
  expect_error(eco_get("otherpkg", "verbose"), "No settings registered")
  expect_true(eco_get("tpkg", "verbose"))
})

test_that("changes are autosaved and reloaded on registration", {
  local_settings()
  eco_set("tpkg", workers = 7)
  f <- eco_config_file()
  expect_true(file.exists(f))
  expect_equal(jsonlite::read_json(f)$tpkg$workers, 7)
  .eco$values$tpkg <- NULL
  eco_register("tpkg", workers = eco_setting(2L, eco_is_count))
  expect_equal(eco_get("tpkg", "workers"), 7)
})

test_that("invalid saved values are dropped with a warning", {
  local_settings()
  write_json_atomic(list(tpkg = list(workers = -1, gone = 1)), eco_config_file())
  expect_warning(
    expect_warning(eco_register("tpkg", workers = eco_setting(2L, eco_is_count)), "workers"),
    "gone"
  )
  expect_identical(eco_get("tpkg", "workers"), 2L)
})

test_that("settings of packages not loaded survive a save", {
  local_settings()
  write_json_atomic(list(other = list(x = 1)), eco_config_file())
  eco_set("tpkg", workers = 3)
  v <- jsonlite::read_json(eco_config_file())
  expect_equal(v$other$x, 1)
  expect_equal(v$tpkg$workers, 3)
})

test_that("environment variables are used after set values and are converted", {
  local_settings()
  withr::local_envvar(TPKG_WORKERS = "4", TPKG_VERBOSE = "false")
  expect_identical(eco_get("tpkg", "workers"), 4L)
  expect_false(eco_get("tpkg", "verbose"))
  eco_set("tpkg", workers = 9)
  expect_equal(eco_get("tpkg", "workers"), 9)
  withr::local_envvar(TPKG_VERBOSE = "maybe")
  expect_error(eco_get("tpkg", "verbose"), "not a valid logical")
})

test_that("secrets go to the keyring, never to the settings file", {
  local_settings()
  store <- new.env()
  local_mocked_bindings(
    keyring_set = function(service, value) assign(service, value, envir = store),
    keyring_get = function(service) get0(service, envir = store)
  )
  expect_null(eco_get("tpkg", "api_key"))
  eco_set("tpkg", api_key = "s3cret", workers = 3)
  expect_identical(store$API_tpkg, "s3cret")
  expect_identical(eco_get("tpkg", "api_key"), "s3cret")
  expect_false(any(grepl("s3cret", readLines(eco_config_file()))))
  withr::local_envvar(TPKG_API_KEY = "fromenv")
  expect_identical(eco_get("tpkg", "api_key"), "fromenv")
  l <- eco_list("tpkg")
  expect_identical(l$value[l$name == "api_key"], "<TPKG_API_KEY>")
  expect_error(eco_set("tpkg", api_key = ""), "non-empty")
})

test_that("eco_list shows values and sources", {
  local_settings()
  local_mocked_bindings(keyring_get = function(service) NULL)
  eco_set("tpkg", verbose = FALSE)
  l <- eco_list("tpkg")
  expect_identical(l$source, c("set", "default", "unset"))
  expect_identical(l$value[1:2], c("FALSE", "2"))
})

test_that("eco_save and eco_load round-trip", {
  local_settings()
  eco_set("tpkg", workers = 6)
  f <- withr::local_tempfile(fileext = ".json")
  eco_save(f)
  eco_reset("tpkg")
  expect_identical(eco_get("tpkg", "workers"), 2L)
  eco_load(f)
  expect_equal(eco_get("tpkg", "workers"), 6)
  expect_error(eco_load(tempfile()), "No such file")
})

test_that("under testthat the default settings file is in tempdir()", {
  withr::local_envvar(OPENALEX_ECO_CONFIG_DIR = NA, TESTTHAT = "true")
  expect_true(startsWith(eco_config_file(), tempdir()))
})
