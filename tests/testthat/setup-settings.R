# Tests start from the defaults: settings saved by the user (loaded at
# .onLoad, before testthat redirects eco_config_file()) must not leak in.
old_eco_values <- .eco$values
.eco$values <- list()
withr::defer(.eco$values <- old_eco_values, envir = testthat::teardown_env())
