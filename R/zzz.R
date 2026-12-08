.onLoad <- function(libname, pkgname) {
  eco_register(
    "openalexEcosystemCore",
    skills_source = eco_setting(
      "",
      eco_is_string,
      "Local folder of ecosystem skills (the root repository's skills/) used instead of downloading; \"\" downloads"
    )
  )
}
