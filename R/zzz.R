# R/zzz.R
utils::globalVariables(c("Term", "Test"))

.onAttach <- function(libname, pkgname) {
  packageStartupMessage(
    "statAPA ", utils::packageVersion("statAPA"),
    " - APA 7e tables, plots, and multilevel reports.\n",
    "  Use set_apa_style() to configure global output options."
  )
}
