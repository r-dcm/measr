library(testthat)
library(measr)

on_cran_windows <- .Platform$OS.type == "windows" &&
  !identical(Sys.getenv("NOT_CRAN"), "true")

if (!on_cran_windows) {
  test_check("measr")
}
