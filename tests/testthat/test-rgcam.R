test_that("path fields keep a trailing empty label (RunMIQuery's skip rule needs it)", {
  expect_identical(.rgcam_split("\001a\001"), c("a", ""))
  expect_identical(.rgcam_split("\001a\001b"), c("a", "b"))
  expect_identical(.rgcam_split(""), character())
})

test_that("rgcam post-processing trims the scenario and adds the run date, as rgcam does", {
  skip_if_not(all(vapply(c("readr", "dplyr", "stringr", "lubridate"), requireNamespace, logical(1), quietly = TRUE)))
  f <- tempfile(fileext = ".csv")
  .rgcam_write_csv(c("Units", "scenario", "region", "Year", "value"),
                   rbind(c("EJ", "Ref,date=2026-23-9T22:39:04+09:00", "USA", "2005", "1.5"),
                         c("EJ", "Ref,date=2026-23-9T22:39:04+09:00", "USA", "2005", "2.5")), f)
  r <- readr::read_csv(f, col_types = readr::cols())
  x <- suppressMessages(.rgcam_post(r, "<q title=\"t\"/>", NULL, NULL, TRUE))
  expect_identical(x$scenario, "Ref")
  expect_identical(x$value, 4)
  expect_s3_class(x$rundate, "POSIXct")
  expect_identical(names(x), c("Units", "scenario", "region", "year", "value", "rundate"))
})
