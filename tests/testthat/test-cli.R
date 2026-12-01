cli_cat <- function() {
  f <- tempfile(fileext = ".xml")
  writeLines(c("<queries><queryGroup name='g'>",
               "<supplyDemandQuery title='elec gen by tech'><axis1 name='technology'>technology</axis1>",
               "<axis2 name='Year'>physical-output[@vintage]</axis2>",
               "<xPath>*[@type='sector']/*[@type='technology']/output/physical-output/node()</xPath></supplyDemandQuery>",
               "<supplyDemandQuery title='elec gen by fuel'><axis1 name='input'>input</axis1>",
               "<axis2 name='Year'>physical-output[@vintage]</axis2>",
               "<xPath>*[@type='sector']//input/node()</xPath></supplyDemandQuery>",
               "</queryGroup></queries>"), f)
  f
}

run_cli <- function(...) {
  out <- utils::capture.output(res <- gpq_cli(c(...), quit = FALSE))
  expect_length(out, 1L)                                    # stdout holds exactly one JSON object
  js <- jsonlite::fromJSON(out)
  expect_identical(js$exit, res$exit)
  res
}

test_that("the command line returns one JSON summary and the planned exit codes", {
  f <- cli_cat()
  expect_identical(run_cli("search", "--text", "elec gen", "--catalogue", f)$exit, 0L)
  expect_identical(run_cli("show", "--pos", "2", "--catalogue", f)$title, "elec gen by fuel")
  expect_identical(run_cli("show", "--pos", "9", "--catalogue", f)$exit, 3L)            # not found
  expect_identical(run_cli("show", "--query", "nope", "--catalogue", f)$exit, 3L)
  expect_identical(run_cli("show", "--pos", "1", "--expect-title", "x", "--catalogue", f)$exit, 3L)
  expect_identical(run_cli("frobnicate")$exit, 2L)                                         # usage
  expect_identical(run_cli("search", "--catalogue", f)$exit, 2L)
})

test_that("results folders under Temp, in stores or in GCAM output folders are refused", {
  expect_error(.cli_out_dir(file.path(tempdir(), "results")), class = "gpq_cli_error")
  # GPQ_TEST_STORE: a v1 store, normally inside a GCAM output folder (see test-store.R)
  store <- Sys.getenv("GPQ_TEST_STORE", file.path(tempdir(), "no_store_pqt"))
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  expect_error(.cli_out_dir(file.path(store, "results")), "store|GCAM output")
  expect_false(dir.exists(file.path(store, "results")))                 # refused before anything is created
  output <- dirname(store)
  skip_if_not(tolower(basename(output)) == "output" && dir.exists(file.path(dirname(output), "exe")),
              "GPQ_TEST_STORE is not inside a GCAM output folder")
  expect_error(.cli_out_dir(file.path(output, "results")), "GCAM output")
  expect_false(dir.exists(file.path(output, "results")))
})

test_that("convert, export-basex and gcamreport check their flags before doing anything", {
  expect_true(all(c("convert", "export-basex", "gcamreport") %in% names(run_cli("help")$commands)))
  expect_identical(run_cli("convert")$exit, 2L)                                          # needs --db
  expect_identical(run_cli("convert", "--db", tempdir())$exit, 3L)                       # not a BaseX database
  expect_identical(run_cli("export-basex", "--db", "x")$exit, 2L)                        # needs --out
  expect_identical(run_cli("gcamreport", "--db", "x", "--out", "y")$exit, 2L)            # needs --gcam-version
  expect_identical(run_cli("gcamreport", "--db", "x", "--out", file.path(tempdir(), "r"), "--gcam-version", "v9.1")$exit,
                   5L)                                                                   # results never under Temp
})

test_that("flag values are validated", {
  f <- cli_cat()
  expect_identical(run_cli("show", "--pos", "1.7", "--catalogue", f)$exit, 2L)
  expect_identical(run_cli("show", "--pos", "--catalogue", f)$exit, 2L)
})
