# gcamreport bridge, route H.
# Tests that need a GCAM database use the v1 store named by the environment variable GPQ_TEST_STORE (a GCAM 9
# run to 2100 with the core regions) and are skipped when it is not set.
store <- Sys.getenv("GPQ_TEST_STORE", file.path(tempdir(), "no_store_pqt"))

have_bridge <- function() {
  all(vapply(c("callr", "gcamreport", "rgcam", "readr", "dplyr", "stringr", "lubridate"), requireNamespace,
             logical(1), quietly = TRUE))
}

# Every file under `dirs` with its size and modification time.
snapshot <- function(dirs) {
  f <- unlist(lapply(dirs[dir.exists(dirs)], function(d) list.files(d, recursive = TRUE, full.names = TRUE,
                                                                     all.files = TRUE, no.. = TRUE)))
  i <- file.info(f)
  data.frame(file = f, size = i$size, mtime = as.numeric(i$mtime), stringsAsFactors = FALSE)
}

test_that("GCAM_version is required and the bridge's own arguments cannot be given", {
  expect_error(gpq_gcamreport(store, tempfile()), class = "gpq_error_refused")
  expect_error(gpq_gcamreport(store, tempfile(), GCAM_version = NA_character_), class = "gpq_error_refused")
  skip_if_not(have_bridge())
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  expect_error(gpq_gcamreport(store, tempfile(), "v9.1", launch_ui = TRUE), class = "gpq_error_refused")
  expect_error(gpq_gcamreport(store, tempfile(), "v9.1", output_file = "x"), class = "gpq_error_refused")
})

test_that("rgcam and gcamreport offer what route H relies on", {
  skip_if_not(have_bridge())
  uses <- .gcamreport_rgcam_uses()
  expect_true(all(c("localDBConn", "runQuery", "listScenariosInDB", "addSingleQuery") %in% uses))
  db_fns <- .gcamreport_rgcam_db_functions()
  expect_true(all(.gcamreport_known_db_uses %in% db_fns))
  expect_setequal(intersect(uses, db_fns), .gcamreport_known_db_uses)
  expect_identical(names(formals(rgcam::localDBConn)),
                   c("dbPath", "dbFile", "miclasspath", "migabble", "validatedb", "maxMemory"))
})

test_that("the preflight runs in the child, writes only .here and reports the store", {
  skip_if_not(have_bridge())
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  out <- file.path(tempdir(), "gpq-gcamreport-dry")
  unlink(out, recursive = TRUE)
  res <- gpq_gcamreport(store, out, "v9.1", dry_run = TRUE)
  expect_identical(sort(list.files(out, all.files = TRUE, no.. = TRUE)), ".here")
  p <- res$preflight
  runs <- jsonlite::read_json(file.path(store, "collection.json"))$scenarios
  expect_identical(p$scenarios, vapply(runs, function(s) s$name, ""))
  expect_length(p$store_regions, 32L)
  expect_identical(p$final_year, 2100)
  expect_identical(basename(p$project_file), paste0(basename(store), "_gcamreport.dat"))
  expect_false(p$project_exists)
  expect_identical(unname(p$compatibility$versions["rgcam"]), "1.2.0")
  expect_identical(res$files, character())
})

test_that("the preflight refuses runs that cannot succeed", {
  skip_if_not(have_bridge())
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  out <- file.path(tempdir(), "gpq-gcamreport-refuse")
  expect_error(gpq_gcamreport(store, out, "v0.0", dry_run = TRUE), class = "gpq_error_refused")
  expect_error(gpq_gcamreport(store, out, "v9.1", dry_run = TRUE, final_year = 2023), class = "gpq_error_refused")
  expect_error(gpq_gcamreport(store, out, "v9.1", dry_run = TRUE, final_year = 2027), class = "gpq_error_refused")
  expect_error(gpq_gcamreport(store, out, "v9.1", scenarios = "nope", dry_run = TRUE),
               class = "gpq_error_unknown_scenario")
  expect_error(gpq_gcamreport(store, out, "v9.1", dry_run = TRUE, desired_regions = "Atlantis"),
               class = "gpq_error_refused")
})

test_that("a small run writes its project and report only into out_dir", {
  skip_if_not(have_bridge())
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  skip_on_cran()
  out <- file.path(tempdir(), "gpq-gcamreport-small")
  unlink(out, recursive = TRUE)
  watch <- c(store, getwd(), dirname(out), system.file(package = "gcamreport"), system.file(package = "rgcam"))
  before <- snapshot(watch)
  res <- gpq_gcamreport(store, out, "v9.1", desired_variables = "Population", save_output = "CSV")
  after <- snapshot(watch)
  changed <- setdiff(do.call(paste, after), do.call(paste, before))
  changed <- after$file[do.call(paste, after) %in% changed]
  outside <- changed[!startsWith(normalizePath(changed, winslash = "/"), normalizePath(out, winslash = "/"))]
  expect_identical(outside, character())
  files <- list.files(out, all.files = TRUE, no.. = TRUE)
  prefix <- basename(store)
  expect_true(all(c(".here", paste0(prefix, "_gcamreport.dat"),
                    paste0(prefix, "_gcamreport_standardized.csv"),
                    paste0(prefix, "_gcamreport_standardized.RData")) %in% files))
  expect_false(any(grepl("^Rtmp", files)))                   # the child's temporary folder is gone
  rep <- utils::read.csv(file.path(out, paste0(prefix, "_gcamreport_standardized.csv")), check.names = FALSE)
  expect_true("Population" %in% rep$Variable)
  # a re-run reuses the project file
  res2 <- gpq_gcamreport(store, out, "v9.1", desired_variables = "Population", save_output = "CSV", report = FALSE)
  expect_true(res2$preflight$project_exists)
  expect_true(is.na(res2$seconds[["project"]]))
})
