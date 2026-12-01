# Tests that need a GCAM database use the v1 store named by the environment variable GPQ_TEST_STORE (a GCAM 9
# run to 2100 with the core regions) and are skipped when it is not set.
store <- Sys.getenv("GPQ_TEST_STORE", file.path(tempdir(), "no_store_pqt"))

test_that("a v1 store opens, validates and lists its contents", {
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  db <- gpq_open(store)
  expect_s3_class(db, "gpq_db")
  runs <- jsonlite::read_json(file.path(store, "collection.json"))$scenarios
  expect_identical(gpq_scenarios(db)$name, vapply(runs, function(s) s$name, ""))
  expect_true("USA" %in% gpq_regions(db))
  expect_identical(gpq_years(db)[1:6], c(1975L, 1990L, 2005L, 2010L, 2015L, 2021L))
  expect_error(gpq_open(dirname(store)), class = "gpq_error_not_a_database")
  expect_error(.evaluate_docs(db, "nope"), class = "gpq_error_unknown_scenario")
})

test_that("a native query runs in tidy and ModelInterface modes with the same numbers", {
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  db <- gpq_open(store)
  q <- paste0("<demographicsQuery title='population by region'><axis1 name='region'>region</axis1>",
              "<axis2 name='Year'>populationMiniCAM</axis2>",
              "<xPath buildList='true' dataName='total-population' group='false' sumAll='false'>",
              "demographics/populationMiniCAM/total-population/node()</xPath><comments/></demographicsQuery>")
  td <- gpq_query(db, q, regions = c("USA", "China"))
  expect_setequal(unique(td$region), c("USA", "China"))
  mi <- gpq_query(db, q, regions = c("USA", "China"), output = "mi")
  t <- mi[[1]]$table
  expect_identical(t$header[1:2], c("scenario", "region"))   # region is the axis-1 column here
  v <- unname(t$values[t$node == "USA", "2050"])
  expect_identical(v, td[region == "USA" & year == 2050L, value])
  # group="true" makes ModelInterface print its multi-table layout, which is not reproduced: refused
  qg <- sub("group='false'", "group='true'", q, fixed = TRUE)
  expect_error(gpq_query(db, qg, regions = "USA", output = "mi"), class = "gpq_error_unsupported_query")
  # predicates whose XPath value ModelInterface computes differently or rejects are refused
  with_xpath <- function(x) sub("demographics/populationMiniCAM/total-population/node()", x, q, fixed = TRUE)
  # an element with child elements: its string value is its descendants' text
  expect_error(gpq_query(db, with_xpath("demographics[populationMiniCAM = '1']/populationMiniCAM/total-population/node()"),
                         regions = "USA"), class = "gpq_error_unsupported_query")
  # several items for a single-item argument (XPTY0004)
  expect_error(gpq_query(db, with_xpath("demographics[contains(populationMiniCAM/@year, '19')]/populationMiniCAM/total-population/node()"),
                         regions = "USA"), class = "gpq_error_unsupported_query")
  # a path ending in an attribute is fine, and a numeric comparison on years works
  ok <- gpq_query(db, with_xpath("demographics/populationMiniCAM[@year > 2090 and @year = parent::*/populationMiniCAM/@year]/total-population/node()"),
                  regions = "USA")
  expect_identical(sort(unique(ok$year)), c(2095L, 2100L))
})

# ---- removing runs (tiny stores in the temp folder; never a real store) ------------------------------------------

# A v1 store with one tiny run per name: the scenario element and one world element.
tiny_store <- function(runs, dates = rep("2026-1-12T10:00:00+09:00", length(runs))) {
  store <- file.path(normalizePath(tempfile("store"), winslash = "/", mustWork = FALSE), "database_tiny_pqt")
  dir.create(store, recursive = TRUE)
  entries <- list()
  for (k in seq_along(runs)) {
    folder <- sprintf("%s_%04x", runs[k], k)
    dir.create(file.path(store, folder))
    n <- data.frame(parent = c(-1L, 0L), depth = c(0L, 1L), tag = c("scenario", "world"), name = c(runs[k], NA),
                    type = NA_character_, year = NA_integer_, vintage = NA_integer_, unit = NA_character_,
                    other_attrs = c(sprintf("{\"date\": \"%s\"}", dates[k]), NA), attr_order = c("name,date", NA),
                    value = NA_real_, text = NA_character_, region = NA_character_, level3 = NA_character_,
                    level4 = NA_character_, level5 = NA_character_, id = c(0L, 1L), end_id = c(2L, NA),
                    d2_id = -1L, d3_id = -1L, d4_id = -1L, d5_id = -1L)
    arrow::write_parquet(n, file.path(store, folder, "database_tiny.parquet"))
    arrow::write_parquet(n[, .store_lookup_columns], file.path(store, folder, "database_tiny_lookup.parquet"))
    jsonlite::write_json(list(format = "gcam-compact-nodes-v1", status = "ready", name = runs[k],
                              data_path = "database_tiny.parquet", structure_path = "database_tiny_lookup.parquet",
                              row_count = 2L), file.path(store, folder, "dataset.json"), auto_unbox = TRUE)
    entries[[k]] <- list(folder = folder, name = runs[k], display_name = runs[k], date = dates[k],
                         document = paste0(runs[k], "1"), document_id = sprintf("%064d", k))
  }
  jsonlite::write_json(list(format = "gcam-compact-collection-v1", ready = TRUE, name = "database_tiny",
                            selected_document_ids = I(vapply(entries, `[[`, "", "document_id")), scenarios = entries),
                       file.path(store, "collection.json"), auto_unbox = TRUE, pretty = TRUE)
  store
}

files_md5 <- function(dir) {
  f <- list.files(dir, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  stats::setNames(unname(tools::md5sum(f)), substring(f, nchar(dir) + 2L))
}

# Put an item back from the Recycle Bin: move its $R entry to the original place and drop the $I record.
restore_from_bin <- function(bin, original) {
  expect_true(file.rename(bin, original))
  unlink(file.path(dirname(bin), sub("^\\$R", "$I", basename(bin))))
}

recycled_paths <- function(msgs) sub("^.*Recycle Bin \\((.*)\\)\\.\\s*$", "\\1", grep("Recycle Bin \\(", msgs, value = TRUE))

test_that("the store lock excludes a second holder and a stale lock is taken over", {
  store <- tiny_store("A")
  release <- .store_lock(store)
  expect_true(file.exists(paste0(store, ".lock")))
  expect_error(.store_lock(store), class = "gpq_error_conversion_locked")
  release()
  expect_false(file.exists(paste0(store, ".lock")))
  skip_if_not_installed("ps")
  writeLines(as.character(jsonlite::toJSON(list(pid = 999999L, host = Sys.info()[["nodename"]], started_utc = "x"),
                                           auto_unbox = TRUE)), paste0(store, ".lock"))
  release <- .store_lock(store)                              # pid 999999 does not run: taken over
  release()
  expect_false(file.exists(paste0(store, ".lock")))
})

test_that("collection.json keeps its arrays when runs are dropped from it", {
  store <- tiny_store(c("A", "B"))
  .store_drop_runs(store, "B_0002")
  txt <- paste(readLines(file.path(store, "collection.json")), collapse = "\n")
  col <- .store_read_json(file.path(store, "collection.json"))
  expect_identical(vapply(col$scenarios, `[[`, "", "name"), "A")
  expect_identical(col$selected_document_ids, list(sprintf("%064d", 1L)))
  expect_match(txt, "\"selected_document_ids\": \\[")       # still an array with one element
  expect_identical(gpq_scenarios(gpq_open(store))$name, "A")
})

test_that("removing a run sends its folder to the Recycle Bin, recoverable, and updates the store", {
  skip_on_cran()
  skip_on_os(c("mac", "linux", "solaris"))
  store <- tiny_store(c("A", "B", "C"))
  before <- files_md5(file.path(store, "B_0002"))
  msgs <- character()
  db <- withCallingHandlers(gpq_remove_scenario(store, "B"),
                            message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_identical(gpq_scenarios(db)$name, c("A", "C"))
  expect_false(dir.exists(file.path(store, "B_0002")))
  bin <- recycled_paths(msgs)
  expect_length(bin, 1L)
  expect_true(dir.exists(bin))                               # in the Recycle Bin, not deleted
  expect_identical(files_md5(bin), before)                   # with every file intact
  restore_from_bin(bin, file.path(store, "B_0002"))
  expect_identical(files_md5(file.path(store, "B_0002")), before)
  expect_false(file.exists(paste0(store, ".lock")))
  expect_error(gpq_remove_scenario(store, "Z"), class = "gpq_error_unknown_scenario")
})

test_that("removing every run sends the whole store to the Recycle Bin", {
  skip_on_cran()
  skip_on_os(c("mac", "linux", "solaris"))
  store <- tiny_store(c("A", "B"))
  before <- files_md5(store)
  msgs <- character()
  res <- withCallingHandlers(gpq_remove_scenario(store, c("A", "B")),
                             message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_null(res)
  expect_false(dir.exists(store))
  bin <- recycled_paths(msgs)
  expect_identical(files_md5(bin), before)
  restore_from_bin(bin, store)
  expect_identical(gpq_scenarios(gpq_open(store))$name, c("A", "B"))
})

# Stand-ins for the converter's .convert_verify() and .convert_document_id().
fake_conv <- list(verify = function(file) list(sha256 = paste(rep("ab", 32), collapse = ""), bytes = 4242),
                  document_id = function(document, name, date) paste(rep("9", 64), collapse = ""))
fake_rehash <- function() fake_conv$verify("x")

test_that("renaming a run rewrites its name in the data and the JSON, and the old files go to the Recycle Bin", {
  skip_on_cran()
  skip_on_os(c("mac", "linux", "solaris"))
  skip_if_not_installed("duckdb")
  local_mocked_bindings(.store_rehash_fun = function() fake_conv)
  store <- tiny_store(c("A", "B"))
  ds_file <- file.path(store, "B_0002", "dataset.json")
  ds <- .store_read_json(ds_file); ds$source_sha256 <- "old"; ds$source_bytes <- 1
  .store_write_json(ds, ds_file)
  msgs <- character()
  db <- withCallingHandlers(gpq_rename_scenario(store, "B", "B renamed"),
                            message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") })
  expect_identical(gpq_scenarios(db)$name, c("A", "B renamed"))
  n <- arrow::read_parquet(file.path(store, "B_0002", "database_tiny.parquet"))
  l <- arrow::read_parquet(file.path(store, "B_0002", "database_tiny_lookup.parquet"))
  expect_identical(n$name, c("B renamed", NA))                # the scenario element; the world row is untouched
  expect_identical(l$name, c("B renamed", NA))
  expect_identical(n$other_attrs[1], "{\"date\": \"2026-1-12T10:00:00+09:00\"}")
  ds <- .store_read_json(ds_file)
  expect_identical(c(ds$name, ds$original_scenario_name, ds$source_sha256), c("B renamed", "B", fake_rehash()$sha256))
  expect_identical(ds$source_bytes, 4242L)
  col <- .store_read_json(file.path(store, "collection.json"))
  expect_identical(c(col$scenarios[[2]]$name, col$scenarios[[2]]$display_name, col$scenarios[[2]]$folder),
                   c("B renamed", "B renamed", "B_0002"))
  new_id <- fake_conv$document_id("B1", "B renamed", "x")
  expect_identical(col$scenarios[[2]]$document_id, new_id)
  expect_identical(unlist(col$selected_document_ids), c(sprintf("%064d", 1L), new_id))
  expect_identical(sort(list.files(file.path(store, "B_0002"))),
                   c("database_tiny.parquet", "database_tiny_lookup.parquet", "dataset.json"))
  bins <- recycled_paths(msgs)
  expect_length(bins, 2L)
  expect_true(all(file.exists(bins)))                        # the previous files, recoverable
  expect_identical(arrow::read_parquet(bins[1])$name, c("B", NA))
  for (b in bins) unlink(c(b, file.path(dirname(b), sub("^\\$R", "$I", basename(b)))))   # test files only
  expect_false(file.exists(paste0(store, ".lock")))
  # the same name again changes nothing; an empty name is refused
  expect_identical(gpq_scenarios(gpq_rename_scenario(store, "B renamed", "B renamed"))$name, c("A", "B renamed"))
  expect_error(gpq_rename_scenario(store, "A", " "), "empty")
})

test_that("renaming a run whose files are open elsewhere is refused and nothing changes", {
  skip_on_cran()
  skip_on_os(c("mac", "linux", "solaris"))
  skip_if_not_installed("duckdb")
  local_mocked_bindings(.store_rehash_fun = function() fake_conv)
  store <- tiny_store(c("A", "B"))
  holder <- callr::r_bg(function(f) { con <- file(f, "rb"); Sys.sleep(30); close(con) },
                        list(f = file.path(store, "B_0002", "database_tiny_lookup.parquet")))
  on.exit(holder$kill(), add = TRUE)
  Sys.sleep(2)
  expect_error(gpq_rename_scenario(store, "B", "C"), class = "gpq_error_db_in_use")
  expect_identical(arrow::read_parquet(file.path(store, "B_0002", "database_tiny.parquet"))$name, c("B", NA))
  expect_identical(sort(list.files(file.path(store, "B_0002"))),
                   c("database_tiny.parquet", "database_tiny_lookup.parquet", "dataset.json"))
  expect_identical(gpq_scenarios(gpq_open(store))$name, c("A", "B"))
})

test_that("a run whose files are open elsewhere is refused and nothing changes", {
  skip_on_cran()
  skip_on_os(c("mac", "linux", "solaris"))
  store <- tiny_store(c("A", "B"))
  # hold a file of run B open without delete sharing, as another program would
  holder <- callr::r_bg(function(f) { con <- file(f, "rb"); Sys.sleep(30); close(con) },
                        list(f = file.path(store, "B_0002", "database_tiny.parquet")))
  on.exit(holder$kill(), add = TRUE)
  Sys.sleep(2)
  expect_error(gpq_remove_scenario(store, "B"), class = "gpq_error_db_in_use")
  expect_true(dir.exists(file.path(store, "B_0002")))
  expect_identical(gpq_scenarios(gpq_open(store))$name, c("A", "B"))
  expect_false(file.exists(paste0(store, ".lock")))
})
