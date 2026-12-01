# The converter in both directions. A small GCAM-shaped document is described here in R; its v1 rows and its
# serialization are derived independently in this file (from the gcam-compact-nodes-v1 rules in docs/FORMAT.md) and
# must match what the C++ reader and writer produce, through a full round trip Parquet -> BaseX -> Parquet -> BaseX.

.convert_spec_node <- function(tag, attrs = character(), text = NULL, kids = list(), value = NULL, keep = FALSE) {
  list(tag = tag, attrs = attrs, text = text, kids = kids, value = value, keep = keep)
}

# A leaf text with the expected value column, and whether the text column keeps the text.
.convert_spec_leaf <- function(tag, text, value, keep, attrs = character()) {
  .convert_spec_node(tag, attrs, text = text, value = value, keep = keep)
}

.convert_spec_doc <- function(name = "Fix_1", date = "2026-1-12T10:00:00+09:00") {
  n <- .convert_spec_node
  l <- .convert_spec_leaf
  n("scenario", c(name = name, date = date), kids = list(
    l("model-version", "ver_9.1_test", NA_real_, TRUE),
    n("modeltime", kids = list(l("model-year", "1975", 1975, TRUE), l("model-year", "2005", 2005, TRUE))),
    n("world", kids = list(
      n("Marketplace", kids = list(
        n("market", c(name = "USAoil", year = "2005"), kids = list(
          l("price", "1.5", 1.5, FALSE), l("demand", "1e-05", 1e-05, FALSE), l("supply", "0.0001", 1e-04, FALSE))),
        n("market", c(year = "1975", name = "USALabor_Ag"), kids = list(l("MarketGoodOrFuel", "Labor_Ag", NA, TRUE))))),
      n("region", c(name = "USA", type = "region"), kids = list(
        n("supplysector", c(name = "elec", type = "sector"), kids = list(
          n("keyword", c("primary-renewable" = "solar")),
          n("subsector", c(name = "sol\"ar & <x>", type = "subsector", depth = "1", year = "2005.0"), kids = list(
            n("technology", c(name = "pv", year = "2005", vintage = "0007"), kids = list(
              l("output", "0.30000000000000004", 0.1 + 0.2, FALSE, c(unit = "EJ")),
              l("output", "  2.5 ", 2.5, TRUE, c(unit = "")),
              l("output", "-nan(ind)", NA_real_, TRUE),
              l("output", "nan", NaN, FALSE),
              l("output", "inf", Inf, FALSE),
              l("output", "1_000", 1000, TRUE),
              l("output", "-0", -0, TRUE),
              l("output", "1e+16", 1e16, FALSE),
              l("output", "12345678901234567890", 12345678901234567168, TRUE),
              l("output", "a > b\r", NA_real_, TRUE))),
            n("LandLeaf", c(crop = "Corn", "land-region" = "X\tY\nZ", name = "a\u00e9b")))),
          l("emissions", "100", 100, TRUE, c(unit = "Tg", year = "-5")))))),
      n("region", c(name = "China", type = "region"), kids = list(
        n("supplysector", c(name = "elec", type = "sector"), text = "mixed", keep = TRUE, kids = list(
          n("technology", c(name = "coal", year = "32767", vintage = "-32768"), kids = list(
            l("output", "12", 12, TRUE))))))),
      n("region", c(type = "region"), kids = list(
        n("demographics", kids = list(n("populationMiniCAM", c(year = "2050"), kids = list(
          l("total-population", "100.0", 100, FALSE))))))),
      n("climate-model", kids = list(
        l("CO2-concentration", "400.5", 400.5, FALSE, c(year = "2100")),
        n("empty"),
        n("blank", c(name = "", type = "x"))))))))
}

.convert_spec_json <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  x <- gsub("\t", "\\t", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  paste0("\"", x, "\"")
}

# The v1 rows of a document, in id order.
.convert_spec_rows <- function(doc) {
  rows <- list()
  next_id <- 0L
  canon <- function(v) grepl("^-?(0|[1-9][0-9]*)$", v) && v != "-0" && as.numeric(v) >= -32768 && as.numeric(v) <= 32767
  walk <- function(nd, depth, parent, ids, names, tags) {
    me <- next_id
    next_id <<- next_id + 1L
    a <- nd$attrs
    k <- names(a)
    other <- a[!k %in% c("name", "type", "unit", "year", "vintage")]
    yr <- NA_integer_
    vt <- NA_integer_
    if ("year" %in% k) { if (canon(a[["year"]])) yr <- as.integer(a[["year"]]) else other <- c(other, year = a[["year"]]) }
    if ("vintage" %in% k) {
      if (canon(a[["vintage"]])) vt <- as.integer(a[["vintage"]]) else other <- c(other, vintage = a[["vintage"]])
    }
    nm <- if ("name" %in% k) a[["name"]] else NA_character_
    ids[depth + 1L] <- me
    names[depth + 1L] <- nm
    tags[depth + 1L] <- nd$tag
    row <- list(
      parent = parent, depth = depth, tag = nd$tag, name = nm,
      type = if ("type" %in% k) a[["type"]] else NA_character_, year = yr, vintage = vt,
      unit = if ("unit" %in% k) a[["unit"]] else NA_character_,
      other_attrs = if (length(other)) paste0("{", paste0(.convert_spec_json(names(other)), ": ",
                                                          .convert_spec_json(unname(other)), collapse = ", "), "}")
                    else NA_character_,
      attr_order = if (length(a)) paste(k, collapse = ",") else NA_character_,
      value = if (is.null(nd$value)) NA_real_ else nd$value,
      text = if (!is.null(nd$text) && nd$keep) nd$text else NA_character_,
      region = if (depth >= 2L && tags[3L] == "region") names[3L] else NA_character_,
      level3 = if (depth >= 3L) names[4L] else NA_character_,
      level4 = if (depth >= 4L) names[5L] else NA_character_,
      level5 = if (depth >= 5L) names[6L] else NA_character_,
      id = me, end_id = NA_integer_,
      d2_id = if (depth > 2L) ids[3L] else -1L, d3_id = if (depth > 3L) ids[4L] else -1L,
      d4_id = if (depth > 4L) ids[5L] else -1L, d5_id = if (depth > 5L) ids[6L] else -1L)
    pos <- length(rows) + 1L
    rows[[pos]] <<- row
    for (kd in nd$kids) walk(kd, depth + 1L, me, ids, names, tags)
    if (length(nd$kids)) rows[[pos]]$end_id <<- next_id
  }
  walk(doc, 0L, -1L, integer(), character(), character())
  df <- data.table::rbindlist(rows)
  data.table::setDF(df)
  df
}

.convert_spec_esc <- function(x, attr = FALSE) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\r", "&#xD;", x, fixed = TRUE)
  if (attr) {
    x <- gsub("\"", "&quot;", x, fixed = TRUE)
    x <- gsub("\t", "&#x9;", x, fixed = TRUE)
    x <- gsub("\n", "&#xA;", x, fixed = TRUE)
  }
  x
}

# BaseX's "indent no" serialization of the document.
.convert_spec_xml <- function(nd) {
  a <- if (length(nd$attrs)) paste0(" ", names(nd$attrs), "=\"", .convert_spec_esc(nd$attrs, TRUE), "\"", collapse = "") else ""
  inner <- paste0(if (is.null(nd$text)) "" else .convert_spec_esc(nd$text),
                  paste(vapply(nd$kids, .convert_spec_xml, ""), collapse = ""))
  if (!nzchar(inner)) paste0("<", nd$tag, a, "/>") else paste0("<", nd$tag, a, ">", inner, "</", nd$tag, ">")
}

# Write a v1 store holding the given documents (as the converter writes it, without footer metadata).
.convert_spec_store <- function(dir, docs, db_name = "database_fix") {
  store <- file.path(dir, paste0(db_name, "_pqt"))
  dir.create(store, recursive = TRUE)
  scen <- list()
  for (i in seq_along(docs)) {
    d <- docs[[i]]
    rows <- .convert_spec_rows(d)
    folder <- sprintf("scen_%04x", i)
    dir.create(file.path(store, folder))
    o <- order(rows$tag, rows$region, rows$id, method = "radix", na.last = TRUE)
    tb <- arrow::arrow_table(rows[o, .store_node_columns])$cast(.convert_fields(.store_node_columns))
    arrow::write_parquet(tb, file.path(store, folder, paste0(db_name, ".parquet")))
    lk <- rows[!is.na(rows$end_id), .store_lookup_columns]
    arrow::write_parquet(arrow::arrow_table(lk)$cast(.convert_fields(.store_lookup_columns)),
                         file.path(store, folder, paste0(db_name, "_lookup.parquet")))
    sha <- .basex_read_sha256(enc2utf8(.convert_spec_xml(d)))
    jsonlite::write_json(list(format = "gcam-compact-nodes-v1", status = "ready", ready = TRUE,
                              name = d$attrs[["name"]], data_path = paste0(db_name, ".parquet"),
                              structure_path = paste0(db_name, "_lookup.parquet"), row_count = nrow(rows),
                              source_sha256 = sha),
                         file.path(store, folder, "dataset.json"), auto_unbox = TRUE)
    scen[[i]] <- list(folder = folder, name = d$attrs[["name"]], date = d$attrs[["date"]],
                      document = paste0(d$attrs[["name"]], "1201000000"), document_id = sha)
  }
  jsonlite::write_json(list(format = "gcam-compact-collection-v1", ready = TRUE, name = db_name, scenarios = scen),
                       file.path(store, "collection.json"), auto_unbox = TRUE)
  store
}

.convert_spec_read <- function(file) {
  x <- as.data.frame(arrow::read_parquet(file))
  x[, .store_node_columns]
}

test_that("Python's float text rules: float() and repr()", {
  x <- c("1975", "1975.0", "0.1", " 1e-05\n", "1_0", "1__0", "_1", "-nan(ind)", "nan", "-0", "1e400", "-1e400",
         "1e-400", "2.5E+3", "0.0001", "0.00001", "1e16", "9999999999999998", "123456789012345678", ".5", "5.",
         ".", "e5", "1e", "+inf", "-Infinity", "0x10", "1.5e+", "5e-324", "1.7976931348623157e308")
  r <- .basex_read_pyfloat(x)
  expect_identical(r$repr, c("1975.0", "1975.0", "0.1", "1e-05", "10.0", NA, NA, NA, "nan", "-0.0", "inf", "-inf",
                             "0.0", "2500.0", "0.0001", "1e-05", "1e+16", "9999999999999998.0",
                             "1.2345678901234568e+17", "0.5", "5.0", NA, NA, NA, "inf", "-inf", NA, NA, "5e-324",
                             "1.7976931348623157e+308"))
  expect_identical(r$value[c(1, 3, 5, 10, 14)], c(1975, 0.1, 10, 0, 2500))
  expect_identical(1 / r$value[10], -Inf)
  expect_true(is.nan(r$value[9]))
})

test_that("store names and document ids follow the converter's rules", {
  # expected values from Python: sha256(document)[:8], and sha256 of json.dumps([document, name, date])
  expect_identical(.convert_folder_name("Reference", "Reference1234567"), "Reference_2295d6ef")
  expect_identical(.convert_document_id("Reference1234567", "Reference", "2026-1-12T10:00:00+09:00"),
                   "6d42f3b7c80b23e8effec0c0ec6f07524a9f8692642acffa933aff5a82a8e4e4")
  expect_identical(substr(.convert_folder_name(" a/b:c. ", "d"), 1L, 6L), "a_b_c_")
  expect_identical(.basex_read_sha256("abc"), "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad")
})

test_that("a store round-trips through BaseX and back, with the same rows and serialization hash", {
  skip_on_cran()
  dir <- tempfile("gpq_conv_")
  dir.create(dir)
  docs <- list(.convert_spec_doc("Fix_1"), .convert_spec_doc("Fix 2/b", "2026-2-12T11:00:00+09:00"))
  store <- .convert_spec_store(dir, docs)
  want_sha <- vapply(docs, function(d) .basex_read_sha256(enc2utf8(.convert_spec_xml(d))), "")
  want_rows <- lapply(docs, .convert_spec_rows)
  # Parquet -> serialization, from the fixture's own node file
  db0 <- gpq_open(store, convert = "never")
  v <- .convert_verify(db0$scenarios$data_file[1])
  expect_identical(v$sha256, want_sha[1])
  expect_identical(v$rows, as.numeric(nrow(want_rows[[1]])))
  # Parquet -> BaseX
  bx <- file.path(dir, "bx", "database_fix")
  dir.create(dirname(bx))
  w <- suppressMessages(gpq_to_basex(store, bx))
  expect_identical(w$sha256, want_sha)
  expect_identical(names(w), c("scenario", "document", "rows", "bytes", "sha256", "verified", "read_seconds",
                               "write_seconds", "check_seconds", "seconds", "path"))
  expect_true(all(w$verified))
  expect_identical(w$path, rep(normalizePath(bx, winslash = "/"), 2))
  expect_setequal(list.files(bx), c("atv.basex", "inf.basex", "tbl.basex", "tbli.basex", "txt.basex", "txtl.basex",
                                    "txtr.basex"))
  expect_false(file.exists(paste0(bx, ".partial")))
  info <- .basex_read_info(bx)
  expect_identical(unname(info$meta[c("STORAGE", "NDOCS", "UPTODATE")]), c("9.0.1", "2", "0"))
  d <- .basex_read_docs(bx)
  expect_identical(d$root, c("scenario", "scenario"))
  expect_identical(d$name, c("Fix_1", "Fix 2/b"))
  expect_identical(d$document, c("Fix_11201000000", "Fix 2/b1201000000"))
  # a second export into an existing folder is refused
  expect_error(suppressMessages(gpq_to_basex(store, bx)), class = "gpq_error")
  # BaseX -> Parquet, with its progress messages
  steps <- list()
  db <- withCallingHandlers(gpq_convert(bx), gpq_message_progress = function(m) {
    steps[[length(steps) + 1L]] <<- m
    invokeRestart("muffleMessage")
  })
  expect_identical(unique(vapply(steps, `[[`, "", "step")), c("read", "write", "check", "done"))
  shares <- vapply(steps, `[[`, 0, "share")
  expect_false(is.unsorted(shares))
  expect_identical(shares[length(shares)], 1)
  expect_identical(unique(vapply(steps, `[[`, "", "scenario")), c("Fix_1", "Fix 2/b", NA))
  conv <- attr(db, "conversion")
  expect_identical(conv$scenario, c("Fix_1", "Fix 2/b"))
  expect_identical(conv$document, c("Fix_11201000000", "Fix 2/b1201000000"))
  expect_true(all(conv$verified))
  expect_identical(conv$path, normalizePath(db$scenarios$folder, winslash = "/"))
  expect_identical(conv$rows, as.numeric(vapply(want_rows, nrow, 0L)))
  expect_identical(db$path, normalizePath(paste0(bx, "_pqt"), winslash = "/"))
  expect_false(file.exists(paste0(bx, "_pqt.partial")))
  expect_false(file.exists(paste0(bx, "_pqt.lock")))
  expect_identical(gpq_scenarios(db)$name, c("Fix_1", "Fix 2/b"))
  expect_identical(attr(db, "conversion")$sha256, want_sha)
  for (i in 1:2) {
    got <- .convert_spec_read(db$scenarios$data_file[i])
    want <- want_rows[[i]]
    o <- order(want$tag, want$region, want$id, method = "radix", na.last = TRUE)
    want <- want[o, .store_node_columns]
    rownames(want) <- NULL
    for (col in .store_node_columns) expect_identical(got[[col]], want[[col]], label = paste("column", col))
    neg0 <- got$value[got$text %in% "-0"]
    expect_identical(1 / neg0, -Inf)
    lk <- as.data.frame(arrow::read_parquet(db$scenarios$lookup_file[i]))
    expect_identical(names(lk), .store_lookup_columns)
    expect_identical(lk$id, want_rows[[i]]$id[!is.na(want_rows[[i]]$end_id)])
    ds <- jsonlite::fromJSON(file.path(db$scenarios$folder[i], "dataset.json"))
    expect_identical(ds$source_sha256, want_sha[i])
    expect_identical(ds$row_count, nrow(want_rows[[i]]))
    expect_identical(ds$regions, c("China", "USA"))
    expect_identical(ds$years, c(-5L, 1975L, 2005L, 2050L, 2100L, 32767L))
    expect_identical(ds$model_version, "ver_9.1_test")
    kv <- arrow::ParquetFileReader$create(db$scenarios$data_file[i])$GetSchema()$metadata
    expect_identical(kv[["gcam_compact.sha256"]], want_sha[i])
    expect_identical(kv[["gcam_compact.format"]], "gcam-compact-nodes-v1")
    expect_identical(kv[["gcam_compact.elements"]], as.character(nrow(want_rows[[i]])))
  }
  col <- jsonlite::fromJSON(file.path(db$path, "collection.json"))
  expect_identical(col$scenarios$folder[2], .convert_folder_name("Fix 2/b", "Fix 2/b1201000000"))
  expect_identical(col$scenarios$document_id[1],
                   .convert_document_id("Fix_11201000000", "Fix_1", "2026-1-12T10:00:00+09:00"))
  # the converted store writes the same BaseX files again (TIME and FNAME come from its footers)
  bx2 <- file.path(dir, "bx2", "database_fix")
  dir.create(dirname(bx2))
  suppressMessages(gpq_to_basex(db, bx2))
  for (f in list.files(bx)) {
    expect_identical(.basex_read_sha256_file(file.path(bx2, f)), .basex_read_sha256_file(file.path(bx, f)),
                     label = paste("file", f))
  }
  # the existing store is never overwritten
  expect_error(suppressMessages(gpq_convert(bx)), class = "gpq_error")
  # scenarios: a subset, and an unknown name
  dir.create(file.path(dir, "sub"))
  sub <- suppressMessages(gpq_convert(bx, store_dir = file.path(dir, "sub"), scenarios = "Fix 2/b"))
  expect_identical(gpq_scenarios(sub)$name, "Fix 2/b")
  dir.create(file.path(dir, "sub2"))
  expect_error(suppressMessages(gpq_convert(bx, store_dir = file.path(dir, "sub2"), scenarios = "nope")),
               class = "gpq_error_unknown_scenario")
})

test_that("gpq_open() converts a BaseX folder only when asked, and warns when the database changed", {
  skip_on_cran()
  dir <- tempfile("gpq_conv_")
  dir.create(dir)
  store <- .convert_spec_store(dir, list(.convert_spec_doc("Fix_1")))
  bx <- file.path(dir, "out", "database_fix")
  dir.create(dirname(bx))
  suppressMessages(gpq_to_basex(store, bx))
  expect_error(gpq_open(bx, convert = "never"), class = "gpq_error_not_converted")
  expect_error(gpq_open(bx, convert = "ask"), class = "gpq_error_not_converted")   # not interactive here
  db <- suppressMessages(gpq_open(bx, convert = "auto"))
  expect_s3_class(db, "gpq_db")
  expect_identical(db$path, normalizePath(paste0(bx, "_pqt"), winslash = "/"))
  expect_silent(gpq_open(bx, convert = "never"))
  # rewrite the BaseX database from the v1 fixture (no footer metadata, so a new TIME): the store is now stale
  unlink(bx, recursive = TRUE)
  Sys.sleep(0.01)
  suppressMessages(gpq_to_basex(store, bx))
  expect_warning(gpq_open(bx, convert = "never"), class = "gpq_warning_stale_store")
})

test_that("the conversion lock and the in-use check refuse a second writer", {
  skip_on_cran()
  dir <- tempfile("gpq_conv_")
  dir.create(dir)
  store <- .convert_spec_store(dir, list(.convert_spec_doc("Fix_1")))
  bx <- file.path(dir, "out", "database_fix")
  dir.create(dirname(bx))
  suppressMessages(gpq_to_basex(store, bx))
  lock <- paste0(bx, "_pqt.lock")
  # a lock held by a running process (this one) is respected
  writeLines(as.character(jsonlite::toJSON(list(pid = Sys.getpid(), host = Sys.info()[["nodename"]],
                                                started_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
                                           auto_unbox = TRUE)), lock)
  expect_error(suppressMessages(gpq_convert(bx)), class = "gpq_error_conversion_locked")
  expect_false(file.exists(paste0(bx, "_pqt")))
  # a lock left by a process that is gone is taken over
  skip_if_not_installed("ps")
  gone <- max(ps::ps_pids()) + 100000L
  writeLines(as.character(jsonlite::toJSON(list(pid = gone, host = Sys.info()[["nodename"]],
                                                started_utc = "2026-01-01T00:00:00Z"), auto_unbox = TRUE)), lock)
  db <- suppressMessages(gpq_convert(bx))
  expect_s3_class(db, "gpq_db")
  expect_false(file.exists(lock))
  # a database file open for writing in another program is refused
  skip_if_not(.Platform$OS.type == "windows")
  rm(db)
  gc()   # the store layer's readers hold the files until they are collected
  unlink(paste0(bx, "_pqt"), recursive = TRUE)
  expect_false(file.exists(paste0(bx, "_pqt")))
  con <- file(file.path(bx, "tbl.basex"), open = "r+b")
  expect_true(.basex_read_in_use(file.path(bx, "tbl.basex")))
  expect_error(suppressMessages(gpq_convert(bx)), class = "gpq_error_db_in_use")
  close(con)
  expect_false(.basex_read_in_use(file.path(bx, "tbl.basex")))
  file.create(file.path(bx, "upd.basex"))
  expect_error(suppressMessages(gpq_convert(bx)), class = "gpq_error_db_in_use")
})

# The command line's convert and export-basex (R/cli.R), on this file's fixture.
test_that("the command line converts and exports only when asked; dry runs write nothing", {
  skip_on_cran()
  dir <- tempfile("gpq_conv_")
  dir.create(dir)
  doc <- .convert_spec_doc("Fix_1")
  store <- .convert_spec_store(dir, list(doc))
  want_sha <- .basex_read_sha256(enc2utf8(.convert_spec_xml(doc)))
  cli <- function(...) {
    out <- utils::capture.output(res <- gpq_cli(c(...), quit = FALSE))
    expect_length(out, 1L)                                   # stdout holds exactly one JSON object
    res
  }
  bx <- file.path(dir, "bx", "database_cli")
  r <- cli("export-basex", "--db", store, "--out", bx, "--dry-run")
  expect_identical(r$exit, 0L)
  expect_true(r$dry_run)
  expect_identical(r$database_name, "database_cli")
  expect_false(file.exists(bx))
  r <- cli("export-basex", "--db", store, "--out", bx)
  expect_identical(r$exit, 0L)
  expect_identical(r$documents$sha256, want_sha)
  expect_true(all(r$documents$verified))
  expect_true(file.exists(file.path(bx, "inf.basex")))
  expect_identical(cli("export-basex", "--db", store, "--out", bx)$exit, 5L)                    # an existing folder
  expect_identical(cli("export-basex", "--db", store, "--out", file.path(store, "inner"))$exit, 5L)  # inside a store
  expect_false(file.exists(file.path(store, "inner")))
  stores <- file.path(dir, "stores")
  r <- cli("convert", "--db", bx, "--out", stores, "--dry-run")
  expect_identical(r$exit, 0L)
  expect_identical(basename(r$target), "database_cli_pqt")
  expect_identical(r$documents$name, "Fix_1")
  expect_false(dir.exists(stores))
  r <- cli("convert", "--db", bx, "--out", stores)
  expect_identical(r$exit, 0L)
  expect_identical(r$conversion$sha256, want_sha)
  expect_true(all(r$conversion$verified))
  expect_identical(r$scenarios$name, "Fix_1")
  expect_identical(cli("convert", "--db", store)$exit, 3L)                 # a store is not a BaseX database
  expect_identical(cli("convert", "--db", bx, "--out", file.path(store, "s"))$exit, 5L)        # never inside a store
})

test_that("documents read in several bounded passes give byte-identical BaseX files and stores", {
  skip_on_cran()
  dir <- tempfile("gpq_conv_")
  dir.create(dir)
  docs <- list(.convert_spec_doc("Fix_1"), .convert_spec_doc("Fix 2/b", "2026-2-12T11:00:00+09:00"))
  store <- .convert_spec_store(dir, docs)
  src <- file.path(dir, "src", "database_fix")
  dir.create(dirname(src))
  suppressMessages(gpq_to_basex(store, src))
  # one source database, so that every store records the same BaseX time and every export reuses it
  run <- function(tag) {
    dir.create(file.path(dir, tag))
    db <- suppressMessages(gpq_convert(src, store_dir = file.path(dir, tag)))
    bx <- file.path(dir, tag, "bx", "database_fix")
    dir.create(dirname(bx))
    suppressMessages(gpq_to_basex(db, bx))
    files <- c(db$scenarios$data_file, db$scenarios$lookup_file, list.files(bx, full.names = TRUE))
    stats::setNames(vapply(files, .basex_read_sha256_file, ""), sub(".*/(database_fix|bx)", "", files))
  }
  one <- run("one")
  old <- .gpq_env$convert_rows_per_pass
  for (per in c(7, 40)) {   # 7: many groups and windows; 40: keeping all is tried and given up (42 rows)
    .gpq_env$convert_rows_per_pass <- per
    many <- run(paste0("per", per))
    .gpq_env$convert_rows_per_pass <- old
    expect_identical(many, one)
  }
})

test_that("intermediate row groups are whole multiples of the final row group size, except the last", {
  f <- tempfile(fileext = ".parquet")
  sch <- arrow::schema(x = arrow::int32())
  w <- .convert_aligned(.convert_writer(f, sch), 4L)
  for (n in c(3L, 6L, 1L, 9L, 2L)) w$write(arrow::arrow_table(x = seq_len(n))$cast(sch))
  w$close()
  rd <- arrow::ParquetFileReader$create(f, mmap = FALSE)
  sizes <- vapply(seq_len(rd$num_row_groups) - 1L, function(g) rd$ReadRowGroup(g)$num_rows, 0)
  expect_identical(sum(sizes), 21)
  expect_true(all(sizes[-length(sizes)] %% 4 == 0))
  expect_identical(as.vector(rd$ReadTable()$x), c(1:3, 1:6, 1L, 1:9, 1:2))
})
