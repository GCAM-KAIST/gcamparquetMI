# GUI server logic (R/gui.R): selection rules, the query tree, the grid against the CSV writer, sorting, copy and
# drag text, the Batch File flow and the worker pool. The app itself (inst/app) is checked by hand in a browser.

# Tests that need a GCAM database use the v1 store named by the environment variable GPQ_TEST_STORE (a GCAM 9
# run to 2100 with the core regions) and are skipped when it is not set.
store <- Sys.getenv("GPQ_TEST_STORE", file.path(tempdir(), "no_store_pqt"))

# ---- number format: JTable's Double renderer ----------------------------------------------------------------------

test_that("the grid's number format matches JDK 8 NumberFormat.getInstance()", {
  # reference: java.text.NumberFormat.getInstance().format(x) on OpenJDK 1.8.0_442 (pattern #,##0.###, HALF_EVEN);
  # the same function agreed with JDK 8 on 100,057 doubles (exact ties, near ties, random magnitudes)
  x <- c(0, -0, 1, -1, 0.5, 0.0005, 0.00049, 2.5e-4, 0.0625, 0.1875, 1.0005, 9.9995, 0.9995, 0.9999, 999.9996, 1e20,
         1e7, 1234567.891, -1234.5678, 0.00123456789, 0.0015, 0.0025, 0.0035, 1e15, 123456789012345678, 1e-4, 9.995e-4,
         9e-4, 1e-300, -1e-4, -5e-4, 2005, 2.675, 1.0125, 1.0135, 100.0005, 12345.12345, 1 / 3, 69374.25, NaN, Inf, -Inf)
  java <- c("0", "-0", "1", "-1", "0.5", "0.001", "0", "0", "0.062", "0.188", "1", "9.999", "1", "1", "1,000",
            "100,000,000,000,000,000,000", "10,000,000", "1,234,567.891", "-1,234.568", "0.001", "0.002", "0.003",
            "0.004", "1,000,000,000,000,000", "123,456,789,012,345,680", "0", "0.001", "0.001", "0", "-0", "-0.001",
            "2,005", "2.675", "1.012", "1.014", "100.001", "12,345.123", "0.333", "69,374.25", "\uFFFD", "\u221E",
            "-\u221E")
  expect_identical(.gui_number_format(x), java)
})

# ---- lists and Run Query rules ------------------------------------------------------------------------------------

fake_db <- function(names, dates) {
  structure(list(path = "x", scenarios = data.table::data.table(name = names, date = dates)), class = "gpq_db")
}

test_that("scenarios are listed as '<name> <date>' in document order with the last selected", {
  it <- .gui_scenario_items(fake_db(c("Ref", "Policy", "Ref"), c("d1", "d2", "d3")))
  expect_identical(it$label, c("Ref d1", "Policy d2", "Ref d3"))
  expect_identical(it$value, c("1", "2", "3"))
  expect_identical(it$selected, "3")
})

test_that("regions are listed in first-appearance order with Global last and the first selected", {
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  it <- .gui_region_items(gpq_open(store))
  expect_identical(it$value[length(it$value)], "Global")
  expect_identical(it$value[-length(it$value)], .evaluate_all_regions(gpq_open(store)))
  expect_identical(it$selected, it$value[1])
})

test_that("Run Query checks scenarios, then regions, then the query, with ModelInterface's messages", {
  expect_identical(.gui_run_check(character(), character(), character()), "Please select Scenarios to run the query against")
  expect_identical(.gui_run_check("1", character(), "q3"), "Please select Regions to run the query against")
  expect_identical(.gui_run_check("1", "USA", character()), "Please select a query to run")
  expect_null(.gui_run_check("1", "USA", "q3"))
})

# ---- query tree ---------------------------------------------------------------------------------------------------

tree_xml <- function() {
  f <- tempfile(fileext = ".xml")
  writeLines(c(
    "<queries>",
    " <queryGroup name='core'>",
    "  <supplyDemandQuery title='dup'><axis1 name='sector'>sector</axis1><axis2 name='Year'>output</axis2>",
    "   <xPath buildList='true' dataName='output' group='false' sumAll='false'>*[@type='sector']/output/node()</xPath>",
    "   <comments>first</comments></supplyDemandQuery>",
    "  <query title='no axis2'><axis1 name='x'>x</axis1><xPath>*/x/node()</xPath></query>",
    "  <query title='calc'><axis1 name='region'>region</axis1><axis2 name='Year'>x</axis2>",
    "   <xPath>declare function local:f($s) { $s }; local:f(1)</xPath></query>",
    " </queryGroup>",
    " <queryGroup name='usa'><queryGroup name='inner'>",
    "  <supplyDemandQuery title='dup'><axis1 name='sector'>sector</axis1><axis2 name='Year'>output</axis2>",
    "   <xPath buildList='true' dataName='output' group='false' sumAll='false'>*[@type='sector' and @name='a']/output/node()</xPath>",
    "   <comments/></supplyDemandQuery>",
    " </queryGroup></queryGroup>",
    "</queries>"), f)
  f
}

test_that("tree nodes are identified by catalogue position, so repeated titles stay apart", {
  cat <- .catalogue_read(tree_xml())                     # not gpq_catalog(): leaves the session catalogue alone
  tr <- .gui_tree(cat)
  expect_identical(tr$id, "root")
  expect_identical(tr$text, "queries")
  core <- tr$children[[1]]; usa <- tr$children[[2]]
  expect_identical(c(core$id, core$text, usa$id, usa$children[[1]]$id), c("g1", "core", "g2", "g3"))
  # the query without axis2 is not shown (QueryGenerator.isValid), but it keeps its catalogue position
  expect_identical(vapply(core$children, `[[`, "", "id"), c("q1", "q3"))
  expect_identical(vapply(core$children, `[[`, "", "type"), c("query", "calculated"))
  dup2 <- usa$children[[1]]$children[[1]]
  expect_identical(c(dup2$id, dup2$text), c("q4", "dup"))
  expect_identical(core$children[[1]]$tooltip,
                   "<table cellpadding=\"2\"><tr><td>core:<br>dup<br><br>Comments:<br>first</td></tr></table>")
  expect_identical(dup2$tooltip,
                   "<table cellpadding=\"2\"><tr><td>usa:<br>inner:<br>dup<br><br>Comments:<br><i>None</i></td></tr></table>")
})

test_that("Run Query is enabled for queries only: groups, the root and calculated queries disable it", {
  tr <- .gui_tree(.catalogue_read(tree_xml()))
  expect_true(.gui_can_run(character(), tr))            # no selection: enabled, Run then asks for a query
  expect_true(.gui_can_run(c("q1", "q4"), tr))
  expect_false(.gui_can_run("root", tr))
  expect_false(.gui_can_run(c("q1", "g1"), tr))
  expect_false(.gui_can_run("q3", tr))
})

# ---- grid, copy, drag and sort against the CSV writer --------------------------------------------------------------

lab_tbl <- function(path, nval, yval, value, unit = "EJ") {
  data.table::data.table(id = seq_along(value), tag = "x", unit = unit, value = value, text = NA_character_,
                         path = path, nval = nval, yval = yval, elem = FALSE)
}
spec_t <- list(axis1 = c(key = "technology", attr = NA), axis2 = c(key = "x", attr = "year"), axis1_name = "technology",
               sumAll = FALSE, rewrite = NULL, label_column = NA_character_, append_rewrite = FALSE)

mi_block <- function() {
  p <- "\001scenario@Ref,date=d1\001region@USA\001sector@elec, power"
  q <- "\001scenario@Ref,date=d1\001region@China\001sector@elec, power"
  l <- lab_tbl(c(p, p, p, q, q, q), c("coal", "coal", "gas", "coal", "gas", "gas"),
               c("2005", "2010", "2005", "2005", "2005", "2010"),
               c(1234.56789, -0.0004, 0.0625, 3, 1e20, 2.5e-4))
  w <- .table_wide(.table_block(l, spec_t, "t, x", properties = list(years = character())), spec_t, "t, x")
  list(title = "t, x", table = w)
}

test_that("the grid shows the MI table: labels as text, year columns in the number format, Units as text", {
  b <- mi_block()
  g <- .gui_grid_source(b$table)
  expect_identical(g$header, c("scenario", "region", "sector", "technology", "2005", "2010", "Units"))
  expect_identical(g$double, c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE))
  expect_identical(g$width, nchar(g$header) * 5L + 30L)
  cells <- .gui_grid_cells(g, 1L, g$n)
  expect_identical(cells[, 5], .gui_number_format(b$table$values[, "2005"]))
  expect_identical(cells[, 7], b$table$units)
  expect_identical(cells[, 1:3], unname(b$table$labels))
})

test_that("Ctrl+C gives each cell's text from the CSV writer, tab-separated, without headers", {
  b <- mi_block()
  g <- .gui_grid_source(b$table)
  csv <- .write_mi_block_lines(b)[-(1:2)]
  cp <- .gui_copy_text(g, seq_len(g$n), seq_along(g$header), eol = "\r\n")$text
  # CSV rows: the label with a comma is quoted and every row ends with a comma; the copy has neither
  rows <- strsplit(cp, "\r\n", fixed = TRUE)[[1]]
  expect_identical(rows, gsub("\"", "", gsub(",(?![^\"]*\"(,|$))", "\t", sub(",$", "", csv), perl = TRUE)))
  expect_identical(.gui_copy_text(g, 2:3, 5:6, eol = "\n")$text,
                   paste0(paste(.write_mi_row_cells(b$table, 2:3)[[5]], .write_mi_row_cells(b$table, 2:3)[[6]],
                                sep = "\t"), "\n", collapse = ""))
  expect_identical(.gui_copy_text(g, c(1, 3), 5)$error, "Invalid Copy Selection")
  expect_identical(.gui_copy_text(g, 1, c(2, 5))$error, "Invalid Copy Selection")
})

test_that("dragging the tab gives exportToText with a tab, in the sorted order", {
  b <- mi_block()
  g <- .gui_grid_source(b$table)
  txt <- .gui_drag_text(g, eol = "\n")
  expect_identical(txt, paste0(.write_mi_block_lines(b, delim = "\t"), "\n", collapse = ""))
  expect_identical(strsplit(txt, "\n")[[1]][1:2], c("t, x", "scenario\tregion\tsector\ttechnology\t2005\t2010\tUnits\t"))
  g$sort <- .gui_sort_click(list(), 5L)
  g$order <- .gui_sort_order(g, g$sort)
  lines <- strsplit(.gui_drag_text(g, eol = "\n"), "\n")[[1]]
  expect_identical(lines[-(1:2)], .write_mi_block_lines(b, delim = "\t")[-(1:2)][g$order])
})

test_that("header clicks cycle like TableSorter: none, ascending, descending; Shift reverses; Ctrl adds", {
  s <- .gui_sort_click(list(), 3L)
  expect_identical(s, list(c(3L, 1L)))
  s <- .gui_sort_click(s, 3L)
  expect_identical(s, list(c(3L, -1L)))
  expect_identical(.gui_sort_click(s, 3L), list())
  expect_identical(.gui_sort_click(list(), 3L, shift = TRUE), list(c(3L, -1L)))
  s <- .gui_sort_click(list(c(3L, 1L)), 5L, ctrl = TRUE)
  expect_identical(s, list(c(3L, 1L), c(5L, 1L)))
  expect_identical(.gui_sort_click(s, 5L), list(c(5L, -1L)))      # without Ctrl the others are cleared
  expect_identical(.gui_sort_click(s, 3L, ctrl = TRUE), list(c(5L, 1L), c(3L, -1L)))
})

test_that("rows sort like Double.compareTo and String.compareTo, stably", {
  df <- data.frame(v = c(1, -0, 0, NaN, -1, 0, Inf), s = c("b", "a", "B", "a", "b", "a", "_"))
  g <- .gui_grid_source(df, "t")
  expect_identical(.gui_sort_order(g, list(c(1L, 1L))), c(5L, 2L, 3L, 6L, 1L, 7L, 4L))   # -0.0 < 0.0, NaN last
  expect_identical(.gui_sort_order(g, list(c(1L, -1L))), c(4L, 7L, 1L, 3L, 6L, 2L, 5L))
  expect_identical(.gui_sort_order(g, list(c(2L, 1L))), c(3L, 7L, 2L, 4L, 6L, 1L, 5L))   # code-point order, stable
  expect_identical(.gui_sort_order(g, list(c(2L, 1L), c(1L, -1L))), c(3L, 7L, 4L, 6L, 2L, 1L, 5L))
  # an MI table sorts its year columns as doubles
  b <- mi_block()
  gm <- .gui_grid_source(b$table)
  v <- b$table$values[, "2005"]
  expect_identical(.gui_sort_order(gm, list(c(5L, 1L))), order(is.nan(v), v, method = "radix"))
})

# ---- the GUI's region rules reach the engine unchanged --------------------------------------------------------------

test_that("Run Query passes the list selection as ModelInterface's GUI does", {
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  db <- gpq_open(store)
  pop <- paste0("<demographicsQuery title='population by region'><axis1 name='region'>region</axis1>",
                "<axis2 name='Year'>populationMiniCAM</axis2>",
                "<xPath buildList='true' dataName='total-population' group='false' sumAll='false'>",
                "demographics/populationMiniCAM/total-population/node()</xPath><comments/></demographicsQuery>")
  # the same block as the engine's MI mode, for named regions and for Global alone
  for (regs in list(c("USA", "China"), "Global")) {
    gui <- .gui_run_query(store, 1L, pop, regs, NA_integer_, NULL)
    eng <- gpq_query(db, pop, regions = regs, output = "mi")[[1]]
    expect_identical(.write_mi_block_lines(gui), .write_mi_block_lines(eng))
  }
  # Global selected with other regions counts only when alone (QueryGenerator.defaultCompleteXPath: regions[0])
  both <- .gui_run_query(store, 1L, pop, c("USA", "Global"), NA_integer_, NULL)
  expect_identical(unique(both$table$node), "USA")
})

# ---- Batch File flow ----------------------------------------------------------------------------------------------

test_that("the Batch File error count skips the extra Global run, and the finish messages are ModelInterface's", {
  res <- list(list(title = "a", regions = c("USA"), error = "x"), list(title = "a", regions = "Global", error = "x"),
              list(title = "b", regions = "Global", error = "y"), list(title = "c", regions = "USA", table = 1))
  expect_identical(.gui_batch_errors(res), 2L)
  expect_identical(.gui_batch_message(0L)$text, "Successfully ran batch query")
  expect_identical(.gui_batch_message(1L)$text, "Batch queries finished with 1 error.")
  expect_identical(.gui_batch_message(3L)$text, "Batch queries finished with 3 errors.")
})

test_that("the Batch File flow writes the same CSV as gpq_batch() on the same batch", {
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  qf <- tempfile(fileext = ".xml")
  writeLines(c("<queries><aQuery><region name='USA'/><region name='Global'/>",
               "<demographicsQuery title='population by region'><axis1 name='region'>region</axis1>",
               "<axis2 name='Year'>populationMiniCAM</axis2>",
               "<xPath buildList='true' dataName='total-population' group='false' sumAll='false'>",
               "demographics/populationMiniCAM/total-population/node()</xPath><comments/></demographicsQuery>",
               "</aQuery></queries>"), qf)
  out <- tempfile(fileext = ".csv")
  r <- .gui_run_batch(store, qf, 1L, FALSE, out, NULL)
  expect_identical(r$errors, 0L)
  ref <- gpq_batch(qf, db = store)                        # a bare query file runs the last scenario
  expect_identical(gpq_compare_mi(ref, out)$status, c("identical", "identical"))
  ref_csv <- tempfile(fileext = ".csv")
  gpq_write_mi_csv(ref, ref_csv)
  expect_identical(unname(tools::md5sum(out)), unname(tools::md5sum(ref_csv)))
})

test_that("GUI properties: the settings' ModelInterface keys first, else the install's file, else the defaults", {
  expect_identical(.gui_properties(list(defaultYearList = "", remove1975 = "true")), list(years = character(), remove1975 = TRUE))
  expect_identical(.gui_properties(list(defaultYearList = "2005;2010;"))$years, c("2005", "2010"))
  expect_null(.gui_properties(list(), store = file.path(tempdir(), "nope", "db_pqt")))
})

# ---- import and export (converter stand-ins) ---------------------------------------

# A converter progress message as the converter sends it (class gpq_message_progress; fields step, share, scenario).
progress_msg <- function(text, step, share, scenario) {
  message(structure(class = c("gpq_message_progress", "message", "condition"),
                    list(message = paste0(text, "\n"), call = NULL, step = step, share = share, scenario = scenario)))
}
# The converter's result columns (one row per scenario; returned rows are always verified).
conv_result <- function(scenario, rows, bytes, sha256, seconds) {
  data.frame(scenario = scenario, document = paste0(scenario, "1"), rows = rows, bytes = bytes, sha256 = sha256,
             verified = TRUE, read_seconds = seconds / 3, write_seconds = seconds / 3, check_seconds = seconds / 3,
             seconds = seconds, path = "x")
}

test_that("an import reports the converter's progress and its byte-for-byte check, and creates <db>_pqt", {
  tmp <- normalizePath(tempdir(), winslash = "/")
  basex <- file.path(tmp, "database_test")
  expect_identical(.gui_import_store(paste0(basex, "/")), file.path(tmp, "database_test_pqt"))
  progress <- tempfile(fileext = ".txt")
  fake_convert <- function(basex_dir) {
    progress_msg("Reading Ref (1 of 2) from database_test", "read", 0.1, "Ref")
    progress_msg("Writing Pol (2 of 2): batch 3", "write", 0.75, "Pol")
    structure(list(path = .gui_import_store(basex_dir)), class = "gpq_db",
              conversion = conv_result(c("Ref", "Pol"), c(33188401, 12), c(1923967533, 456), c("ea77", "0b1c"),
                                       c(112.04, 0.26)))
  }
  r <- .gui_run_import(basex, progress, convert = fake_convert)
  expect_identical(r$store, file.path(tmp, "database_test_pqt"))
  expect_length(readLines(progress), 2L)
  expect_identical(.gui_progress_line(progress), list(text = "Writing Pol (2 of 2): batch 3", share = 0.75))
  expect_identical(.gui_progress_text(.gui_progress_line(progress), 199.9), "Writing Pol (2 of 2): batch 3 (75 %, 3.3 min)")
  expect_identical(.gui_progress_text(list(text = "", share = NA_real_), 5), "5 s")
  expect_identical(names(r$check), c("scenario", "rows", "SHA-256", "bytes", "seconds"))
  expect_identical(r$check$scenario, c("Ref", "Pol"))
  expect_identical(r$check$rows, c("33,188,401", "12"))
  expect_identical(r$check$bytes, c("1,923,967,533", "456"))
  expect_identical(r$check$seconds, c("112.0", "0.3"))
  bad <- conv_result("Ref", 1, 1, "x", 1); bad$verified <- FALSE
  expect_error(.gui_check_table(bad), "unverified")
})

test_that("an export reports the check, and refusals from the converter reach the window as errors", {
  progress <- tempfile(fileext = ".txt")
  fake_export <- function(store, out_dir) {
    progress_msg("Writing Ref (1 of 1) into db_new", "write", 0.5, "Ref")
    progress_msg("Done", "done", 1, NA_character_)
    conv_result("Ref", 10, 99, "abcd", 1)
  }
  r <- .gui_run_export("store", "C:/x/db_new", progress, to_basex = fake_export)
  expect_identical(r$check$scenario, "Ref")
  expect_identical(.gui_progress_line(progress), list(text = "Done", share = 1))
  busy <- function(store, out_dir) .gpq_abort("gpq_error_db_in_use", "The BaseX database x is in use.")
  expect_error(.gui_run_export("store", "out", progress, to_basex = busy), class = "gpq_error_db_in_use")
})

test_that("DB Open offers an import only for a BaseX folder that has no store", {
  d <- file.path(tempdir(), "bx_only")
  dir.create(d, showWarnings = FALSE)
  file.create(file.path(d, c("inf.basex", "tbl.basex")))
  expect_true(.gui_needs_import(d))
  expect_false(.gui_needs_import(file.path(tempdir(), "no_such_folder")))
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  expect_false(.gui_needs_import(store))
})

test_that("elapsed time switches units past 100", {
  expect_identical(vapply(c(42, 100, 199.9, 7000, 400000), .gui_elapsed, ""),
                   c("42 s", "100 s", "3.3 min", "1.9 h", "4.6 d"))
})

# ---- worker pool --------------------------------------------------------------------------------------------------

test_that("jobs run in persistent workers, and cancelling a running job replaces its worker", {
  skip_on_cran()
  pool <- .gui_pool_new(1L, .gui_pkg_path())
  on.exit(.gui_pool_close(pool), add = TRUE)
  wait <- function(n = 1L, limit = 120) {
    got <- list(); t0 <- Sys.time()
    while (length(got) < n && difftime(Sys.time(), t0, units = "secs") < limit) {
      got <- c(got, .gui_pool_poll(pool)); Sys.sleep(0.1)
    }
    got
  }
  .gui_pool_submit(pool, "j1", ".gui_batch_message", list(errors = 2L))
  d <- wait()
  expect_identical(d[[1]]$id, "j1")
  expect_identical(d[[1]]$result$text, "Batch queries finished with 2 errors.")
  pid <- pool$workers[[1]]$session$get_pid()
  .gui_pool_submit(pool, "j2", "Sys.sleep", list(time = 60))
  for (i in 1:20) { .gui_pool_poll(pool); if (identical(pool$workers[[1]]$job$id, "j2")) break; Sys.sleep(0.1) }
  expect_identical(.gui_pool_running(pool), "j2")
  .gui_pool_cancel(pool, "j2")
  expect_false(pid == pool$workers[[1]]$session$get_pid())
  expect_length(.gui_pool_running(pool), 0L)
  .gui_pool_submit(pool, "j3", ".gui_batch_message", list(errors = 0L))
  expect_identical(wait()[[1]]$result$text, "Successfully ran batch query")
})

# ---- 0.3.0: query check, recipe queries in the tree, custom queries ----------------------------------------------

native_q <- paste0("<supplyDemandQuery title='new'><axis1 name='sector'>sector</axis1><axis2 name='Year'>output</axis2>",
                   "<xPath buildList='true' dataName='output' group='false' sumAll='false'>",
                   "*[@type='sector' and @name='newnewsector']/output/node()</xPath><comments>mine</comments></supplyDemandQuery>")
fake_recipe <- function(xml) if (grepl("local:f", xml, fixed = TRUE)) list(id = "calc_one", version = 2L) else NULL

test_that("gpq_check_query says native, recipe, calculated or unsupported, with the reasons", {
  cat <- .catalogue_read(tree_xml())
  ck <- gpq_check_query(1:4, catalog = cat)
  expect_identical(ck$kind, c("native", "unsupported", "calculated", "native"))
  expect_match(ck$reasons[2], "no axis1 or axis2")
  expect_match(ck$reasons[3], "declare function")
  expect_identical(gpq_check_query(native_q)$kind, "native")
  expect_identical(gpq_check_query("<x>not a query</x>")$kind, "unsupported")
  bad <- sub("*[@type='sector' and @name='newnewsector']/output/node()", "output[sum(x)]/node()", native_q, fixed = TRUE)
  expect_identical(gpq_check_query(bad)$kind, "calculated")
  local_mocked_bindings(.recipes_find = fake_recipe)
  ck <- gpq_check_query(3, catalog = cat)
  expect_identical(c(ck$kind, ck$recipe, ck$reasons), c("recipe", "recipe:calc_one@2", ""))
})

test_that("a calculated query with a recipe can run, keeps its icon type and names the recipe", {
  local_mocked_bindings(.recipes_find = fake_recipe)
  tr <- .gui_tree(.catalogue_read(tree_xml()))
  calc <- tr$children[[1]]$children[[2]]
  expect_identical(c(calc$id, calc$type), c("q3", "recipe"))
  expect_match(calc$tooltip, "Recipe: calc_one, version 2", fixed = TRUE)
  expect_true(.gui_can_run(c("q1", "q3"), tr))
  local_mocked_bindings(.recipes_find = function(xml) NULL)
  tr <- .gui_tree(.catalogue_read(tree_xml()))
  expect_match(tr$children[[1]]$children[[2]]$tooltip, "Calculated query: not run by the engine.", fixed = TRUE)
  expect_false(.gui_can_run("q3", tr))
})

test_that("pasted query XML is found in its wrappers and checked; other text gives nothing", {
  wrapped <- paste0("<MultipleQuerySelection><aQuery><region name='USA'/>", native_q, "</aQuery>",
                    sub("title='new'", "title='second'", native_q), "</MultipleQuerySelection>")
  p <- .gui_paste_queries(wrapped)
  expect_identical(vapply(p, `[[`, "", "title"), c("new", "second"))
  expect_identical(p[[1]]$check$kind, "native")
  expect_identical(.gui_paste_queries(native_q)[[1]]$title, "new")
  expect_identical(.gui_paste_queries(paste(native_q, native_q))[[2]]$title, "new")   # two bare queries
  expect_length(.gui_paste_queries("just some text"), 0L)
  expect_length(.gui_paste_queries("<a><b/></a>"), 0L)
  expect_identical(.gui_check_line(p[[1]]$check), "Runs natively.")
  expect_identical(.gui_check_line(list(kind = "recipe", recipe = "recipe:calc_one@2")), "Runs with recipe calc_one.")
  expect_identical(.gui_check_line(list(kind = "calculated", reasons = "declare function")),
                   "Calculated query without a recipe: declare function.")
})

test_that("pasted queries form a 'Pasted queries' group and the root reads 'queries*'", {
  tr <- .gui_tree_with_pasted(.gui_tree(.catalogue_read(tree_xml())), .gui_paste_queries(native_q))
  expect_identical(tr$text, "queries*")
  g <- tr$children[[length(tr$children)]]
  expect_identical(c(g$id, g$text, g$children[[1]]$id, g$children[[1]]$type), c("gp", "Pasted queries", "p1", "query"))
  expect_match(g$children[[1]]$tooltip, "Pasted queries:<br>new<br><br>Comments:<br>mine<br><br>Runs natively.", fixed = TRUE)
  expect_true(.gui_can_run("p1", tr))
})

test_that("a reload keeps the selection even when positions shift", {
  f <- tree_xml()
  old <- .gui_tree(.catalogue_read(f))
  x <- readLines(f)
  writeLines(append(x, paste0(" ", native_q), after = 1L), f)    # a query inserted before everything else
  new <- .gui_tree(.catalogue_read(f))
  expect_identical(.gui_keep_selection(old, new, c("q1", "q4")), c("q2", "q5"))
  expect_identical(.gui_keep_selection(old, new, "q99"), character())
  # a pasted query that was saved into the file keeps its selection (the root loses its "queries*" mark)
  pasted <- .gui_tree_with_pasted(new, .gui_paste_queries(native_q))
  writeLines(.gui_append_pasted(paste(readLines(f), collapse = "\n"), native_q), f)
  saved <- .gui_tree(.catalogue_read(f))
  expect_identical(.gui_keep_selection(pasted, saved, "p1"), "q6")
})

test_that("File > Save appends the pasted queries as a group and leaves every other byte; Save As makes a new file", {
  f <- tree_xml()
  x <- gsub("\r?\n", "\r\n", paste(readLines(f), collapse = "\n"))
  out <- .gui_append_pasted(x, native_q)
  at <- regexpr("  <queryGroup name=\"Pasted queries\">", out, fixed = TRUE)
  expect_identical(substr(out, 1L, at - 1L), substr(x, 1L, at - 1L))
  expect_match(out, "</queryGroup>\r\n</queries>$")
  g <- tempfile(fileext = ".xml"); writeBin(charToRaw(out), g)
  cat <- .catalogue_read(g)
  expect_identical(cat$title[nrow(cat)], "new")
  expect_identical(cat$group[nrow(cat)], "Pasted queries")
  n <- tempfile(fileext = ".xml"); writeLines(.gui_new_query_file(native_q), n)
  expect_identical(.catalogue_read(n)$title, "new")
  expect_error(.gui_append_pasted("<queries/>", native_q), "no closing")
})

test_that("saving into a query file sends the previous file to the Recycle Bin first", {
  skip_on_cran()
  skip_on_os(c("mac", "linux", "solaris"))
  f <- tree_xml()
  before <- unname(tools::md5sum(f))
  bin <- suppressMessages(.gui_save_query_file(f, native_q))
  expect_identical(.catalogue_read(f)$title[5], "new")
  expect_false(file.exists(paste0(f, ".tmp")))
  expect_identical(unname(tools::md5sum(bin)), before)          # the previous file, recoverable
  unlink(c(bin, file.path(dirname(bin), sub("^\\$R", "$I", basename(bin)))))   # test file only
})

# ---- 0.3.0: calculated queries run through their recipes; multi-table results -----------------------------------

# A ModelInterface multi-table result as .table_multi() (R/table.R) builds it: sub-tables without
# label columns, the axis column, a Total row, and a label line each.
sub_table <- function(label, v) {
  structure(list(title = "trace", header = c("Primary Fuel", "2005", "2010", "Units"),
                 labels = matrix(character(), 3L, 0L), node = c("coal", "gas", "Total"),
                 values = matrix(c(v[1:2], sum(v[1:2]), v[3:4], sum(v[3:4])), 3L, dimnames = list(NULL, c("2005", "2010"))),
                 units = c("EJ", "EJ", "EJ"), cols = c("2005", "2010", "Units"), axis1_name = "Primary Fuel",
                 label = label), class = "gpq_mi_table")
}
multi_table <- function() {
  structure(list(title = "trace", comments = NA_character_,
                 tables = list(sub_table("scenario: Ref,   region: USA", c(1.5, 2, 1e-4, 4)),
                               sub_table("scenario: Ref,   region: China", c(3, 1, 0, 2))),
                 cols = c("2005", "2010", "Units"), axis1_name = "Primary Fuel"), class = "gpq_mi_multi")
}

test_that("a multi-table result gives one grid per sub-table with ModelInterface's title line", {
  m <- multi_table()
  gs <- .gui_grid_sources(m)
  expect_length(gs, 2L)
  expect_identical(gs[[1]]$header, c("Primary Fuel", "2005", "2010", "Units"))
  expect_identical(gs[[1]]$double, c(FALSE, TRUE, TRUE, FALSE))
  cells <- .gui_grid_cells(gs[[1]], 1L, 3L)
  expect_identical(cells[, 1], c("coal", "gas", "Total"))
  expect_identical(cells[3, 2:4], c("3.5", "4", "EJ"))
  expect_identical(.gui_copy_text(gs[[2]], 3L, 1:3, eol = "\n")$text, "Total\t4.0\t2.0\n")
  expect_identical(.gui_multi_head(m), "trace Comments: None (2 Tables)")
  m$tables <- m$tables[1]; m$comments <- "fuel trace"
  expect_identical(.gui_multi_head(m), "trace Comments: fuel trace (1 Table)")
  expect_length(.gui_grid_sources(sub_table("x", 1:4)), 1L)
})

