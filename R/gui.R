# GUI: ModelInterface's DbViewer layout as a shiny app shown in Edge. The app itself is
# in inst/app/; this file holds the launcher and the server logic, which the tests cover (tests/testthat/test-gui.R).
# Every table the GUI shows is the engine's MI table object (R/table.R); its cell text comes from the CSV writer
# (R/write_mi.R). Only the on-screen number format of JTable's Double renderer is added here.

.gui_title <- "GCAM Parquet Interface"

#' Start the ModelInterface-style interface
#'
#' Starts a local shiny app (on 127.0.0.1) with ModelInterface's DbViewer layout: the scenario and region lists, the
#' query tree, Run Query, result tabs with ModelInterface's table, the Batch File flow that writes ModelInterface's
#' CSV, and "Compare with MI CSV". The app is shown in Microsoft Edge in app mode with a private profile; when Edge
#' is not found, the URL is printed instead (the default browser is never opened). Closing the window stops the app.
#'
#' @param db A store (`gpq_db` or a path passed to [gpq_open()]); `NULL` starts with no database (File > Open >
#'   DB Open).
#' @param catalog The query file (such as `Main_queries.xml`); `NULL` uses the last one, else
#'   `<GCAM>/output/queries/Main_queries.xml` next to the store.
#' @param port The port; `NULL` picks a free one.
#' @param launch `TRUE` opens the app in Edge; `FALSE` only prints the URL.
#' @return Nothing; runs until the app stops.
#' @export
gpq_gui <- function(db = NULL, catalog = NULL, port = NULL, launch = TRUE) {
  for (p in c("shiny", "callr")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("The GUI needs the package '", p, "'; install it first.")
  }
  if (!is.null(db) && !inherits(db, "gpq_db")) db <- gpq_open(db)
  cat <- if (is.null(catalog)) NULL else if (is.character(catalog)) gpq_catalog(catalog) else catalog
  app <- system.file("app", package = "gcamparquetMI")
  if (!nzchar(app)) stop("The GUI files (inst/app) are missing from this installation.")
  .gpq_env$gui_args <- list(db = db, catalog = cat, launch = isTRUE(launch), pkg_path = .gui_pkg_path())
  shiny::runApp(app, port = port, host = "127.0.0.1",                 # port NULL: shiny picks a free one
                launch.browser = if (isTRUE(launch)) .gui_launch_edge else FALSE)
  invisible(NULL)
}

# ---- Host: Edge in app mode, settings ---------------------------------------------------------------------------

.gui_user_dir <- function() tools::R_user_dir("gcamparquetMI")

.gui_edge_path <- function() {
  cand <- c("C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
            "C:/Program Files/Microsoft/Edge/Application/msedge.exe")
  hit <- cand[file.exists(cand)]
  if (length(hit)) hit[[1]] else NA_character_
}

# Opens the app in Edge (--app, private profile, no first-run page). Never the default browser.
.gui_launch_edge <- function(url) {
  edge <- .gui_edge_path()
  if (is.na(edge)) {
    message("Microsoft Edge was not found. Open ", url, " in a browser.")
    return(invisible(FALSE))
  }
  profile <- file.path(.gui_user_dir(), "edge-profile")
  dir.create(profile, recursive = TRUE, showWarnings = FALSE)
  system2(edge, c(paste0("--app=", url), shQuote(paste0("--user-data-dir=", normalizePath(profile))), "--no-first-run"),
          wait = FALSE)
  message("Opened ", url, " in Edge.")
  invisible(TRUE)
}

# Where the package was loaded from: a source folder (pkgload::load_all) is passed to the workers, "" otherwise. An
# installed package also has DESCRIPTION and R/, but only an installed one has Meta/package.rds.
.gui_pkg_path <- function() {
  p <- tryCatch(getNamespaceInfo("gcamparquetMI", "path"), error = function(e) "")
  source <- nzchar(p) && file.exists(file.path(p, "DESCRIPTION")) && dir.exists(file.path(p, "R")) &&
    !file.exists(file.path(p, "Meta", "package.rds"))
  if (source) p else ""
}

# Settings: ModelInterface's property keys and values (strings), in settings.json under R_user_dir.
.gui_settings_file <- function() file.path(.gui_user_dir(), "settings.json")

.gui_settings_read <- function(file = .gui_settings_file()) {
  if (!file.exists(file)) return(list())
  tryCatch(jsonlite::fromJSON(file, simplifyVector = TRUE), error = function(e) list())
}

.gui_settings_write <- function(settings, file = .gui_settings_file()) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(settings, file, auto_unbox = TRUE, pretty = TRUE)
  invisible(file)
}

# ModelInterface properties for the GUI's tables (defaultYearList, remove1975): the settings, else the GCAM install's
# model_interface.properties (only read), else NULL (ModelInterface's built-in defaults).
.gui_properties <- function(settings, store = NULL) {
  if (!is.null(settings$defaultYearList) || !is.null(settings$remove1975)) {
    p <- list()
    if (!is.null(settings$defaultYearList)) {
      y <- if (settings$defaultYearList == "") character() else strsplit(settings$defaultYearList, ";", fixed = TRUE)[[1]]
      while (length(y) && y[length(y)] == "") y <- y[-length(y)]
      p$years <- y
    }
    if (!is.null(settings$remove1975)) p$remove1975 <- tolower(settings$remove1975) == "true"
    return(p)
  }
  f <- .gui_install_properties(store)
  if (is.na(f)) NULL else f
}

.gui_install_properties <- function(store) {
  if (is.null(store)) return(NA_character_)
  out <- dirname(store)
  cand <- c(file.path(dirname(out), "ModelInterface", "model_interface.properties"),
            file.path(out, "modelinterface", "model_interface.properties"))
  hit <- cand[file.exists(cand)]
  if (length(hit)) hit[[1]] else NA_character_
}

# ---- Lists: DbViewer.getScenarios / getRegions and their initial selection --------------------------------------

# Scenario items in document order, shown as "<name> <date>" (ScenarioListItem.toString); the last is selected.
.gui_scenario_items <- function(db) {
  sc <- db$scenarios
  list(value = as.character(seq_len(nrow(sc))), label = paste(sc$name, sc$date),
       selected = if (nrow(sc)) as.character(nrow(sc)) else character())
}

# Region names in first-appearance order plus "Global" at the end; the first is selected.
.gui_region_items <- function(db) {
  r <- c(.evaluate_all_regions(db), "Global")
  list(value = r, label = r, selected = r[1])
}

# The Run Query checks and their messages, in DbViewer's order (DbViewer.java:750-760). NULL when the run can start.
.gui_run_check <- function(scenarios, regions, queries) {
  if (!length(scenarios)) return("Please select Scenarios to run the query against")
  if (!length(regions)) return("Please select Regions to run the query against")
  if (!length(queries)) return("Please select a query to run")
  NULL
}

# Run Query's enable rule (DbViewer.java:639-691): enabled with no selection or when every selected node is a query;
# a group (or the root) disables it. A calculated query runs only when it has a recipe (type "recipe").
.gui_can_run <- function(selected, tree) {
  if (!length(selected)) return(TRUE)
  types <- .gui_tree_types(tree)[selected]
  all(!is.na(types) & types %in% c("query", "recipe"))
}

# Tree node type and tooltip line from a query check (.catalogue_check_xml): native and unsupported queries are
# "query" (an unsupported one runs and shows its refusal), a calculated query "recipe" when it has one.
.gui_check_type <- function(ck) switch(ck$kind, recipe = "recipe", calculated = "calculated", "query")

# The recipe line of a catalogue query's tooltip.
.gui_recipe_line <- function(ck) {
  if (ck$kind == "recipe") {
    m <- regmatches(ck$recipe, regexec("^recipe:(.*)@([^@]*)$", ck$recipe))[[1]]
    return(sprintf("Recipe: %s, version %s", m[2], m[3]))
  }
  if (ck$kind == "calculated") return("Calculated query: not run by the engine.")
  NULL
}

# The check line shown for pasted and edited queries (gpq_check_query).
.gui_check_line <- function(ck) {
  switch(ck$kind,
         native = "Runs natively.",
         recipe = sprintf("Runs with recipe %s.", sub("^recipe:(.*)@[^@]*$", "\\1", ck$recipe)),
         calculated = sprintf("Calculated query without a recipe: %s.", ck$reasons),
         sprintf("Not supported: %s.", ck$reasons))
}

# ---- Query tree: QueryTreeModel -----------------------------------------------------------------------------------

# The tree ModelInterface builds from the query file (QueryTreeModel.recCreateTree): root "queries", queryGroup
# folders, and every other element that constructs a valid query (both axes). Node ids are positions, because titles
# repeat: "q<catalogue position>" for queries, "g<k>" for groups in document order, "root" for the root.
.gui_tree <- function(cat) {
  doc <- xml2::read_xml(attr(cat, "file"))
  qn <- xml2::xml_find_all(doc, "//*[xPath]")              # the catalogue's positions (.catalogue_read)
  pos_of <- stats::setNames(seq_along(qn), xml2::xml_path(qn))
  gk <- 0L
  walk <- function(node, groups) {
    out <- list()
    for (ch in xml2::xml_children(node)) {
      if (xml2::xml_name(ch) == "queryGroup") {
        gk <<- gk + 1L
        nm <- xml2::xml_attr(ch, "name", default = "")
        out[[length(out) + 1L]] <- list(id = paste0("g", gk), text = nm, type = "group",
                                        children = walk(ch, c(groups, nm)))
      } else {
        p <- pos_of[xml2::xml_path(ch)]
        if (is.na(p)) next
        s <- .catalogue_spec_node(ch)
        if (!isTRUE(s$valid)) next                            # QueryGenerator.isValid
        type <- "query"; extra <- NULL
        if (cat$kind[p] == "calculated") {
          ck <- .catalogue_check_xml(cat$xml[p])
          type <- .gui_check_type(ck)
          extra <- .gui_recipe_line(ck)
        }
        out[[length(out) + 1L]] <- list(id = paste0("q", p), text = s$title, position = unname(p), type = type,
                                        tooltip = .gui_tooltip(groups, s$title, s$comments, extra))
      }
    }
    out
  }
  list(id = "root", text = "queries", type = "group", children = walk(xml2::xml_root(doc), character()))
}

# DbViewer.createCommentTooltip: the groups, the title and the comments (QueryGenerator.getComments); `extra`, a line
# added below (the recipe, or the check of a pasted query).
.gui_tooltip <- function(groups, title, comments, extra = NULL) {
  cm <- if (is.na(comments) || comments == "") "<i>None</i>" else comments
  paste0("<table cellpadding=\"2\"><tr><td>", paste0(groups, ":<br>", collapse = ""), title,
         "<br><br>Comments:<br>", cm, if (!is.null(extra)) paste0("<br><br>", .gui_html_escape(extra)),
         "</td></tr></table>")
}

.gui_html_escape <- function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)

# ---- Custom queries: paste, the "Pasted queries" group, saving, reload -------------------------------------------

.gui_pasted_group <- "Pasted queries"

# Queries in pasted text: every element with an xPath child (a query element, inside aQuery, queries, queryGroup or
# ModelInterface's MultipleQuerySelection wrapper). Returns list(xml, title, check) per query; empty when the text is
# not query XML.
.gui_paste_queries <- function(text) {
  doc <- tryCatch(xml2::read_xml(text), error = function(e) NULL)
  if (is.null(doc)) doc <- tryCatch(xml2::read_xml(paste0("<pasted>", text, "</pasted>")), error = function(e) NULL)
  if (is.null(doc)) return(list())
  nodes <- xml2::xml_find_all(doc, "//*[xPath]")
  lapply(nodes, function(n) {
    xml <- as.character(n)
    ck <- .catalogue_check_xml(xml)
    list(xml = xml, title = ck$title %||% "", check = ck)
  })
}

# The tree with the pasted queries as a top-level group (ids "p<k>"); the root reads "queries*" while they are not
# saved, as ModelInterface marks a modified tree.
.gui_tree_with_pasted <- function(tree, pasted) {
  if (!length(pasted)) return(tree)
  kids <- lapply(seq_along(pasted), function(k) {
    p <- pasted[[k]]
    spec <- tryCatch(.evaluate_spec(p$xml), error = function(e) list(comments = NA_character_))
    list(id = paste0("p", k), text = p$title, type = .gui_check_type(p$check),
         tooltip = .gui_tooltip(.gui_pasted_group, p$title, spec$comments, .gui_check_line(p$check)))
  })
  tree$text <- "queries*"
  tree$children <- c(tree$children, list(list(id = "gp", text = .gui_pasted_group, type = "group", children = kids)))
  tree
}

# Stable keys of tree nodes (group path, title and occurrence), so a selection survives a reload that shifts positions.
.gui_tree_keys <- function(tree) {
  tree$text <- "queries"                                     # the root's "queries*" mark is not part of a key
  keys <- character()
  rec <- function(n, path) {
    k <- paste(c(path, n$text), collapse = "\001")
    keys[[n$id]] <<- k
    for (ch in n$children) rec(ch, c(path, n$text))
  }
  rec(tree, character())
  v <- unname(keys)
  stats::setNames(paste0(v, "\002", stats::ave(seq_along(v), v, FUN = seq_along)), names(keys))
}

# The ids in `new` of the nodes selected in `old`.
.gui_keep_selection <- function(old, new, selected) {
  ko <- .gui_tree_keys(old)[selected]
  kn <- .gui_tree_keys(new)
  names(kn)[match(ko[!is.na(ko)], kn, nomatch = 0L)]
}

# File > Save: the query file's text with the pasted queries appended as a "Pasted queries" group just before its
# closing </queries>; every other byte stays as it was.
.gui_append_pasted <- function(text, xmls) {
  ends <- gregexpr("</queries>", text, fixed = TRUE)[[1]]
  if (ends[1] == -1L) stop("The query file has no closing </queries> tag; nothing was saved.")
  at <- ends[length(ends)]
  eol <- if (grepl("\r\n", text, fixed = TRUE)) "\r\n" else "\n"
  group <- paste0("  <queryGroup name=\"", .gui_pasted_group, "\">", eol,
                  paste0(gsub("\r?\n", eol, xmls), collapse = eol), eol, "  </queryGroup>", eol)
  paste0(substr(text, 1L, at - 1L), group, substr(text, at, nchar(text)))
}

# File > Save As: a new query file holding only the pasted queries.
.gui_new_query_file <- function(xmls) {
  .gui_append_pasted("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<queries>\n</queries>\n", xmls)
}

# Write the query file after File > Save was confirmed: the new text to a temporary file, the current file to the
# Recycle Bin, then the new file in its place.
.gui_save_query_file <- function(file, xmls) {
  text <- rawToChar(readBin(file, "raw", file.size(file)))
  Encoding(text) <- "UTF-8"
  text <- .gui_append_pasted(text, enc2utf8(xmls))
  tmp <- paste0(file, ".tmp")
  con <- file(tmp, "wb")
  writeBin(charToRaw(enc2utf8(text)), con)
  close(con)
  bin <- .store_recycle(file)
  if (!file.rename(tmp, file)) stop("Could not write ", file, "; the previous file is in the Recycle Bin.")
  invisible(bin)
}

# id -> node (without children) of every node of a tree.
.gui_tree_nodes <- function(tree) {
  out <- list()
  rec <- function(n) {
    out[[n$id]] <<- n[setdiff(names(n), "children")]
    for (k in n$children) rec(k)
  }
  rec(tree)
  out
}

# id -> type of every node of a tree.
.gui_tree_types <- function(tree) vapply(.gui_tree_nodes(tree), `[[`, "", "type")

# ---- Running a query or a batch (in a worker) ---------------------------------------------------------------------

# One GUI query, as QueryResultsPanel runs it: the selected scenario items and the selected regions in list order
# ("Global" last), so ModelInterface's GUI rules apply (Global counts only when selected alone; market queries check
# the last region). Returns the block; a refusal becomes the block's error text.
.gui_run_query <- function(store, docs, xml, regions, position, properties) {
  db <- .gui_db(store)
  spec <- .evaluate_spec(xml)
  fail <- function(e) list(title = spec$title, position = position, regions = regions, table = NULL,
                           error = conditionMessage(e), refused = TRUE)
  if (.catalogue_classify(spec$xpath)$kind == "calculated") {
    # a calculated query runs through its recipe
    rf <- .gui_recipe_fns()
    if (is.null(rf)) return(fail(simpleCondition("calculated query: not run by the engine")))
    return(tryCatch({
      recipe <- rf$for_query(xml, spec)
      rf$block(db, as.integer(docs), spec, regions, recipe, properties, position, tidy = FALSE)
    }, gpq_error = fail))
  }
  tryCatch(.evaluate_block(db, as.integer(docs), spec, regions, spec$title, properties, position, tidy = FALSE),
           gpq_error = fail)
}

# The recipe dispatch (R/recipes.R): .recipes_for(xml, spec) gives the recipe or an error saying why there is
# none, .recipes_block() the block. NULL when these functions are not available.
.gui_recipe_fns <- function() {
  ns <- asNamespace("gcamparquetMI")
  f <- get0(".recipes_for", envir = ns, inherits = FALSE)
  b <- get0(".recipes_block", envir = ns, inherits = FALSE)
  if (is.null(f) || is.null(b)) NULL else list(for_query = f, block = b)
}

# The grids of a result table: one for a ModelInterface table, one per sub-table of ModelInterface's multi-table
# result (gpq_mi_multi, group="true" queries).
.gui_grid_sources <- function(table) {
  if (inherits(table, "gpq_mi_multi")) return(lapply(table$tables, .gui_grid_source))
  list(.gui_grid_source(table))
}

# MultiTableModel's title line: "<title> Comments: <comments or None> (<N> Tables)" ("(1 Table)" for one or none).
.gui_multi_head <- function(table) {
  n <- length(table$tables)
  paste0(table$title, " Comments: ", if (is.null(table$comments) || is.na(table$comments)) "None" else table$comments,
         if (n > 1L) paste0(" (", n, " Tables)") else " (1 Table)")
}

# Dragging a multi-table tab: MultiTableModel.exportToText with a tab, each sub-table in its grid's sorted order.
.gui_drag_text_multi <- function(title, table, grids, eol = if (.Platform$OS.type == "windows") "\r\n" else "\n") {
  lines <- tryCatch(.write_mi_block_lines(list(title = title, table = table), delim = "\t",
                                          order = lapply(grids, `[[`, "order")), error = function(e) NULL)
  if (is.null(lines)) NULL else paste0(lines, eol, collapse = "")
}

# A store opened once per worker.
.gui_db <- function(store) {
  cache <- .gpq_env$gui_dbs %||% list()
  if (is.null(cache[[store]])) {
    cache[[store]] <- gpq_open(store)
    .gpq_env$gui_dbs <- cache
  }
  cache[[store]]
}

# The Batch File flow (DbViewer.batchQuery): the chosen query file, the scenario items chosen in "Select Scenarios
# to Run" and "Split runs into different sheets", run through gpq_batch() and written as ModelInterface's CSV.
.gui_run_batch <- function(store, query_file, docs, split_runs, out, properties) {
  db <- .gui_db(store)
  cmd <- .gui_batch_command(query_file, db$scenarios[as.integer(docs)], split_runs)
  on.exit(unlink(cmd), add = TRUE)
  res <- gpq_batch(cmd, db = db, out = out, properties = properties)
  list(file = out, blocks = length(res), errors = .gui_batch_errors(res))
}

# A ModelInterface batch command naming the query file, the scenarios and the split-runs flag.
.gui_batch_command <- function(query_file, scenarios, split_runs) {
  doc <- xml2::xml_new_root("ModelInterfaceBatch")
  cmd <- xml2::xml_add_child(xml2::xml_add_child(doc, "class", name = "ModelInterface.ModelGUI2.DbViewer"),
                             "command", name = "XMLDB Batch File")
  xml2::xml_add_child(cmd, "queryFile", normalizePath(query_file, winslash = "/", mustWork = TRUE))
  for (i in seq_len(nrow(scenarios))) xml2::xml_add_child(cmd, "scenario", name = scenarios$name[i], date = scenarios$date[i])
  xml2::xml_add_child(cmd, "batchQuerySplitRunsInDifferentSheets", if (isTRUE(split_runs)) "true" else "false")
  f <- tempfile(fileext = ".xml")
  xml2::write_xml(doc, f)
  f
}

# BatchWindow.doCsvOutput's error count: blocks with an error, except the extra Global run of an aQuery that also
# ran named regions.
.gui_batch_errors <- function(res) {
  n <- 0L
  for (k in seq_along(res)) {
    b <- res[[k]]
    if (is.null(b$error)) next
    extra <- k > 1L && identical(b$regions, "Global") && identical(res[[k - 1L]]$title, b$title) &&
      !identical(res[[k - 1L]]$regions, "Global")
    if (!extra) n <- n + 1L
  }
  n
}

# The Batch File finish message (BatchWindow.doCsvOutput) and its dialog title.
.gui_batch_message <- function(errors) {
  if (errors == 0L) return(list(title = "Batch Query", text = "Successfully ran batch query"))
  list(title = "Batch Query", text = paste0("Batch queries finished with ", errors, " error", if (errors == 1L) "." else "s."))
}

# "Compare with MI CSV": the batch run on the store, compared block by block with ModelInterface's CSV.
.gui_run_compare <- function(store, mi_csv, batch_file, properties) {
  db <- .gui_db(store)
  res <- gpq_batch(batch_file, db = db, properties = properties)
  gpq_compare_mi(res, mi_csv)
}

.gui_compare_summary <- function(cmp) {
  sprintf("Identical blocks: %d of %d", sum(startsWith(cmp$status, "identical")), nrow(cmp))
}

# ---- Import and export (the converter: gpq_convert(), gpq_to_basex()) ---------------------------------------------

# The store an import creates: <database>_pqt next to the BaseX folder (gpq_convert's default).
.gui_import_store <- function(basex_dir) {
  src <- sub("/+$", "", normalizePath(basex_dir, winslash = "/", mustWork = FALSE))
  file.path(dirname(src), paste0(basename(src), "_pqt"))
}

# DB Open on a BaseX folder that has no store yet: offer the import.
.gui_needs_import <- function(path) {
  inherits(tryCatch(gpq_open(path, convert = "never"), error = function(e) e), "gpq_error_not_converted")
}

# Progress of a converter run goes to a file the window reads: one line per gpq_message_progress message, its text
# and its `share` (0..1 of the whole job; the converter's steps read/write/check/done or load/write/check/done).
.gui_with_progress <- function(expr, progress) {
  withCallingHandlers(expr, gpq_message_progress = function(m) {
    share <- if (is.numeric(m$share) && length(m$share) == 1L && !is.na(m$share)) m$share else NA_real_
    text <- gsub("[\t\r\n]+", " ", trimws(conditionMessage(m)))
    cat(text, "\t", format(share, digits = 4), "\n", sep = "", file = progress, append = TRUE)
    invokeRestart("muffleMessage")
  })
}

# The latest progress: list(text, share); share is NA when the converter gave none.
.gui_progress_line <- function(progress) {
  none <- list(text = "", share = NA_real_)
  if (is.null(progress) || !file.exists(progress)) return(none)
  x <- readLines(progress, warn = FALSE, encoding = "UTF-8")
  x <- x[nzchar(x)]
  if (!length(x)) return(none)
  last <- x[length(x)]
  list(text = sub("\t[^\t]*$", "", last), share = suppressWarnings(as.numeric(sub("^.*\t", "", last))))
}

# The text under the progress bar: the converter's message, the share done and the elapsed time.
.gui_progress_text <- function(p, secs) {
  parts <- c(if (!is.na(p$share)) sprintf("%.0f %%", 100 * p$share), .gui_elapsed(secs))
  if (nzchar(p$text)) sprintf("%s (%s)", p$text, paste(parts, collapse = ", ")) else paste(parts, collapse = ", ")
}

# Import (in a worker): the BaseX folder converted to a new store next to it; the original is never touched.
# `convert` is gpq_convert() (an argument so that tests can pass a stand-in).
.gui_run_import <- function(basex_dir, progress, convert = NULL) {
  convert <- convert %||% get("gpq_convert", envir = asNamespace("gcamparquetMI"))
  db <- .gui_with_progress(convert(basex_dir), progress)
  list(store = db$path, check = .gui_check_table(attr(db, "conversion")))
}

# Export (in a worker): the store written to a new BaseX database folder, which must not exist.
.gui_run_export <- function(store, out_dir, progress, to_basex = NULL) {
  to_basex <- to_basex %||% get("gpq_to_basex", envir = asNamespace("gcamparquetMI"))
  res <- .gui_with_progress(to_basex(store, out_dir), progress)
  list(out = out_dir, check = .gui_check_table(res))
}

# The byte-for-byte check shown after an import or export: one row per scenario document (the converter's result:
# scenario, document, rows, bytes, sha256, verified, ..., seconds, path). Rows are only returned verified; a mismatch
# aborts the conversion.
.gui_check_table <- function(x) {
  if (is.null(x) || !nrow(x)) return(data.frame(scenario = character(), rows = character(), `SHA-256` = character(),
                                                bytes = character(), seconds = character(), check.names = FALSE))
  if (!is.null(x$verified) && !all(x$verified %in% TRUE)) stop("The converter returned an unverified scenario.")
  data.frame(scenario = x$scenario, rows = format(x$rows, big.mark = ",", scientific = FALSE, trim = TRUE),
             `SHA-256` = x$sha256, bytes = format(x$bytes, big.mark = ",", scientific = FALSE, trim = TRUE),
             seconds = sprintf("%.1f", x$seconds), check.names = FALSE, stringsAsFactors = FALSE)
}

# Elapsed time: seconds up to 100, then minutes, then hours, then days.
.gui_elapsed <- function(secs) {
  if (secs <= 100) return(sprintf("%.0f s", secs))
  if (secs / 60 <= 100) return(sprintf("%.1f min", secs / 60))
  if (secs / 3600 <= 100) return(sprintf("%.1f h", secs / 3600))
  sprintf("%.1f d", secs / 86400)
}

# ---- Manage DB: Remove and Rename (gpq_remove_scenario(), gpq_rename_scenario()) ---------------------------------

# The runs selected in the Manage Database list, as gpq_query()'s "name,date=<date>" (each name+date once).
.gui_run_ids <- function(db, items) {
  sc <- db$scenarios[as.integer(items)]
  unique(paste0(sc$name, ",date=", sc$date))
}

# Remove (in a worker): returns the store path, or NULL when the whole store went to the Recycle Bin.
.gui_run_remove <- function(store, scenarios) {
  db <- gpq_remove_scenario(store, scenarios)
  list(store = if (is.null(db)) NULL else db$path)
}

# Rename (in a worker), one run after the other.
.gui_run_rename <- function(store, scenarios, new_names) {
  for (k in seq_along(scenarios)) gpq_rename_scenario(store, scenarios[k], new_names[k])
  list(store = store)
}

# ---- Worker pool: persistent callr sessions (ModelInterface's coresToUse, default 2) -----------------------------

# New workers for all: they drop every open file and cached store (before changing a store).
.gui_pool_restart <- function(pool) {
  n <- length(pool$workers)
  .gui_pool_close(pool)
  pool$workers <- lapply(seq_len(n), function(i) .gui_worker_new(pool$pkg_path))
  invisible(TRUE)
}

.gui_pool_new <- function(n = 2L, pkg_path = "") {
  pool <- new.env(parent = emptyenv())
  pool$pkg_path <- pkg_path
  pool$queue <- list()
  pool$workers <- lapply(seq_len(n), function(i) .gui_worker_new(pkg_path))
  pool
}

.gui_worker_new <- function(pkg_path) {
  w <- new.env(parent = emptyenv())
  w$session <- callr::r_session$new(wait = FALSE)
  w$state <- "starting"
  w$job <- NULL
  w$pkg_path <- pkg_path
  w
}

# Runs in a new worker (callr sends it with the global environment): the package from the same source folder as the
# app when it runs from source (pkgload is then present), else the installed package.
.gui_worker_init <- function(path) {
  if (nzchar(path)) {
    get("load_all", envir = asNamespace("pkgload"))(path, quiet = TRUE, export_all = FALSE, helpers = FALSE)
  } else {
    library(gcamparquetMI)
  }
  invisible(TRUE)
}

# Add a job: `fun` is one of the .gui_run_* functions (by name), `args` its arguments.
.gui_pool_submit <- function(pool, id, fun, args) {
  pool$queue[[length(pool$queue) + 1L]] <- list(id = id, fun = fun, args = args)
  invisible(id)
}

# Advance every worker; returns the finished jobs as list(id, result, error).
.gui_pool_poll <- function(pool) {
  done <- list()
  for (k in seq_along(pool$workers)) {
    w <- pool$workers[[k]]
    if (!w$session$is_alive()) {
      if (!is.null(w$job)) done[[length(done) + 1L]] <- list(id = w$job$id, error = "The worker process stopped.")
      pool$workers[[k]] <- w <- .gui_worker_new(pool$pkg_path)
    }
    if (w$state %in% c("starting", "init", "busy") && w$session$poll_process(0) == "ready") {
      msg <- w$session$read()
      if (w$state == "starting") {
        # the session is up: load the package (callr sends the function with the global environment)
        w$session$call(.gui_worker_init, list(path = w$pkg_path))
        w$state <- "init"
      } else if (!is.null(msg) && msg$code == 200) {
        err <- if (!is.null(msg$error)) conditionMessage(msg$error$parent %||% msg$error)
        if (w$state == "init") {
          w$state <- if (is.null(err)) "idle" else "failed"
          w$init_error <- err
        } else {
          done[[length(done) + 1L]] <- list(id = w$job$id, result = msg$result, error = err)
          w$job <- NULL
          w$state <- "idle"
        }
      }
    }
    if (w$state == "failed" && length(pool$queue)) {
      # a worker that could not load the package: the next job ends with that error instead of waiting forever
      job <- pool$queue[[1]]
      pool$queue <- pool$queue[-1]
      done[[length(done) + 1L]] <- list(id = job$id, error = paste("The worker could not start:", w$init_error))
      next
    }
    if (w$state == "idle" && length(pool$queue)) {
      job <- pool$queue[[1]]
      pool$queue <- pool$queue[-1]
      w$job <- job
      w$state <- "busy"
      w$session$call(function(fun, args) do.call(get(fun, envir = asNamespace("gcamparquetMI")), args),
                     list(fun = job$fun, args = job$args))
    }
  }
  done
}

# Cancel a job: drop it from the queue, or kill its worker and start a new one (closing a result tab).
.gui_pool_cancel <- function(pool, id) {
  pool$queue <- Filter(function(j) !identical(j$id, id), pool$queue)
  for (k in seq_along(pool$workers)) {
    w <- pool$workers[[k]]
    if (!is.null(w$job) && identical(w$job$id, id)) {
      w$session$kill()
      pool$workers[[k]] <- .gui_worker_new(pool$pkg_path)
    }
  }
  invisible(TRUE)
}

.gui_pool_running <- function(pool) {
  c(vapply(pool$queue, `[[`, "", "id"), unlist(lapply(pool$workers, function(w) w$job$id)))
}

.gui_pool_close <- function(pool) {
  for (w in pool$workers) try(w$session$kill(), silent = TRUE)
  pool$workers <- list()
  invisible(TRUE)
}

# ---- Grid: JTable over the MI table -------------------------------------------------------------------------------

# A grid source from an MI block (gpq_mi_table) or a data frame (the comparison). Columns: header, the Double columns
# (ComboTableModel.getColumnClass: between the axis column and the last column), widths (header length x 5 + 30 px).
.gui_grid_source <- function(x, title = NULL) {
  if (inherits(x, "gpq_mi_table")) {
    h <- x$header
    k <- seq_along(h) - 1L
    nl <- ncol(x$labels)
    g <- list(kind = "mi", table = x, title = x$title, header = h, n = length(x$node),
              double = k > nl & k < length(h) - 1L)
  } else {
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    g <- list(kind = "frame", frame = x, title = title %||% "", header = names(x), n = nrow(x),
              double = rep(FALSE, ncol(x)))
  }
  g$width <- nchar(g$header) * 5L + 30L
  g$order <- seq_len(g$n)
  g$sort <- list()
  g
}

# Cell text (toString) of model rows `rows`, one vector per column.
.gui_grid_text <- function(g, rows) {
  if (g$kind == "mi") return(unclass(.write_mi_row_cells(g$table, rows)))
  lapply(g$frame, function(v) {
    v <- v[rows]
    out <- as.character(v)
    out[is.na(v)] <- ""
    out
  })
}

# What the grid shows for view rows `from`..`to` (1-based): a character matrix. Double columns use JTable's Double
# renderer (.gui_number_format); the others show the cell text.
.gui_grid_cells <- function(g, from, to) {
  to <- min(to, g$n)
  if (to < from) return(matrix(character(), 0L, length(g$header)))
  rows <- g$order[from:to]
  cells <- .gui_grid_text(g, rows)
  if (g$kind == "mi") {
    t <- g$table
    nl <- ncol(t$labels)
    u <- match("Units", t$cols)
    for (j in which(g$double)) {
      d <- j - nl - 1L                                   # position among the year columns and Units
      if (!is.na(u) && d == u) next
      vj <- d - (!is.na(u) && d > u)
      cells[[j]] <- .gui_number_format(t$values[rows, vj])
    }
  }
  matrix(unlist(cells, use.names = FALSE), nrow = length(rows))
}

# Ctrl+C (CopyPaste.actionPerformed): the selection must be one block of rows and one block of columns; the text is
# each cell's toString, tab-separated, with a line separator after every row and no header.
.gui_copy_text <- function(g, rows, cols, eol = if (.Platform$OS.type == "windows") "\r\n" else "\n") {
  rows <- sort(unique(as.integer(rows))); cols <- sort(unique(as.integer(cols)))
  if (!length(rows) || !length(cols)) return(list(text = NULL))
  contiguous <- function(v) v[length(v)] - v[1] == length(v) - 1L
  if (!contiguous(rows) || !contiguous(cols)) return(list(error = "Invalid Copy Selection"))
  cells <- .gui_grid_text(g, g$order[rows])[cols]
  list(text = paste0(do.call(paste, c(cells, sep = "\t")), eol, collapse = ""))
}

# Dragging the result tab (TableTransferHandler): exportToText with a tab, in the grid's sorted order.
.gui_drag_text <- function(g, eol = if (.Platform$OS.type == "windows") "\r\n" else "\n") {
  if (g$kind == "mi") {
    lines <- .write_mi_block_lines(list(title = g$title, table = g$table), delim = "\t", order = g$order)
  } else {
    cells <- .gui_grid_text(g, g$order)
    lines <- c(g$title, paste0(g$header, "\t", collapse = ""),
               if (g$n) paste0(do.call(paste, c(cells, sep = "\t")), "\t"))
  }
  paste0(lines, eol, collapse = "")
}

# A header click (TableSorter.MouseHandler): without Ctrl the other columns are cleared; the column cycles
# none -> ascending -> descending (Shift: the reverse). `sort`: list of c(column, direction) in priority order.
.gui_sort_click <- function(sort, column, shift = FALSE, ctrl = FALSE) {
  cols <- vapply(sort, `[[`, 1L, 1L)
  status <- if (column %in% cols) sort[[match(column, cols)]][[2]] else 0L
  if (!ctrl) sort <- list()
  status <- status + if (shift) -1L else 1L
  status <- (status + 4L) %% 3L - 1L
  sort <- Filter(function(d) d[[1]] != column, sort)
  if (status != 0L) sort[[length(sort) + 1L]] <- c(as.integer(column), as.integer(status))
  sort
}

# Row order for the sorting directives (TableSorter.Row.compareTo; Arrays.sort is stable). Strings compare as Java
# String.compareTo, numbers as Double.compareTo (-0.0 below 0.0, NaN above everything).
.gui_sort_order <- function(g, sort) {
  if (!length(sort) || !g$n) return(seq_len(g$n))
  keys <- lapply(sort, function(d) {
    j <- d[[1]]
    v <- .gui_sort_values(g, j)
    r <- if (is.numeric(v)) .gui_rank_double(v) else match(v, sort(unique(v), method = "radix"))
    if (d[[2]] < 0L) -r else r
  })
  do.call(order, c(unname(keys), list(method = "radix")))
}

# The values a column compares by: doubles for the year columns of an MI table and numeric frame columns, else text.
.gui_sort_values <- function(g, j) {
  if (g$kind == "frame") {
    v <- g$frame[[j]]
    return(if (is.numeric(v)) as.numeric(v) else { v <- as.character(v); v[is.na(v)] <- ""; v })
  }
  t <- g$table
  nl <- ncol(t$labels)
  d <- j - nl - 1L
  u <- match("Units", t$cols)
  if (d >= 1L && !(!is.na(u) && d == u)) return(t$values[, d - (!is.na(u) && d > u)])
  .gui_grid_text(g, seq_len(g$n))[[j]]
}

# Dense ranks in Double.compareTo order.
.gui_rank_double <- function(x) {
  nan <- is.nan(x)
  v <- ifelse(nan, 0, x)
  pos0 <- as.integer(v == 0 & 1 / v > 0)                   # -0.0 before 0.0
  o <- order(nan, v, pos0, method = "radix")
  key <- paste(nan, v, pos0)[o]
  r <- integer(length(x))
  r[o] <- cumsum(c(TRUE, key[-1] != key[-length(key)]))
  r
}

# JTable's Double renderer: NumberFormat.getInstance(), i.e. DecimalFormat "#,##0.###" with HALF_EVEN rounding,
# following JDK 8's DigitList (set, round, shouldRoundUp) on the digits of Double.toString (.table_number_text).
# Checked against JDK 1.8.0_442 on 100,057 doubles. Assumes the shortest digits; JDK 8 prints non-shortest digits
# for a few doubles.
.gui_number_format <- function(x) {
  x <- as.numeric(x)
  out <- character(length(x))
  nan <- is.nan(x); inf <- is.infinite(x); na <- is.na(x) & !nan
  # DecimalFormatSymbols' NaN (U+FFFD) and infinity (U+221E) in JDK 8, written by code point to keep the file ASCII
  out[nan] <- intToUtf8(0xFFFDL)
  out[inf] <- ifelse(x[inf] > 0, intToUtf8(0x221EL), paste0("-", intToUtf8(0x221EL)))
  ok <- which(!nan & !inf & !na)
  if (!length(ok)) return(out)
  v <- x[ok]
  neg <- v < 0 | (v == 0 & 1 / v < 0)
  a <- abs(v)
  s <- .table_number_text(a, "java")
  has_e <- grepl("E", s, fixed = TRUE)
  mant <- sub("E.*$", "", s)
  ex <- integer(length(s))
  ex[has_e] <- as.integer(sub("^.*E", "", s[has_e]))
  ip <- sub("\\..*$", "", mant)
  all <- paste0(ip, sub("^[^.]*\\.?", "", mant))
  d <- sub("^0+", "", all)                                  # digits from the first non-zero one (DigitList.set)
  zero <- d == ""
  at <- nchar(ip) - (nchar(all) - nchar(d)) + ex            # decimalAt
  zero <- zero | -at > 3L                                   # underflow to zero
  e3 <- which(!zero & at == -3L)                            # 0.000x: rounds to one unit of the last place, or zero
  if (length(e3)) {
    up <- .gui_round_up(d[e3], 0L, a[e3])
    d[e3[up]] <- "1"; at[e3[up]] <- -2L
    zero[e3[!up]] <- TRUE
  }
  main <- which(!zero & at > -3L)
  main <- setdiff(main, e3)
  if (length(main)) {
    dm <- sub("0+$", "", d[main])                           # eliminate trailing zeros, then round(3 + decimalAt)
    m <- 3L + at[main]
    r <- which(m < nchar(dm))
    if (length(r)) {
      up <- .gui_round_up(dm[r], m[r], a[main[r]])
      tr <- substr(dm[r], 1L, m[r])
      nines <- nchar(tr) - nchar(sub("9+$", "", tr))
      all9 <- up & nines == nchar(tr)
      inc <- up & !all9
      k <- nchar(tr[inc]) - nines[inc]
      tr[inc] <- paste0(substr(tr[inc], 1L, k - 1L), as.integer(substr(tr[inc], k, k)) + 1L)
      tr[all9] <- "1"
      at[main[r][all9]] <- at[main[r][all9]] + 1L
      dm[r] <- sub("0+$", "", tr)
    }
    d[main] <- dm
  }
  res <- rep("0", length(v))
  live <- which(!zero)
  if (length(live)) res[live] <- .gui_layout_digits(d[live], at[live])
  out[ok] <- paste0(ifelse(neg, "-", ""), res)
  out
}

# DigitList.shouldRoundUp for HALF_EVEN at digit index `m` (0-based) of the digit strings `d` (JDK 8): above 5 rounds
# up; a 5 followed by more digits rounds up; a final 5 is a tie decided by how the digits relate to the exact binary
# value `a` (FloatingDecimal's flags): exact -> to even, digits above the value -> down, below -> up.
.gui_round_up <- function(d, m, a) {
  n <- nchar(d)
  m <- rep_len(as.integer(m), length(d))
  c <- as.integer(substr(d, m + 1L, m + 1L))
  up <- c > 5L | (c == 5L & m < n - 1L)
  tie <- which(c == 5L & m == n - 1L)
  if (length(tie)) {
    cmp <- .gui_compare_exact(d[tie], a[tie])
    odd <- m[tie] > 0L & as.integer(substr(d[tie], m[tie], m[tie])) %% 2L == 1L
    up[tie] <- ifelse(cmp > 0L, FALSE, ifelse(cmp < 0L, TRUE, odd %in% TRUE))
  }
  up
}

# Compare the digits `d` of the doubles `a` with their exact values: 1 when the digits are above, 0 equal, -1 below.
# Only ties reach here, and a tie is always on the 4th decimal (index 3 + decimalAt), so the digits are the integer
# part followed by exactly 4 fraction digits, and both sides share the integer part (|digits - a| < half an ulp, and
# the fraction .xxx5 is at least 0.0005 from an integer while that half ulp is below 0.0003 up to 1e13). sprintf
# prints the exact binary expansion, which needs at most 63 fraction digits for a >= 0.0005.
.gui_compare_exact <- function(d, a) {
  d4 <- as.integer(substr(paste0("000", d), nchar(d), nchar(d) + 3L))
  ef <- sub("^[^.]*\\.", "", sprintf("%.70f", a))
  e4 <- as.integer(substr(ef, 1L, 4L))
  rest <- grepl("[1-9]", substr(ef, 5L, 70L))
  ifelse(d4 > e4, 1L, ifelse(d4 < e4, -1L, ifelse(rest, -1L, 0L)))
}

# Fixed-point layout with grouping (DecimalFormat.subformat): the integer digits (at least one) with "," every 3,
# then the fraction digits, if any.
.gui_layout_digits <- function(d, at) {
  n <- nchar(d)
  ip <- ifelse(at > 0L, paste0(substr(d, 1L, pmin(at, n)), strrep("0", pmax(0L, at - n))), "0")
  fp <- ifelse(n > at, paste0(strrep("0", pmax(0L, -at)), substr(d, pmax(at, 0L) + 1L, n)), "")
  ip <- gsub("(?<=\\d)(?=(\\d{3})+$)", ",", ip, perl = TRUE)
  ifelse(nzchar(fp), paste0(ip, ".", fp), ip)
}
