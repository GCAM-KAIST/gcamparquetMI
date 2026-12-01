# ModelInterface batch CSV: writer (BaseTableModel.exportToText, BatchWindow.doCsvOutput), reader, batch runner
# and comparison with a CSV written by ModelInterface.

# One entry of a ModelInterface properties file (Java XML properties); NA when absent.
.write_mi_property <- function(file, key) {
  if (!file.exists(file)) return(NA_character_)
  e <- xml2::xml_find_all(xml2::read_xml(file), "//entry")
  k <- match(key, xml2::xml_attr(e, "key"))
  if (is.na(k)) NA_character_ else xml2::xml_text(e[[k]])
}

# Cells of one batch CSV line (quotes respected; the trailing comma gives no cell).
.write_mi_cells <- function(line) {
  x <- scan(text = line, what = "", sep = ",", quote = "\"", quiet = TRUE, na.strings = character(),
            allowEscapes = FALSE, strip.white = FALSE)
  if (length(x) && x[length(x)] == "" && endsWith(line, ",")) x <- x[-length(x)]
  x
}

# Java number text to doubles, correctly rounded (arrow's parser); NA where the text is not a number.
.write_mi_parse_double <- function(s) {
  out <- rep(NA_real_, length(s))
  sp <- s %in% c("NaN", "Infinity", "-Infinity")
  out[sp] <- c(NaN, Inf, -Inf)[match(s[sp], c("NaN", "Infinity", "-Infinity"))]
  num <- !sp & grepl("^-?[0-9]+(\\.[0-9]+)?(E-?[0-9]+)?$", s)
  if (any(num)) out[num] <- arrow::Array$create(s[num])$cast(arrow::float64())$as_vector()
  out
}

# Cell text of the table rows `idx` (getValueAt(...).toString()), one vector per column in the table's column order:
# the labels, the axis column, then the year columns with Units at its TreeSet position. A missing unit is the
# Double 0.0. Attribute "number": which columns hold number text. Shared by the CSV writer and the GUI grid.
.write_mi_row_cells <- function(t, idx) {
  labs <- lapply(seq_len(ncol(t$labels)), function(j) t$labels[idx, j])
  num <- matrix(.table_number_text(as.vector(t$values[idx, , drop = FALSE]), "java"), nrow = length(idx))
  data_cols <- lapply(seq_len(ncol(num)), function(j) num[, j])
  u <- if (is.null(t$cols)) length(data_cols) + 1L else match("Units", t$cols)   # Units in TreeSet order
  units <- t$units[idx]
  data_cols <- append(data_cols, list(ifelse(is.na(units), "0.0", units)), after = u - 1L)
  out <- c(labs, list(t$node[idx]), data_cols)
  number <- rep(FALSE, length(out))
  number[length(labs) + 1L + setdiff(seq_along(data_cols), u)] <- TRUE
  structure(out, number = number)
}

# Lines of one block, as exportToText writes them (BaseTableModel.java:664-702). The batch CSV uses delimiter ","
# and the table order; the GUI's tab drag uses "\t" and the grid's sorted order (`order`, model rows in view order).
.write_mi_block_lines <- function(b, delim = ",", order = NULL) {
  if (!is.null(b$error)) return(paste0(b$title, " had error: ", b$error))
  t <- b$table
  q <- function(v) ifelse(grepl(delim, v, fixed = TRUE), paste0("\"", v, "\""), v)
  if (inherits(t, "gpq_mi_multi")) {
    # MultiTableModel.exportToText (:681-711): "<title> Comments: <comments> (N Tables)" ("(1 Table)" for one or
    # none), then per sub-table its label line and its own table text. `order`: one element per sub-table.
    # Attributes for gpq_compare_mi: which lines are data rows, and the header line.
    n <- length(t$tables)
    out <- q(paste0(b$title, " Comments: ", if (is.na(t$comments)) "None" else t$comments,
                    if (n > 1L) paste0(" (", n, " Tables)") else " (1 Table)"))
    rows <- FALSE; head <- NA_integer_
    for (k in seq_len(n)) {
      sub <- .write_mi_block_lines(list(title = b$title, table = t$tables[[k]]), delim, order[[k]])
      if (is.na(head)) head <- length(out) + 3L
      out <- c(out, q(t$tables[[k]]$label), sub)
      rows <- c(rows, FALSE, FALSE, FALSE, rep(TRUE, length(sub) - 2L))
    }
    return(structure(out, rows = rows, header = head))
  }
  cols <- t$header
  is_global <- !("region" %in% cols)
  ins <- function(cells, what) {
    if (is_global && length(cells) >= 2L) c(cells[1], what, cells[-1]) else cells
  }
  title <- q(b$title)
  head <- paste0(paste0(ins(q(cols), "region"), delim), collapse = "")
  n <- length(t$node)
  if (!n) return(c(title, head))
  # text columns are quoted when they hold the delimiter; number text never does. Rows are built in chunks to keep
  # the peak memory of large tables low.
  rows <- character(n)
  chunk <- 20000L
  for (s in seq.int(1L, n, by = chunk)) {
    idx <- s:min(n, s + chunk - 1L)
    parts <- .write_mi_row_cells(t, if (is.null(order)) idx else order[idx])
    text <- which(!attr(parts, "number"))
    parts[text] <- lapply(parts[text], q)
    if (is_global && length(parts) >= 2L) parts <- c(parts[1], list("Global"), parts[-1])
    rows[idx] <- paste0(do.call(paste, c(unclass(parts), sep = delim)), delim)
  }
  c(title, head, rows)
}

#' Write ModelInterface's batch CSV
#'
#' @param x A `gpq_mi_result` from [gpq_query()] or [gpq_batch()].
#' @param file Output file.
#' @param eol Line ending; `NULL` uses ModelInterface's on this platform (`"\r\n"` on Windows).
#' @return `file`, invisibly.
#' @export
gpq_write_mi_csv <- function(x, file, eol = NULL) {
  stopifnot(inherits(x, "gpq_mi_result"))
  eol <- eol %||% if (.Platform$OS.type == "windows") "\r\n" else "\n"
  con <- file(file, open = "wb")
  on.exit(close(con))
  for (b in x) {                                   # one block at a time
    lines <- .write_mi_block_lines(b)
    writeBin(charToRaw(enc2utf8(paste0(paste(lines, collapse = eol), eol))), con)
  }
  invisible(file)
}

#' Read a ModelInterface batch CSV as lines
#'
#' @param file A CSV written by ModelInterface's batch mode.
#' @param encoding Its encoding (ModelInterface writes the platform encoding, MS949 on Korean Windows).
#' @return A character vector of lines.
#' @export
gpq_read_mi_csv <- function(file, encoding = "MS949") {
  if (toupper(encoding) == "MS949") encoding <- "CP949"   # the name iconv knows on Windows
  raw <- readBin(file, "raw", file.size(file))
  txt <- rawToChar(raw)
  if (!toupper(encoding) %in% c("UTF-8", "UTF8")) txt <- iconv(txt, from = encoding, to = "UTF-8")
  lines <- strsplit(txt, "\r?\n")[[1]]
  lines
}

#' Run a ModelInterface batch file on a store
#'
#' Reads a ModelInterface batch command file (`<ModelInterfaceBatch>`) or a bare query file (`<queries>` of
#' `<aQuery>`), runs every query the way ModelInterface's batch mode does, and optionally writes its CSV.
#'
#' @param file The batch command file or query file.
#' @param db A store (`gpq_db` or path). `NULL` uses the batch file's `xmldbLocation`.
#' @param out Output CSV; `NULL` writes nothing. The batch file's own `outFile` is never used, because it is
#'   ModelInterface's reference output and must not be overwritten.
#' @param eol Line ending for the CSV.
#' @param properties ModelInterface properties (see [gpq_query()]).
#' @return A `gpq_mi_result`, invisibly when written.
#' @export
gpq_batch <- function(file, db = NULL, out = NULL, eol = NULL, properties = NULL) {
  doc <- xml2::read_xml(file)
  root <- xml2::xml_name(xml2::xml_root(doc))
  base <- dirname(normalizePath(file, winslash = "/"))
  scen <- NULL
  split_runs <- FALSE
  if (root == "ModelInterfaceBatch") {
    cmd <- xml2::xml_find_first(doc, "//command[@name='XMLDB Batch File']")
    txt <- function(x) {
      n <- xml2::xml_find_first(cmd, x)
      if (inherits(n, "xml_missing")) NA_character_ else xml2::xml_text(n)
    }
    qf <- txt("queryFile"); dbl <- txt("xmldbLocation"); sr <- txt("batchQuerySplitRunsInDifferentSheets")
    sn <- xml2::xml_find_all(cmd, "scenario")
    if (length(sn)) scen <- data.frame(name = xml2::xml_attr(sn, "name"), date = xml2::xml_attr(sn, "date"))
    abs_or <- function(p) if (is.na(p)) NA_character_ else if (grepl("^([A-Za-z]:)?[/\\\\]", p)) p else file.path(base, p)
    inline <- xml2::xml_find_first(cmd, "queries")
    has_inline <- !inherits(inline, "xml_missing")
    if (!is.na(qf) && has_inline) stop("Setting both a queryFile and inline queries is not allowed.")
    if (is.na(qf) && !has_inline) stop("Not enough information provided to run batch query.")
    qroot <- if (has_inline) inline else xml2::xml_root(xml2::read_xml(abs_or(qf)))
    # outFile is never used as the default: it holds ModelInterface's own output (a reference)
    if (is.null(db)) db <- abs_or(dbl)
    # split runs: the command's flag, else the properties file's (DbViewer.java:1819, 1844-1845)
    if (is.na(sr) && is.character(properties)) sr <- .write_mi_property(properties, "batchQuerySplitRunsInDifferentSheets")
    split_runs <- identical(tolower(sr), "true")
  } else {
    qroot <- xml2::xml_root(doc)
  }
  if (!inherits(db, "gpq_db")) db <- gpq_open(db)
  sc <- db$scenarios
  # Scenarios: none given -> the last scenario item; a name with no date -> the last item of that name
  # (DbViewer.java:1872-1888, ScenarioListItem.findClosestScenario). .evaluate_block then reads every document
  # with the chosen (name, date), as MI's filter does.
  picked <- if (is.null(scen)) nrow(sc) else unlist(lapply(seq_len(nrow(scen)), function(k) {
    dt <- scen$date[k]
    if (!is.na(dt) && dt == "") dt <- NA_character_
    hit <- which(sc$name == scen$name[k] & (is.na(dt) | sc$date == dt))
    if (length(hit)) hit[length(hit)] else integer()
  }))
  if (!length(picked)) stop("Could not find scenarios to run. ModelInterface writes no CSV for this batch.")
  runs <- if (split_runs) as.list(picked) else list(picked)
  all_regions <- .evaluate_all_regions(db)
  aq <- xml2::xml_find_all(qroot, "./aQuery")
  if (!length(aq)) stop("Could not find queries to run. ModelInterface writes no CSV for this batch.")
  # Each aQuery: its regions, and the LAST child element that constructs as a query (BatchWindow.java:321-347).
  items <- lapply(aq, function(a) {
    kids <- xml2::xml_children(a)
    nm <- xml2::xml_name(kids)
    regions <- xml2::xml_attr(kids[nm == "region"], "name", default = "")
    is_all <- any(nm == "all-regions")
    spec <- NULL; xml <- NA_character_
    for (q in kids[!nm %in% c("region", "all-regions")]) {
      s <- .catalogue_spec_node(q)
      if (isTRUE(s$constructs)) { spec <- s; xml <- as.character(q) }
    }
    glob <- "Global" %in% regions
    regions <- setdiff(regions, "Global")
    if (is_all) { regions <- all_regions; glob <- FALSE }
    list(spec = spec, xml = xml, sets = c(if (length(regions)) list(regions), if (glob) list("Global")))
  })
  if (any(vapply(items, function(it) !length(it$sets), logical(1)))) {
    stop("An aQuery has no region to run. ModelInterface writes no CSV for this batch.")
  }
  if (any(vapply(items, function(it) is.null(it$spec), logical(1)))) {
    stop("An aQuery holds no query that ModelInterface can read. ModelInterface writes no CSV for this batch.")
  }
  blocks <- list()
  for (run in runs) for (it in items) {           # split runs: scenario outer, queries inner (BatchWindow.java:307)
    spec <- it$spec
    kind <- .catalogue_classify(spec$xpath)$kind
    recipe <- if (kind == "calculated") {
      tryCatch(.recipes_for(it$xml, spec), gpq_error_calculated_query = function(e) NULL)
    }
    for (rs in it$sets) {
      if (kind == "calculated" && !is.null(recipe)) {
        blocks[[length(blocks) + 1L]] <- tryCatch(
          .recipes_block(db, run, spec, rs, recipe, properties, tidy = FALSE),
          gpq_error_unsupported_query = function(e) list(title = spec$title, regions = rs, table = NULL,
                                                         error = conditionMessage(e), unsupported = TRUE,
                                                         group = isTRUE(spec$group)))
        next
      }
      if (kind == "calculated") {
        blocks[[length(blocks) + 1L]] <- list(title = spec$title, regions = rs, table = NULL,
                                              error = "calculated query: not run by the engine", calculated = TRUE,
                                              group = isTRUE(spec$group))
        next
      }
      blocks[[length(blocks) + 1L]] <- tryCatch(
        .evaluate_block(db, run, spec, rs, spec$title, properties, tidy = FALSE),
        gpq_error_unsupported_query = function(e) list(title = spec$title, regions = rs, table = NULL,
                                                       error = conditionMessage(e), unsupported = TRUE,
                                                       group = isTRUE(spec$group)))
    }
  }
  res <- structure(blocks, class = "gpq_mi_result", store = db$path,
                   document_ids = db$scenarios$document_id[.evaluate_expand_docs(sc, picked)])
  if (!is.null(out)) {
    gpq_write_mi_csv(res, out, eol = eol)
    return(invisible(res))
  }
  res
}

#' Compare results with a CSV written by ModelInterface
#'
#' Compares block by block, in order: the block's lines must be byte-identical; numeric cells that differ are
#' also compared as doubles (0 ULP is required).
#'
#' @param x A `gpq_mi_result` (from [gpq_batch()] on the same batch file).
#' @param file ModelInterface's CSV (or its lines, from [gpq_read_mi_csv()]).
#' @param properties Not used yet (the properties must already have been given to [gpq_batch()]).
#' @param encoding Encoding of `file`.
#' @return A data frame with one row per block: `block`, `title`, `status` (`"identical"`; `"identical (JDK 8
#'   digits)"`, where the only differences are number texts of the same double; `"differs"`; `"not run"`;
#'   `"not found in MI CSV"`), `lines`, `differing_lines`, `first_difference`, `provenance` (`"recipe:<id>@<version>"`
#'   for a block computed by a recipe, else `NA`).
#' @export
gpq_compare_mi <- function(x, file, properties = NULL, encoding = "MS949") {
  mi <- if (length(file) > 1L) file else gpq_read_mi_csv(file, encoding)   # a file, or its lines
  # MI block starts: each block begins with its (quoted) title line or "<title> had error: ...". A group query's
  # block (MultiTableModel.exportToText, :681-701) begins with "<title> Comments: ... (N Tables)", quoted as a whole
  # when it holds a comma; its sub-tables repeat the bare title, so the bare title never starts a group block.
  starts <- integer(length(x))
  pos <- 1L
  for (k in seq_along(x)) {
    t <- x[[k]]$title
    rest <- mi[pos:length(mi)]
    head_hit <- if (isTRUE(x[[k]]$group)) {
      startsWith(rest, paste0(t, " Comments: ")) | startsWith(rest, paste0("\"", t, " Comments: "))
    } else {
      rest == if (grepl(",", t, fixed = TRUE)) paste0("\"", t, "\"") else t
    }
    w <- which(head_hit | startsWith(rest, paste0(t, " had error: ")))
    rm(rest)
    starts[k] <- if (length(w)) pos + w[1] - 1L else NA_integer_
    if (!is.na(starts[k])) pos <- starts[k] + 1L
  }
  # A block ends just before the next block of MI's CSV, found from the CSV's own layout, so that blocks x does not
  # hold (a batch with fewer queries than the CSV) are never counted as part of the block before them.
  bs <- .write_mi_block_starts(mi)
  ends <- vapply(starts, function(s) {
    if (is.na(s)) return(NA_integer_)
    nx <- bs[bs > s]
    if (length(nx)) nx[1] - 1L else length(mi)
  }, integer(1))
  out <- vector("list", length(x))
  for (k in seq_along(x)) {
    b <- x[[k]]
    if (isTRUE(b$calculated) || isTRUE(b$unsupported) || is.na(starts[k])) {   # a recipe block is compared
      out[[k]] <- data.frame(block = k, title = b$title,
                             status = if (is.na(starts[k])) "not found in MI CSV" else "not run",
                             lines = NA_integer_, differing_lines = NA_integer_, first_difference = NA_character_,
                             provenance = b$provenance %||% NA_character_)
      next
    }
    ours <- .write_mi_block_lines(b)
    theirs <- mi[starts[k]:ends[k]]
    n <- max(length(ours), length(theirs))
    o2 <- ours; t2 <- theirs
    length(o2) <- n; length(t2) <- n
    diff <- which(is.na(o2) | is.na(t2) | o2 != t2)
    status <- if (length(diff)) "differs" else "identical"
    if (length(diff) && length(ours) == length(theirs)) {
      # Lines that differ only in number text are checked as doubles: JDK 8 sometimes prints non-shortest digits
      # for the same double. 0 ULP is required.
      # Only year-value cells of data rows qualify (never the title, header, labels or Units), only in E notation
      # with the same exponent on both sides (JDK 8 differs in the mantissa digits only), and the doubles must
      # be identical bit for bit (so -0.0 and 0.0 differ).
      # a group block: the shared header of its sub-tables, and only their data rows
      h <- .write_mi_cells(ours[attr(ours, "header") %||% 2L])
      is_row <- attr(ours, "rows") %||% (seq_along(ours) > 2L)
      num_cols <- which(h %in% setdiff(b$table$cols %||% character(), "Units"))
      same_double <- vapply(diff, function(i) {
        if (!is_row[i]) return(FALSE)
        a <- .write_mi_cells(o2[i]); m <- .write_mi_cells(t2[i])
        if (length(a) != length(m)) return(FALSE)
        d <- which(a != m)
        if (!length(d) || !all(d %in% num_cols)) return(FALSE)
        if (!all(grepl("E", a[d], fixed = TRUE) & grepl("E", m[d], fixed = TRUE))) return(FALSE)
        if (!all(sub("^[^E]*E", "", a[d]) == sub("^[^E]*E", "", m[d]))) return(FALSE)
        da <- .write_mi_parse_double(a[d]); dm <- .write_mi_parse_double(m[d])
        !anyNA(da) && !anyNA(dm) &&
          all(vapply(seq_along(d), function(j) identical(da[j], dm[j], num.eq = FALSE), logical(1)))
      }, logical(1))
      if (all(same_double)) status <- "identical (JDK 8 digits)"
    }
    out[[k]] <- data.frame(block = k, title = b$title, status = status,
                           lines = length(theirs), differing_lines = length(diff),
                           first_difference = if (length(diff)) sprintf("line %d of %d/%d: ours [%s] | MI [%s]", diff[1],
                                                                        length(ours), length(theirs),
                                                                        substr(o2[diff[1]], 1, 300),
                                                                        substr(t2[diff[1]], 1, 300)) else NA_character_,
                           provenance = b$provenance %||% NA_character_)
  }
  do.call(rbind, out)
}

# Lines of ModelInterface's batch CSV that start a block. Blocks follow each other with no separator line: a table
# block is its title line, then the column header (which starts with "scenario,"), then the data rows (which start
# with the quoted scenario label); a failed query is one "<title> had error: ..." line; a group query's block starts
# with "<title> Comments: ... (N Tables)", or "(1 Table)". A data row never starts a block.
.write_mi_block_starts <- function(mi) {
  hdr <- startsWith(mi, "scenario,")
  title <- !hdr & c(hdr[-1], FALSE)
  err <- !startsWith(mi, "\"") & grepl(" had error: ", mi, fixed = TRUE)
  err <- err | (startsWith(mi, "\"") & grepl("^\"[^\"]* had error: ", mi))
  grp <- grepl(" Comments: .*\\([0-9]+ Tables?\\)\"?$", mi)        # "(1 Table)" when one table
  which(title | err | grp)
}

# The ModelInterface batch command file in the CSV's folder whose outFile names that CSV; NULL when there is none.
.write_mi_find_batch <- function(mi_csv) {
  dir <- dirname(normalizePath(mi_csv, winslash = "/", mustWork = TRUE))
  for (f in list.files(dir, pattern = "[.]xml$", full.names = TRUE)) {
    d <- tryCatch(xml2::read_xml(f), error = function(e) NULL)
    if (is.null(d) || xml2::xml_name(xml2::xml_root(d)) != "ModelInterfaceBatch") next
    of <- xml2::xml_text(xml2::xml_find_first(d, "//outFile"))
    if (!is.na(of) && basename(of) == basename(mi_csv)) return(f)
  }
  NULL
}

#' Equivalence report against a ModelInterface batch run
#'
#' Finds the ModelInterface batch command file that wrote `mi_csv` (in the same folder), runs the same batch on
#' the store, and compares every block with ModelInterface's CSV.
#'
#' @param db A store (`gpq_db` or path).
#' @param mi_csv The CSV ModelInterface wrote.
#' @param out A folder for the report files (`equivalence.csv`, `equivalence.txt`, and the engine's own CSV).
#' @param properties The ModelInterface properties used for that run (see [gpq_query()]); `NULL` looks for a
#'   `model_interface.properties` next to the CSV, else uses ModelInterface's built-in defaults.
#' @return The per-block comparison (a data frame), invisibly.
#' @export
gpq_equivalence_report <- function(db, mi_csv, out, properties = NULL) {
  dir <- dirname(normalizePath(mi_csv, winslash = "/", mustWork = TRUE))
  batch <- .write_mi_find_batch(mi_csv)
  if (is.null(batch)) stop("No ModelInterface batch file in ", dir, " writes ", basename(mi_csv), ".")
  if (is.null(properties) && file.exists(file.path(dir, "model_interface.properties"))) {
    properties <- file.path(dir, "model_interface.properties")
  }
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  t0 <- Sys.time()
  res <- gpq_batch(batch, db = db, out = NULL, properties = properties)
  el <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  gpq_write_mi_csv(res, file.path(out, "engine.csv"))
  cmp <- gpq_compare_mi(res, mi_csv)
  utils::write.csv(cmp, file.path(out, "equivalence.csv"), row.names = FALSE, fileEncoding = "UTF-8")
  tab <- table(cmp$status)
  txt <- c(sprintf("Store: %s", if (inherits(db, "gpq_db")) db$path else db),
           sprintf("ModelInterface CSV: %s (batch file %s)", mi_csv, basename(batch)),
           sprintf("Blocks: %d; engine time %.1f s", nrow(cmp), el),
           sprintf("  %s: %d", names(tab), as.integer(tab)))
  writeLines(txt, file.path(out, "equivalence.txt"))
  invisible(cmp)
}
