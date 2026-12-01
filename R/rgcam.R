# rgcam drop-in: a connection class served from a Parquet store, and rgcam mode of the engine.
# rgcam's runQuery() runs ModelInterface's RunMIQuery (the QueryRow labelling path, QueryGenerator.java:893-999 and
# RunMIQuery.java:120-197), writes its records as CSV, reads them back with readr and post-processes them. The
# same steps are reproduced here; the post-processing calls readr, dplyr, stringr and lubridate, as rgcam does.

#' Connect rgcam to a Parquet store
#'
#' A replacement for `rgcam::localDBConn()` with the same arguments. The returned connection works with
#' `rgcam::addScenario()`, `rgcam::runQuery()` and `rgcam::listScenariosInDB()`; no Java is started.
#'
#' @param dbPath Folder that holds the database (or its store).
#' @param dbFile Database name: the BaseX folder name or the store folder name.
#' @param miclasspath Ignored (no Java is used); kept for compatibility.
#' @param migabble As in rgcam: `TRUE` reads results with `readr::cols()` (quiet column guessing).
#' @param validatedb As in rgcam: list the scenarios when connecting.
#' @param maxMemory Kept for compatibility; not used as a Java heap.
#' @return An object of class `parquetDBConn`.
#' @export
gpq_conn <- function(dbPath, dbFile, miclasspath = NULL, migabble = TRUE, validatedb = TRUE, maxMemory = "4g") {
  .rgcam_need()
  db <- gpq_open(file.path(dbPath, dbFile))
  conn <- structure(list(db = db, miclasspath = miclasspath, dbPath = normalizePath(dbPath, mustWork = FALSE),
                         dbFile = dbFile, migabble = migabble, maxMemory = maxMemory),
                    class = "parquetDBConn")
  if (validatedb) {
    dbscen <- listScenariosInDB.parquetDBConn(conn)
    if (nrow(dbscen) == 0) stop("Database does not exist or is invalid: ", file.path(dbPath, dbFile))
    message("Database scenarios:  ", paste(dbscen$name, collapse = ", "))
  }
  conn
}

#' @export
print.parquetDBConn <- function(x, ...) {
  cat("<parquetDBConn>", file.path(x$dbPath, x$dbFile), "\n")
  print(x$db)
  invisible(x)
}

.rgcam_need <- function() {
  pk <- c("readr", "dplyr", "stringr", "lubridate", "tibble")
  miss <- pk[!vapply(pk, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) stop("rgcam mode needs these packages: ", paste(miss, collapse = ", "))
}

#' rgcam methods for a Parquet connection
#'
#' @param dbConn A `parquetDBConn` from [gpq_conn()].
#' @param query Query XML (one query element), as rgcam passes it.
#' @param scenarios,regions,warn.empty As in `rgcam::runQuery()`.
#' @name parquetDBConn-methods
#' @return As rgcam's methods for `localDBConn`.
NULL

#' @rdname parquetDBConn-methods
#' @exportS3Method rgcam::listScenariosInDB
listScenariosInDB.parquetDBConn <- function(dbConn) {
  db <- dbConn$db
  ver <- vapply(seq_len(nrow(db$scenarios)), function(i) {
    v <- .store_nodes(db, i, "model-version", columns = c("id", "depth", "text", "value"))
    v <- v[depth == 1L]
    if (nrow(v)) .evaluate_text_value(v)[1] else ""
  }, "")
  recs <- data.frame(name = db$scenarios$name, date = db$scenarios$date, version = ver)
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp))
  .rgcam_write_csv(c("name", "date", "version"), as.matrix(recs), tmp)
  result <- readr::read_csv(tmp, col_types = readr::cols(name = readr::col_character(),
                                                         date = readr::col_character(),
                                                         version = readr::col_character()))
  if (nrow(result) > 0) result <- dplyr::mutate(result, fqName = paste(name, date, sep = " "))
  result
}

#' @rdname parquetDBConn-methods
#' @exportS3Method rgcam::runQuery
runQuery.parquetDBConn <- function(dbConn, query, scenarios = NULL, regions = NULL, warn.empty = TRUE) {
  .rgcam_run(dbConn$db, query, scenarios, regions, warn.empty, migabble = dbConn$migabble)
}

# runQuery.localDBConn's steps on a store: normalise the query text, RunMIQuery's records, CSV, readr, post.
.rgcam_run <- function(db, query, scenarios = NULL, regions = NULL, warn.empty = TRUE, migabble = TRUE) {
  .rgcam_need()
  query <- gsub("\n", "", query)
  query <- gsub("\\s+", " ", query)
  # A calculated query (XQuery run function) runs only through the recipe registered for its exact text.
  spec <- .evaluate_spec(query)
  recipe <- NULL
  if (.catalogue_classify(spec$xpath)$kind == "calculated") {
    recipe <- .recipes_find(query)
    if (is.null(recipe)) {
      .gpq_abort("gpq_error_calculated_query",
                 sprintf("The query '%s' is a calculated query: not run by the engine, and no recipe is registered for this definition (SHA-256 %s).",
                         spec$title, .recipes_hash(query)), query = spec$title)
    }
  }
  # When MI throws (no scenario found, NullPointerException, ArrayIndexOutOfBounds, ...), BaseX's run fails, rgcam
  # reads the empty output file and returns its empty table with a warning (rgcam runQuery.localDBConn).
  rec <- tryCatch(if (is.null(recipe)) .rgcam_records(db, query, scenarios, regions) else
                    .recipes_rgcam_records(db, recipe, spec, scenarios, regions),
                  gpq_error_mi_query = function(e) list(names = character(), records = matrix(character(), 0, 0)))
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp))
  .rgcam_write_csv(rec$names, rec$records, tmp)
  col_spec <- if (isTRUE(migabble)) readr::cols() else NULL
  results <- readr::read_csv(tmp, col_types = col_spec)
  out <- .rgcam_post(results, query, scenarios, regions, warn.empty)
  if (!is.null(recipe)) attr(out, "provenance") <- .recipes_provenance(recipe)
  out
}

# CSV as BaseX writes it (header line; a field is quoted when it holds a comma, a quote or a line break).
# The few cells that need quotes are quoted here; data.table::fwrite then writes every cell as it is.
.rgcam_write_csv <- function(names, records, file) {
  q <- function(v) {
    k <- which(grepl("[\",\r\n]", v))
    if (length(k)) v[k] <- paste0("\"", gsub("\"", "\"\"", v[k], fixed = TRUE), "\"")
    v
  }
  if (length(names) && length(records) && nrow(records) && ncol(records) == length(names)) {
    cells <- records
    cells[] <- q(enc2utf8(cells))
    dt <- as.data.table(cells)
    setnames(dt, q(enc2utf8(names)))
    fwrite(dt, file, quote = FALSE, sep = ",", eol = "\n", na = "NA", bom = FALSE)
    return(invisible(file))
  }
  lines <- paste(q(names), collapse = ",")
  if (length(records) && nrow(records)) {
    cells <- records
    cells[] <- q(cells)
    lines <- c(lines, do.call(paste, c(lapply(seq_len(ncol(cells)), function(j) cells[, j]), sep = ",")))
  }
  if (!length(names)) lines <- character()
  con <- file(file, open = "wb")
  on.exit(close(con))
  if (length(lines)) writeBin(charToRaw(enc2utf8(paste0(paste(lines, collapse = "\n"), "\n"))), con)
  invisible(file)
}

# rgcam's group_by_at(vars(-value)) %>% summarize(value = sum(value)) %>% ungroup(), with the same result: each
# group's value is base sum() of its values in arrival order (long double, as dplyr calls it; data.table's GForce
# sum differs in the last bit, so it is switched off), and the groups come out in dplyr 1.1's order (keys
# ascending, character keys in the C locale, NA last).
.rgcam_group_sum <- function(results) {
  keys <- setdiff(names(results), "value")
  dt <- as.data.table(results)
  # group number = rank of the keys in dplyr's order (dense ranks: equal keys share a number)
  g <- frankv(dt, cols = keys, ties.method = "dense", na.last = TRUE)
  G <- max(g)
  cnt <- tabulate(g, G)
  first <- match(seq_len(G), g)
  val <- dt$value[first]                           # sum() of one value is that value
  multi <- which(cnt[g] > 1L)
  if (length(multi)) {
    s <- vapply(split(dt$value[multi], g[multi]), sum, numeric(1))   # base sum(), values in arrival order
    val[as.integer(names(s))] <- unname(s)
  }
  cols <- c(lapply(keys, function(k) dt[[k]][first]), list(val))
  names(cols) <- c(keys, "value")
  tibble::new_tibble(cols, nrow = G)              # a plain tibble, without readr's spec and problems attributes
}

# rgcam's miquery_post and table.cleanup, reproduced with the same packages.
.rgcam_post <- function(results, query, scenarios, regions, warn.empty) {
  value <- NULL
  if (nrow(results) == 0) {
    if (warn.empty) {
      m <- regexec("title=\"([^\"]*)\"", query)
      qtitle <- regmatches(query, m)[[1]][2]
      warning("Query returned empty table:\nquery: ", qtitle, "\nscenarios: ", scenarios, "\nregions: ", regions)
    }
  } else {
    results <- .rgcam_group_sum(results)
  }
  nm <- names(results)
  lccols <- !grepl("^X[0-9]{4}", nm)
  units <- grepl("units", nm, ignore.case = TRUE)
  nm[lccols] <- tolower(nm[lccols])
  nm[units] <- "Units"
  names(results) <- nm
  # rgcam's sep.date and table.scen.trim. The values travel in a list, as in rgcam: a bare `scenario` inside
  # mutate() would be the column itself (data masking), leaving "name,date=..." untrimmed.
  mtx <- stringr::str_split_fixed(results[["scenario"]], ",date=", 2)
  havedate <- mtx[, 2] != ""
  date <- rep(as.POSIXct(NA), length(mtx[, 2]))
  if (any(havedate)) date[havedate] <- lubridate::ydm_hms(mtx[havedate, 2])
  scendate <- list(scenario = mtx[, 1], date = date)
  dplyr::mutate(results, scenario = scendate[["scenario"]], rundate = scendate[["date"]])
}

# The records RunMIQuery returns for one query: list(names = header, records = character matrix).
# The scenario items RunMIQuery picks: the last document when none is named, else findClosestScenario per name
# ("name" or "name date"), in the given order.
.rgcam_pick_docs <- function(sc, scenarios) {
  if (!length(scenarios)) return(if (nrow(sc)) nrow(sc) else integer())
  unlist(lapply(scenarios, function(s) {
    parts <- strsplit(s, " (?=[^ ]+$)", perl = TRUE)[[1]]
    nm <- parts[1]; dt <- if (length(parts) > 1L) parts[2] else NA_character_
    hit <- which(sc$name == nm & (is.na(dt) | sc$date == dt))
    if (length(hit)) hit[length(hit)] else integer()          # findClosestScenario: the last match
  }))
}

.rgcam_records <- function(db, query, scenarios, regions) {
  spec <- .evaluate_spec(query)
  sc <- db$scenarios
  docs <- .rgcam_pick_docs(sc, scenarios)
  if (!length(docs)) .evaluate_mi_error("java.lang.Exception: Could not find scenarios to run.")
  regions <- if (is.null(regions)) character() else as.character(regions)
  is_global <- length(regions) > 0L && regions[1] == "Global"
  complete <- .evaluate_complete_xpath(spec, regions)
  # the filter names each chosen (name, date) once; every document with such a pair is read once, in database
  # order (a repeated scenario argument only repeats an OR term)
  sel <- sc[docs]
  sel <- sel[!duplicated(paste(name, date, sep = "\r"))]
  b <- .evaluate_bind(complete, sel)
  run_docs <- .evaluate_expand_docs(sc, docs)
  collapse <- .evaluate_collapse_list(spec)
  rows <- list()
  for (i in run_docs) {
    env <- .evaluate_env(db, i)
    parts <- lapply(b$branches, function(br) .evaluate_branch(env, br))
    r <- .evaluate_results(parts)
    if (!nrow(r)) next
    if (spec$builder == "costCurveQuery") {
      .gpq_abort("gpq_error_unsupported_query",
                 sprintf("The query '%s' returns cost-curve results, whose labelling is not supported.", spec$title),
                 query = spec$title)
    }
    # a query without axis1 or axis2 fails in MI's labelling (nodeLevel is null)
    if (!isTRUE(spec$valid)) .evaluate_mi_error("java.lang.NullPointerException")
    rows[[length(rows) + 1L]] <- .rgcam_label(env, r, spec, collapse, is_global)
  }
  if (!length(rows)) return(list(names = character(), records = matrix(character(), 0, 0)))
  .rgcam_assemble(.rgcam_bind_labels(rows), spec)
}

# Path fields of separator-led strings ("\001a\001b") as `m` columns; trailing empty fields kept.
.rgcam_fields <- function(x, m) {
  if (m == 0L) return(list())
  f <- tstrsplit(substring(x, 2L), .label_sep, fixed = TRUE, fill = "")
  if (length(f) < m) f <- c(f, rep(list(rep("", length(x))), m - length(f)))
  f
}

.rgcam_count <- function(x) nchar(x) - nchar(gsub(.label_sep, "", x, fixed = TRUE))

# RunMIQuery.buildTable from labelled rows (.rgcam_label, .rgcam_bind_labels): the header from the first row, one
# reused row array.
.rgcam_assemble <- function(lab, spec) {
  dual <- identical(spec$axis1[["key"]], spec$axis2[["key"]])
  ch <- attr(lab, "chains")
  if (is.null(ch)) ch <- list(k = character(), v = character())
  pc <- lab$pchain
  keys1 <- .rgcam_split(paste0(if (is.na(pc[1])) "" else ch$k[pc[1]], lab$ownk[1]))
  header <- c("Units", keys1, "value")
  nh <- length(header)
  # Common case, vectorised: every row has the header's number of path fields, split the same way between its
  # parent's chain and its own piece, no null value and no kept element result; then no row fails and every kept
  # row writes all its cells (nothing is carried over from the row before). Each chain is split once.
  nf <- nh - 2L
  n <- nrow(lab)
  if (nf >= 1L && n && !anyNA(pc)) {
    no <- unique(lab$nown)
    used <- sort(unique(pc))
    cvu <- ch$v[used]
    if (length(no) == 1L && no <= nf && all(.rgcam_count(cvu) == nf - no) &&
        !any(grepl(.rgcam_null, cvu, fixed = TRUE)) && !any(grepl(.rgcam_null, lab$ownv, fixed = TRUE))) {
      cf <- .rgcam_fields(cvu, nf - no)
      of <- .rgcam_fields(lab$ownv, no)
      pi <- match(pc, used)
      keep_c <- if (length(cf)) !Reduce(`|`, lapply(cf, function(x) x == "")) else rep(TRUE, length(used))
      keep <- keep_c[pi]
      if (length(of)) keep <- keep & !Reduce(`|`, lapply(of, function(x) x == ""))
      if (!any(keep & lab$elem %in% TRUE)) {
        rec <- do.call(cbind, c(list(lab$unit), lapply(cf, function(x) x[pi]), of, list(lab$text)))
        return(list(names = header, records = rec[keep, , drop = FALSE]))
      }
    }
  }
  full <- paste0(ifelse(is.na(pc), "", ch$v[pc]), lab$ownv)
  vals <- lapply(full, .rgcam_split)
  out <- matrix(NA_character_, nrow(lab), nh)
  keep <- rep(TRUE, nrow(lab))
  row <- rep(NA_character_, nh)
  for (k in seq_len(nrow(lab))) {
    if (any(vals[[k]] == .rgcam_null)) .evaluate_mi_error("java.lang.NullPointerException")   # a null label value
    v <- c(lab$unit[k], vals[[k]])
    keep[k] <- !any(vals[[k]] == "")             # RunMIQuery's skip rule (an empty label, Units excepted)
    if (length(v) > nh || (length(v) == nh && keep[k])) {
      if (dual) {
        # With axis1 = axis2 a node fills two list positions, and MI's ListIterator early return
        # (QueryGenerator.java:895-903), which can shorten such rows, is not modelled: refuse rather than guess.
        .gpq_abort("gpq_error_unsupported_query",
                   sprintf("The query '%s' has results at several depths below one node matching both axes; rgcam mode does not model this case.",
                           spec$title), query = spec$title)
      }
      .evaluate_mi_error(paste0("java.lang.ArrayIndexOutOfBoundsException: ", nh))
    }
    if (keep[k] && isTRUE(lab$elem[k])) .evaluate_mi_error("java.lang.NullPointerException")   # value of an element
    row[seq_along(v)] <- v                       # RunMIQuery reuses one row array: path cells are written even
    if (keep[k]) row[length(v) + 1L] <- lab$text[k]   # for a skipped record, the value only when it is kept
    out[k, ] <- row
  }
  list(names = header, records = out[keep, , drop = FALSE])
}

# A label value that is null in Java (an absent attribute): RunMIQuery fails on it.
.rgcam_null <- "\002"

# Path fields after the leading separator, keeping trailing empty fields (strsplit drops one).
.rgcam_split <- function(x) {
  if (is.na(x) || x == "") return(character())
  strsplit(paste0(x, .label_sep), .label_sep, fixed = TRUE)[[1]][-1]
}

# QueryRow labelling (QueryGenerator.java:893-999): per result, the labelled ancestors root first, as parallel
# key and value strings; the node-level value is rewritten; a node matching both axes gives the year row first.
.rgcam_label <- function(env, res, spec, collapse, is_global) {
  sk <- .evaluate_skeleton(env)
  anc <- list(); seen <- integer()
  frontier <- unique(res$parent[res$parent >= 0L])
  while (length(frontier)) {
    rows <- sk[list(frontier), on = "id", nomatch = NULL]
    rows <- rows[, .evaluate_cols, with = FALSE]
    anc[[length(anc) + 1L]] <- rows
    seen <- c(seen, rows$id)
    frontier <- setdiff(unique(rows$parent[rows$parent >= 0L]), seen)
  }
  rc <- res[, .evaluate_cols, with = FALSE]
  an <- if (length(anc)) unique(rbindlist(anc, use.names = TRUE), by = "id") else rc[0]
  unit <- res$unit
  unit <- ifelse(is.na(unit), "None Specified", unit)
  text <- .evaluate_text_value(res)
  elem <- if (is.null(res$elem)) FALSE else res$elem %in% TRUE
  if (any(rc$id %in% an$id)) {
    # a result is also an ancestor of another result: one node set, labelled once per node; full paths per row
    nd <- unique(rbindlist(list(an, rc), use.names = TRUE), by = "id")
    ch <- .rgcam_chains(nd, .rgcam_own(nd, spec, collapse, is_global))
    m <- match(res$id, nd$id)
    out <- data.table(pchain = NA_integer_, ownk = ch$k[m], ownv = ch$v[m], nown = .rgcam_count(ch$v[m]),
                      unit = unit, text = text, elem = elem)
    setattr(out, "chains", list(k = character(), v = character()))
    return(out)
  }
  # usual case: each ancestor's chain once; a result row is its parent's chain (pchain) plus its own piece,
  # typically the year
  ch <- .rgcam_chains(an, .rgcam_own(an, spec, collapse, is_global))
  own <- .rgcam_own(rc, spec, collapse, is_global)
  out <- data.table(pchain = match(rc$parent, an$id), ownk = own$k, ownv = own$v, nown = own$n, unit = unit,
                    text = text, elem = elem)
  setattr(out, "chains", ch)
  out
}

# Labelled rows of several documents as one table: chain numbers offset, chains concatenated.
.rgcam_bind_labels <- function(rows) {
  if (length(rows) == 1L) return(rows[[1]])
  off <- 0L; ck <- list(); cv <- list()
  for (k in seq_along(rows)) {
    ch <- attr(rows[[k]], "chains")
    if (off > 0L) rows[[k]] <- copy(rows[[k]])[, pchain := pchain + off]
    ck[[k]] <- ch$k; cv[[k]] <- ch$v
    off <- off + length(ch$k)
  }
  lab <- rbindlist(rows, use.names = TRUE)
  setattr(lab, "chains", list(k = unlist(ck, use.names = FALSE), v = unlist(cv, use.names = FALSE)))
  lab
}

# Each node's own key and value pieces in a QueryRow path: the year (axis 2) and node-level (axis 1) pieces, or the
# node's type and attribute label for any other labelled node. Attribute labels are built only where used.
.rgcam_own <- function(nd, spec, collapse, is_global) {
  n <- nrow(nd)
  k <- character(n); v <- character(n)
  if (!n) return(list(k = k, v = v, n = integer()))
  nl_key <- spec$axis1[["key"]]; nl_attr <- spec$axis1[["attr"]]
  yl_key <- spec$axis2[["key"]]; yl_attr <- spec$axis2[["attr"]]
  type <- fcoalesce(nd$type, nd$tag)
  show <- spec$show_attr
  nmatch <- nl_key == type | nl_key == nd$tag
  ymatch <- yl_key == type | yl_key == nd$tag
  cand <- !nmatch & !ymatch & !(is_global & type == "region") & .label_has_attr(nd) & !type %in% collapse
  need <- which(cand | (nmatch & type %in% names(show)))
  lab <- rep(NA_character_, n)
  for (ty in unique(type[need])) { sel <- need[type[need] == ty]; lab[sel] <- .label_all_attr(nd[sel], show[[ty]]) }
  s <- .label_sep
  ym <- which(ymatch)
  if (length(ym)) {
    yval <- .evaluate_attr(nd[ym], if (is.na(yl_attr)) "year" else yl_attr)
    yval[is.na(yval)] <- .rgcam_null
    k[ym] <- paste0(s, spec$axis2_name)
    v[ym] <- paste0(s, yval)
  }
  nm <- which(nmatch)
  if (length(nm)) {
    nval <- .evaluate_attr(nd[nm], if (is.na(nl_attr)) "name" else nl_attr)
    shown <- type[nm] %in% names(show)
    nval[shown] <- lab[nm][shown]
    nval <- .label_rewrite(spec, type[nm], nval)
    nval[is.na(nval)] <- .rgcam_null             # an absent axis attribute is a Java null
    k[nm] <- paste0(k[nm], s, spec$axis1_name)
    v[nm] <- paste0(v[nm], s, nval)
  }
  tr <- which(cand)
  tr <- tr[!is.na(nd$name[tr]) | lab[tr] != ""]
  if (length(tr)) {
    k[tr] <- paste0(s, type[tr])
    v[tr] <- paste0(s, .label_rewrite(spec, type[tr], lab[tr]))
  }
  pieces <- ymatch + nmatch                        # number of path fields this node contributes
  pieces[tr] <- 1L
  list(k = k, v = v, n = as.integer(pieces))
}

# Key and value chains (root first) of every node of a closed node set, built depth by depth.
.rgcam_chains <- function(nd, own) {
  n <- nrow(nd)
  ck <- character(n); cv <- character(n)
  pos <- match(nd$parent, nd$id)
  for (d in sort(unique(nd$depth))) {
    idx <- which(nd$depth == d)
    p <- pos[idx]
    ck[idx] <- paste0(ifelse(is.na(p), "", ck[p]), own$k[idx])
    cv[idx] <- paste0(ifelse(is.na(p), "", cv[p]), own$v[idx])
  }
  list(k = ck, v = cv)
}
