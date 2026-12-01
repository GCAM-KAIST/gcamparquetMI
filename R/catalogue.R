# Catalogue: read a ModelInterface query file (Main_queries.xml), classify every query and find queries by title.
# Query text is taken the way ModelInterface reads it (DbViewer.readQueries with ParseFilter, QueryGenerator(Node)):
# whitespace-only text nodes are dropped, and each child element's value is its FIRST remaining child node.

# MI's run-function test (QueryGenerator.java:1484-1486).
.catalogue_run_re <- "(?s).*:run.*\\(\\s*\\(:scenarios:\\)\\s*,\\s*\\(:regions:\\).*"

#' Read a ModelInterface query catalogue
#'
#' @param file A ModelInterface query file such as `Main_queries.xml`. `NULL` uses the catalogue read last in this
#'   session.
#' @return A data frame (data.table) with one row per query in document order: `position`, `title`, `builder`,
#'   `group`, `kind` (`"native"`, `"calculated"` or `"unsupported"`), `reasons`, the axes, `xpath` and the query
#'   `xml`.
#' @export
gpq_catalog <- function(file = NULL) {
  if (is.null(file)) {
    if (!is.null(.gpq_env$catalog)) return(.gpq_env$catalog)
    .gpq_abort("gpq_error_query_not_found", "No query catalogue has been read yet; give the path of a Main_queries.xml.",
               next_step = "gpq_catalog(\"<GCAM>/output/queries/Main_queries.xml\")")
  }
  file <- normalizePath(file, winslash = "/", mustWork = TRUE)
  cat <- .catalogue_read(file)
  .gpq_env$catalog <- cat
  cat
}

.catalogue_read <- function(file) {
  doc <- xml2::read_xml(file)
  nodes <- xml2::xml_find_all(doc, "//*[xPath]")
  groups <- vapply(nodes, function(n) {
    g <- xml2::xml_attr(xml2::xml_find_all(n, "ancestor::queryGroup"), "name")
    paste(g, collapse = "/")
  }, "")
  specs <- lapply(nodes, .catalogue_spec_node)
  kinds <- lapply(specs, function(s) .catalogue_classify(s$xpath))
  out <- data.table(
    position = seq_along(nodes),
    title = vapply(specs, `[[`, "", "title"),
    builder = vapply(specs, `[[`, "", "builder"),
    group = groups,
    kind = vapply(kinds, `[[`, "", "kind"),
    reasons = vapply(kinds, function(k) paste(k$reasons, collapse = "; "), ""),
    axis1_name = vapply(specs, function(s) s$axis1_name %||% NA_character_, ""),
    axis1 = vapply(specs, function(s) s$axis1_text %||% NA_character_, ""),
    axis2_name = vapply(specs, function(s) s$axis2_name %||% NA_character_, ""),
    axis2 = vapply(specs, function(s) s$axis2_text %||% NA_character_, ""),
    xpath = vapply(specs, `[[`, "", "xpath"),
    sumAll = vapply(specs, `[[`, logical(1), "sumAll"),
    group_attr = vapply(specs, `[[`, logical(1), "group"),
    xml = vapply(nodes, as.character, "")
  )
  # Native queries that the parser cannot read are "unsupported" (never approximated).
  # A union is run branch by branch (StandardQueryBinding), so each branch must parse.
  for (i in which(out$kind == "native")) {
    br <- .evaluate_java_split(out$xpath[i], "\\s*\\|\\s*")        # split the raw xPath, as MI does
    ok <- tryCatch({ for (b in br) .xpath_parse(.catalogue_strip_xq_comments(b)); TRUE }, error = function(e) FALSE)
    if (!ok) out$kind[i] <- "unsupported"
  }
  data.table::setattr(out, "file", file)
  data.table::setattr(out, "sha256", .catalogue_file_hash(file))
  out
}

# Value of a DOM child the way MI reads it: drop whitespace-only text nodes, take the first remaining child node.
.catalogue_first_value <- function(node) {
  kids <- xml2::xml_contents(node)
  for (k in kids) {
    t <- xml2::xml_type(k)
    v <- xml2::xml_text(k)
    if (t == "text" && grepl("^\\s*$", v, perl = TRUE)) next
    return(v)
  }
  NA_character_
}

# Parse one query element into the fields QueryGenerator(Node) reads (QueryGenerator.java:132-235).
.catalogue_spec_node <- function(node) {
  s <- list(builder = xml2::xml_name(node), title = xml2::xml_attr(node, "title"),
            sumAll = FALSE, group = FALSE, buildList = TRUE, xpath = "", var = NA_character_,
            rewrite = NULL, append_rewrite = FALSE, show_attr = list(), comments = NA_character_,
            label_column = NA_character_)
  if (is.na(s$title)) s$title <- ""
  for (ch in xml2::xml_children(node)) {
    nm <- xml2::xml_name(ch)
    if (nm == "axis1") {
      s$axis1_text <- .catalogue_first_value(ch)
      s$axis1 <- .catalogue_axis_level(s$axis1_text)
      s$axis1_name <- xml2::xml_attr(ch, "name", default = "")   # Java getAttribute: "" when absent
    } else if (nm == "axis2") {
      s$axis2_text <- .catalogue_first_value(ch)
      s$axis2 <- .catalogue_axis_level(s$axis2_text)
      s$axis2_name <- xml2::xml_attr(ch, "name", default = "")
    } else if (nm == "chartLabelColumn") {
      s$label_column <- .catalogue_first_value(ch)
    } else if (nm == "comments") {
      s$comments <- .catalogue_first_value(ch)
    } else if (nm == "labelRewriteList") {
      s$append_rewrite <- identical(tolower(xml2::xml_attr(ch, "append-values")), "true")
      # level name -> named character vector from -> to (Java HashMap: a repeated key keeps the last value)
      levels <- character(); maps <- list()
      for (lev in xml2::xml_children(ch)) {
        r <- xml2::xml_children(lev)
        from <- xml2::xml_attr(r, "from"); to <- xml2::xml_attr(r, "to")
        from[is.na(from)] <- ""; to[is.na(to)] <- ""
        keep <- !duplicated(from, fromLast = TRUE)
        ln <- xml2::xml_attr(lev, "name"); if (is.na(ln)) ln <- ""
        hit <- match(ln, levels)
        if (is.na(hit)) { levels <- c(levels, ln); hit <- length(levels) }
        maps[[hit]] <- stats::setNames(to[keep], from[keep])
      }
      s$rewrite <- if (length(levels)) list(levels = levels, maps = maps) else NULL
    } else if (nm == "showAttribute") {
      lv <- xml2::xml_attr(ch, "level", default = ""); an <- xml2::xml_attr(ch, "attribute-name", default = "")
      s$show_attr[[lv]] <- c(s$show_attr[[lv]], an)
    } else if (nm == "xPath") {
      s$var <- xml2::xml_attr(ch, "dataName", default = "")
      s$sumAll <- identical(xml2::xml_attr(ch, "sumAll"), "true")
      s$group <- identical(xml2::xml_attr(ch, "group"), "true")
      bl <- xml2::xml_attr(ch, "buildList")
      s$buildList <- is.na(bl) || bl %in% c("", "true")
      s$xpath <- .catalogue_first_value(ch)
      if (is.na(s$xpath)) s$xpath <- ""
    }
  }
  # QueryGenerator.isValid: both axes present. "constructs": QueryGenerator(Node) does not throw, i.e. the xPath
  # child exists and every child whose value is read has a first child node (BatchWindow.java:322-345).
  s$valid <- !is.null(s$axis1) && !is.null(s$axis2)
  kids <- xml2::xml_name(xml2::xml_children(node))
  read <- xml2::xml_children(node)[kids %in% c("axis1", "axis2", "chartLabelColumn", "xPath")]
  # labelRewriteList and its levels are cast to Element child by child (QueryGenerator.java:186-199): a comment
  # or other non-whitespace non-element node there makes construction fail
  only_elements <- function(x) all(vapply(xml2::xml_contents(x), function(k) {
    t <- xml2::xml_type(k)
    t == "element" || (t == "text" && grepl("^\\s*$", xml2::xml_text(k), perl = TRUE))
  }, logical(1)))
  lrl <- xml2::xml_children(node)[kids == "labelRewriteList"]
  rewrites_ok <- all(vapply(lrl, function(l) only_elements(l) &&
                              all(vapply(xml2::xml_children(l), only_elements, logical(1))), logical(1)))
  s$constructs <- "xPath" %in% kids && rewrites_ok &&
    all(vapply(read, function(ch) !is.na(.catalogue_first_value(ch)), logical(1)))
  s
}

# QueryGenerator.parseAxisLevel (QueryGenerator.java:1290-1298), including its fixed character offsets.
.catalogue_axis_level <- function(x) {
  if (is.na(x)) return(c(key = NA_character_, attr = NA_character_))
  at <- regexpr("@", x, fixed = TRUE)[[1]]
  if (at == -1L) return(c(key = x, attr = NA_character_))
  c(key = substr(x, 1L, at - 2L), attr = substr(x, at + 1L, nchar(x) - 1L))
}

# Strip XQuery comments (: ... :), which nest.
# A left-to-right scan: string literals ('...' or "...", a doubled quote escapes) are kept as they are; comments
# may span lines and nest; each outermost comment becomes one space.
.catalogue_strip_xq_comments <- function(s) {
  if (!grepl("(:", s, fixed = TRUE)) return(s)
  ch <- strsplit(s, "")[[1]]
  n <- length(ch)
  out <- character(n); o <- 0L
  i <- 1L; depth <- 0L; q <- ""
  while (i <= n) {
    c <- ch[i]
    nx <- if (i < n) ch[i + 1L] else ""
    if (depth == 0L && q == "") {
      if (c == "(" && nx == ":") { depth <- 1L; i <- i + 2L; next }
      if (c == "'" || c == "\"") q <- c
      o <- o + 1L; out[o] <- c; i <- i + 1L
      next
    }
    if (q != "") {                                   # inside a string literal
      o <- o + 1L; out[o] <- c
      if (c == q) {
        if (nx == q) { o <- o + 1L; out[o] <- nx; i <- i + 2L; next }
        q <- ""
      }
      i <- i + 1L
      next
    }
    if (c == "(" && nx == ":") { depth <- depth + 1L; i <- i + 2L; next }   # inside a comment
    if (c == ":" && nx == ")") {
      depth <- depth - 1L; i <- i + 2L
      if (depth == 0L) { o <- o + 1L; out[o] <- " " }
      next
    }
    i <- i + 1L
  }
  paste(out[seq_len(o)], collapse = "")
}

# NATIVE / CALCULATED, with the reasons.
.catalogue_classify <- function(xp) {
  raw <- xp
  x <- .catalogue_strip_xq_comments(xp)
  r <- character()
  if (grepl("declare\\s+function", x, perl = TRUE)) r <- c(r, "declare function")
  if (grepl(.catalogue_run_re, raw, perl = TRUE)) r <- c(r, "run-function binding ((:scenarios:),(:regions:))")
  if (grepl("(^|[\\s(,])(for|let)\\s+\\$", x, perl = TRUE)) r <- c(r, "FLWOR for/let")
  if (grepl("\\belement\\s+[\\w{-]", x, perl = TRUE) || grepl("\\battribute\\s+\\w+\\s*\\{", x, perl = TRUE) ||
      grepl("document {", x, fixed = TRUE)) r <- c(r, "node constructor")
  if (grepl("\\b(sum|avg|count|max|min)\\s*\\(", x, perl = TRUE)) r <- c(r, "aggregate function")
  if (grepl("\\sdiv\\s|\\smod\\s", x, perl = TRUE)) r <- c(r, "arithmetic div/mod")
  if (grepl("\\bcollection\\s*\\(", x, perl = TRUE)) r <- c(r, "explicit collection()")
  if (grepl("\\bif\\s*\\(", x, perl = TRUE)) r <- c(r, "if/then/else")
  list(kind = if (length(r)) "calculated" else "native", reasons = r)
}

.catalogue_file_hash <- function(file) {
  if (requireNamespace("digest", quietly = TRUE)) return(digest::digest(file = file, algo = "sha256"))
  unname(tools::md5sum(file))
}

#' Check whether queries can run
#'
#' Says, before running, whether each query runs natively (the engine evaluates its XPath on the store), runs with a
#' recipe (a calculated query that has an R version, [gpq_recipes()]), is calculated without a recipe, or lies
#' outside what the engine reproduces, and which constructs stop it.
#'
#' @param query As in [gpq_query()]: a title, a catalogue position, query XML (a string starting with `<`), rows of
#'   [gpq_find()], or a vector of these.
#' @param catalog A catalogue from [gpq_catalog()] or the path of a query file; `NULL` uses the one read last (not
#'   needed when every query is XML).
#' @return A data.table with one row per query: `title`, `kind` (`"native"`, `"recipe"`, `"calculated"` or
#'   `"unsupported"`), `recipe` (the recipe's provenance, e.g. `"recipe:primary_energy_ccs@1"`, else `NA`) and
#'   `reasons` (what stops the query, separated by `"; "`; empty when it runs).
#' @export
gpq_check_query <- function(query, catalog = NULL) {
  xml_only <- is.character(query) && all(grepl("^\\s*<", query))
  if (xml_only) return(rbindlist(lapply(query, .catalogue_check_xml)))
  cat <- if (is.null(catalog)) gpq_catalog() else if (is.character(catalog)) gpq_catalog(catalog) else catalog
  rows <- .catalogue_resolve(query, cat)
  rbindlist(lapply(rows, function(r) .catalogue_check_xml(if (is.na(r)) attr(r, "xml") else cat$xml[r])))
}

# The check of one query's XML (gpq_check_query): native, recipe, calculated or unsupported, with the reasons.
.catalogue_check_xml <- function(xml) {
  spec <- tryCatch(.evaluate_spec(xml), error = function(e) NULL)
  if (is.null(spec)) {
    return(data.table(title = NA_character_, kind = "unsupported", recipe = NA_character_, reasons = "not a query in XML"))
  }
  out <- function(kind, recipe = NA_character_, reasons = character()) {
    data.table(title = spec$title, kind = kind, recipe = recipe, reasons = paste(reasons, collapse = "; "))
  }
  if (!isTRUE(spec$valid)) return(out("unsupported", reasons = "no axis1 or axis2 (Could not find a valid query to run)"))
  cl <- .catalogue_classify(spec$xpath)
  if (cl$kind == "calculated") {
    r <- tryCatch(.recipes_find(xml), error = function(e) NULL)
    if (!is.null(r)) return(out("recipe", .recipes_provenance(r)))
    return(out("calculated", reasons = cl$reasons))
  }
  if (isTRUE(spec$group)) return(out("unsupported", reasons = "group=\"true\" (ModelInterface's multi-table layout)"))
  if (grepl("^[^\n\r]*(?:text|node)\\(\\)\\[[^\n\r]*\\]$", spec$xpath, perl = TRUE)) {
    return(out("unsupported", reasons = "an xPath ending in text()[...] or node()[...] (ModelInterface's node-level filter)"))
  }
  for (b in .evaluate_java_split(spec$xpath, "\\s*\\|\\s*")) {
    e <- tryCatch({ .xpath_parse(.catalogue_strip_xq_comments(b)); NULL }, error = function(e) conditionMessage(e))
    if (!is.null(e)) return(out("unsupported", reasons = e))
  }
  out("native")
}

#' Find queries in a catalogue
#'
#' @param pattern Words or a regular expression matched against titles and query groups (case-insensitive).
#' @param catalog A catalogue from [gpq_catalog()]; `NULL` uses the one read last.
#' @param n Maximum number of rows returned.
#' @return The matching catalogue rows, best match first.
#' @export
gpq_find <- function(pattern, catalog = NULL, n = 20) {
  cat <- if (is.null(catalog)) gpq_catalog() else catalog
  p <- tolower(pattern)
  title <- tolower(cat$title)
  where <- tolower(paste(cat$group, cat$title))
  words <- strsplit(p, "\\s+")[[1]]
  words <- words[nzchar(words)]
  exact <- title == p
  phrase <- grepl(p, title, fixed = TRUE)
  allw <- Reduce(`&`, lapply(words, function(w) grepl(w, where, fixed = TRUE)), init = rep(TRUE, nrow(cat)))
  rx <- tryCatch(grepl(pattern, cat$title, ignore.case = TRUE, perl = TRUE), error = function(e) FALSE)
  score <- 4 * exact + 2 * phrase + allw + rx
  keep <- which(score > 0)
  keep <- keep[order(-score[keep], cat$position[keep])]
  res <- cat[keep[seq_len(min(n, length(keep)))], list(position, title, group, builder, kind)]
  res
}

#' Show one query of a catalogue
#'
#' @param query A title, a catalogue position, or a row of [gpq_find()].
#' @param catalog A catalogue from [gpq_catalog()]; `NULL` uses the one read last.
#' @return The catalogue row, invisibly; its XML is printed.
#' @export
gpq_show <- function(query, catalog = NULL) {
  cat <- if (is.null(catalog)) gpq_catalog() else catalog
  row <- .catalogue_resolve(query, cat)[[1]]
  r <- cat[row]
  base::cat(sprintf("[%d] %s (%s, %s)\n  group: %s\n", r$position, r$title, r$builder, r$kind, r$group))
  base::cat(r$xml, "\n")
  invisible(r)
}

# Resolve `query` (title, position, raw XML, catalogue rows, or a vector of these) to catalogue row numbers.
# Raw XML returns NA with the XML attached as attribute "xml".
.catalogue_resolve <- function(query, cat) {
  if (is.data.frame(query)) return(as.list(match(query$position, cat$position)))
  out <- vector("list", length(query))
  for (k in seq_along(query)) {
    q <- query[[k]]
    if (is.numeric(q)) {
      if (q < 1 || q > nrow(cat) || q != round(q)) {
        .gpq_abort("gpq_error_query_not_found", sprintf("No query at catalogue position %s.", q), query = q,
                   candidates = character())
      }
      out[[k]] <- as.integer(q)
    } else if (is.character(q) && grepl("^\\s*<", q)) {
      out[[k]] <- structure(NA_integer_, xml = q)
    } else {
      hit <- which(cat$title == q)
      if (length(hit) > 1L && length(unique(cat$xml[hit])) > 1L) {
        .gpq_abort("gpq_error_ambiguous_title",
                   sprintf("The title '%s' is used by %d different queries (positions %s).", q, length(hit),
                           paste(cat$position[hit], collapse = ", ")),
                   query = q, candidates = cat$position[hit], next_step = "Give the catalogue position instead.")
      }
      if (!length(hit)) {
        .gpq_abort("gpq_error_query_not_found", sprintf("No query titled '%s' in the catalogue.", q), query = q,
                   candidates = .gpq_suggest(q, cat$title))
      }
      out[[k]] <- hit[[1]]
    }
  }
  out
}
