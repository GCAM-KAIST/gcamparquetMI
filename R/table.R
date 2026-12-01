# Table model: ModelInterface's accumulation and table (ComboTableModel.java:796-937 and recAddTables :280-331),
# plus number text in Java and Python layouts.

.table_default_years <- c("1990", "2005", "2020", "2035", "2050", "2065", "2080", "2095")

# Left-to-right double addition per group in the given order, seeded with the first value (keeps -0.0).
# R's sum() and cumsum() accumulate in long double, so they are never used here. Rounds by rank within group.
.table_ordered_sum <- function(g, v) {
  G <- max(g)
  acc <- rep(NA_real_, G)
  r <- data.table::rowid(g)
  first <- r == 1L
  acc[g[first]] <- v[first]
  mx <- max(r)
  if (mx > 1L) {
    o <- order(r, method = "radix")
    cnt <- tabulate(r, mx)
    ends <- cumsum(cnt); starts <- ends - cnt + 1L
    for (k in 2:mx) {
      idx <- o[starts[k]:ends[k]]
      gi <- g[idx]
      acc[gi] <- acc[gi] + v[idx]
    }
  }
  acc
}

# Java Double.parseDouble acceptance (trimmed text, Java FloatingDecimal grammar).
.table_java_double_ok <- function(s) {
  t <- gsub("^[\001-\040]+|[\001-\040]+$", "", s)
  # a type suffix (f/F/d/D) is accepted after a number, never after NaN or Infinity
  grepl("^[+-]?(NaN|Infinity|(((\\d+\\.?\\d*|\\.\\d+)([eE][+-]?\\d+)?)|(0[xX]([0-9a-fA-F]+\\.?[0-9a-fA-F]*|\\.[0-9a-fA-F]+)[pP][+-]?\\d+))[fFdD]?)$",
        t, perl = TRUE)
}

# Shortest round-trip digits of doubles (arrow's float64 -> utf8 cast), laid out as Java Double.toString
# ("java") or Python repr ("python").
.table_number_text <- function(x, style = c("java", "python")) {
  style <- match.arg(style)
  out <- character(length(x))
  if (!length(x)) return(out)
  s <- arrow::Array$create(as.numeric(x))$cast(arrow::utf8())$as_vector()
  nan <- is.nan(x); inf <- is.infinite(x)
  out[nan] <- if (style == "java") "NaN" else "nan"
  out[inf] <- ifelse(x[inf] > 0, if (style == "java") "Infinity" else "inf", if (style == "java") "-Infinity" else "-inf")
  miss <- is.na(x) & !nan
  out[miss] <- NA_character_
  ok <- which(!nan & !inf & !miss)
  if (!length(ok)) return(out)
  # fast path: arrow printed plain decimal digits and the layout is plain too -> only ".0" may be missing
  ax <- abs(x[ok])
  plain_rng <- if (style == "java") ax >= 1e-3 & ax < 1e7 else ax >= 1e-4 & ax < 1e16
  sk <- s[ok]
  fast <- plain_rng & !grepl("e", sk, fixed = TRUE)
  if (any(fast)) {
    f <- sk[fast]
    out[ok[fast]] <- ifelse(grepl(".", f, fixed = TRUE), f, paste0(f, ".0"))
    ok <- ok[!fast]
    if (!length(ok)) return(out)
  }
  z <- x[ok] == 0                                  # zeros: "0.0" / "-0.0" in both layouts
  if (any(z)) {
    out[ok[z]] <- ifelse(1 / x[ok[z]] < 0, "-0.0", "0.0")
    ok <- ok[!z]
    if (!length(ok)) return(out)
  }
  # arrow, Python and Java all write E notation below 1e-6 and from 1e21, with the same digits: only the layout
  # differs. Python: a sign and at least two exponent digits ("1.5e-7" -> "1.5e-07"); Java: "E", no "+", and a
  # mantissa with a fraction ("1e-9" -> "1.0E-9", "1e+21" -> "1.0E21").
  ax <- abs(x[ok])
  both <- (ax < 1e-6 | ax >= 1e21) & grepl("e", s[ok], fixed = TRUE)
  if (any(both)) {
    e <- s[ok[both]]
    if (style == "python") {
      e <- sub("e([0-9])", "e+\\1", e)
      e <- sub("e([+-])([0-9])$", "e\\10\\2", e)
    } else {
      e <- sub("^(-?[0-9]+)e", "\\1.0e", e)
      e <- sub("e[+]?", "E", e)
    }
    out[ok[both]] <- e
    ok <- ok[!both]
    if (!length(ok)) return(out)
  }
  # split "[-]int[.frac][e[+-]exp]" with vectorised substitutions (regmatches over a list is slow on many rows)
  so <- s[ok]
  neg <- startsWith(so, "-")
  so <- sub("^-", "", so)
  has_e <- grepl("e", so, fixed = TRUE)
  mant <- sub("e.*$", "", so)
  ex <- integer(length(so))
  ex[has_e] <- as.integer(sub("^.*e", "", so[has_e]))
  has_p <- grepl(".", mant, fixed = TRUE)
  ip <- sub("[.].*$", "", mant)
  fp <- character(length(so))
  fp[has_p] <- sub("^[^.]*[.]", "", mant[has_p])
  all <- paste0(ip, fp)
  point <- nchar(ip) + ex
  lead <- nchar(all) - nchar(sub("^0+", "", all))
  d <- sub("0+$", "", sub("^0+", "", all))
  point <- point - lead
  zero <- d == ""
  sign <- ifelse(neg, "-", "")
  res <- character(length(ok))
  res[zero] <- paste0(sign[zero], "0.0")
  nz <- which(!zero)
  if (length(nz)) {
    D <- d[nz]; P <- point[nz]; nd <- nchar(D); E <- P - 1L
    ax <- abs(x[ok][nz])
    plain <- if (style == "java") ax >= 1e-3 & ax < 1e7 else E >= -4L & E < 16L
    r <- character(length(nz))
    pl <- which(plain)
    if (length(pl)) {
      Dp <- D[pl]; Pp <- P[pl]; ndp <- nd[pl]
      z <- function(k) strrep("0", pmax(k, 0L))
      r[pl] <- ifelse(Pp <= 0L, paste0("0.", z(-Pp), Dp),
                      ifelse(Pp >= ndp, paste0(Dp, z(Pp - ndp), ".0"),
                             paste0(substr(Dp, 1L, Pp), ".", substr(Dp, Pp + 1L, ndp))))
    }
    sc <- which(!plain)
    if (length(sc)) {
      head <- substr(D[sc], 1L, 1L); tail <- substr(D[sc], 2L, nd[sc])
      if (style == "java") {
        r[sc] <- paste0(head, ".", ifelse(tail == "", "0", tail), "E", E[sc])
      } else {
        es <- ifelse(E[sc] < 0L, "-", "+")
        r[sc] <- paste0(head, ifelse(tail == "", "", paste0(".", tail)), "e", es, sprintf("%02d", abs(E[sc])))
      }
    }
    res[nz] <- paste0(sign[nz], r)
  }
  out[ok] <- res
  out
}

# Code-point order (Java String.compareTo for the ASCII labels GCAM uses).
.table_sort <- function(x) sort(unique(x), method = "radix")

.table_lt <- function(a, b) {
  u <- sort(unique(c(a, b)), method = "radix")
  match(a, u) < match(b, u)
}

# StringTokenizer: split on any of the delimiter characters, dropping empty tokens.
.table_tokens <- function(x, delim) {
  lapply(strsplit(x, delim, fixed = TRUE), function(t) t[nzchar(t)])
}

# Accumulate labelled results (all documents, result order) into one ModelInterface table block.
# `lab`: columns path, nval, yval, unit, text, value, tag. Returns list(table = ..., groups = ...) or an error.
# `parse_numbers = FALSE` keeps values whose text Java cannot parse ("INF", "-INF") instead of raising MI's
# NumberFormatException (tidy output of recipes). `keep_rows`: also return the kept rows in arrival order (`rows`),
# which the multi-table layout needs for its Total rows.
.table_block <- function(lab, spec, title, properties = NULL, parse_numbers = TRUE, keep_rows = FALSE) {
  props <- .table_properties(properties)
  if (!nrow(lab)) .evaluate_mi_error("java.lang.Exception: The query returned no results.")
  nl_key <- spec$axis1[["key"]]
  node <- lab$nval
  if (isTRUE(spec$sumAll)) node <- ifelse(is.na(node), NA_character_, paste("All", nl_key))
  err_cat <- is.na(lab$nval) | is.na(lab$yval)
  # the node-level rewrite (ComboTableModel.java:873-878): only a value that a rewrite turns into "" is dropped
  map <- if (!is.null(spec$rewrite)) spec$rewrite$maps[match(nl_key, spec$rewrite$levels)][[1]] else NULL
  hit <- if (length(map)) match(node, names(map)) else rep(NA_integer_, length(node))
  node2 <- node
  node2[!is.na(hit)] <- unname(map[hit[!is.na(hit)]])
  skip <- !err_cat & !is.na(hit) & node2 == ""
  elem <- if (is.null(lab$elem)) rep(FALSE, nrow(lab)) else lab$elem   # element results: parseDouble(null)
  # number text as MI parses it: the stored text, or else the shortest repr of the value, which Java parses
  # unless it is "nan", "inf" or "-inf"
  txt <- lab$text
  has_txt <- !is.na(txt)
  bad_txt <- rep(FALSE, length(txt))
  if (any(has_txt)) bad_txt[has_txt] <- !.table_java_double_ok(txt[has_txt])
  nonfinite <- !has_txt & (is.nan(lab$value) | is.infinite(lab$value))   # NA (no text node) is not a number
  if (any(nonfinite)) txt[nonfinite] <- .table_number_text(lab$value[nonfinite], style = "python")
  bad_num <- !err_cat & !skip & (elem | (parse_numbers & (bad_txt | nonfinite)))
  first_err <- which(err_cat | bad_num)[1]
  if (!is.na(first_err)) {
    if (err_cat[first_err]) {
      .evaluate_mi_error(paste0("java.lang.Exception: <html><body>Could not determine how to categorize the results.",
                                "<br> Please check your axis node values.</body></html>"))
    }
    if (elem[first_err]) .evaluate_mi_error("java.lang.NullPointerException")
    t <- gsub("^[\001-\040]+|[\001-\040]+$", "", txt[first_err])
    .evaluate_mi_error(if (t == "") "java.lang.NumberFormatException: empty String" else
      paste0("java.lang.NumberFormatException: For input string: \"", t, "\""))
  }
  keep <- !skip
  d <- data.table(path = lab$path[keep], year = lab$yval[keep], node = node2[keep],
                  unit = ifelse(is.na(lab$unit[keep]), "None Specified", lab$unit[keep]), value = lab$value[keep])
  if (!nrow(d)) {
    # Every value was rewritten to "". MI's table then has no columns: with a chartLabelColumn the model fails at
    # construction (an error line); otherwise exportToText fails outside the error handler and MI writes no CSV.
    if (!is.na(spec$label_column)) .evaluate_mi_error("java.lang.NullPointerException")
    stop(errorCondition(sprintf("ModelInterface writes no CSV for this batch: every value of '%s' is rewritten to an empty label.", title),
                        class = c("gpq_error_mi_query", "gpq_error"), no_csv = TRUE))
  }
  # units: the first seen per (path, node)
  units <- d[, list(unit = unit[1L]), by = list(path, node)]
  d[, g := .GRP, by = list(path, year, node)]
  sums <- d[, list(path = path[1L], year = year[1L], node = node[1L]), keyby = g]
  sums[, value := .table_ordered_sum(d$g, d$value)]
  sums[units, unit := i.unit, on = list(path, node)]
  if (keep_rows) return(list(groups = sums, props = props, rows = d))
  list(groups = sums, props = props)
}

# ModelInterface's multi-table layout for group="true" queries (MultiTableModel.buildTable and recAddTables,
# MultiTableModel.java:296-384, 530-632; NewDataTableModel.java:214-240). `acc`: .table_block(..., keep_rows = TRUE).
# One sub-table per value-bearing path: the first path level in order of first arrival (LinkedHashMap), deeper
# levels in key order, a path skipped where its parent's values come first (as in .table_wide). Columns are shared:
# the default and result years (minus 1975) and Units. A sub-table's rows are the values it holds (plus appended
# rewrite values), in string order, then Total: the left-to-right sum of every value of the sub-table per year, in
# arrival order, with the unit of the row of the last value. Each sub-table is a gpq_mi_table with no label columns
# and its label line ("  scenario: <name>,date=<date>,   region: <region>").
.table_multi <- function(acc, spec, title) {
  g <- acc$groups; d <- acc$rows; props <- acc$props
  years <- .table_sort(c(props$years, g$year))
  if (props$remove1975) years <- setdiff(years, "1975")
  cols <- .table_sort(c(years, "Units"))
  append_vals <- character()
  if (isTRUE(spec$append_rewrite) && !is.null(spec$rewrite)) {
    k <- match(spec$axis1[["key"]], spec$rewrite$levels)
    if (!is.na(k)) append_vals <- unname(spec$rewrite$maps[[k]])
  }
  append_vals <- append_vals[append_vals != ""]
  nodes <- .table_sort(c(g$node, append_vals))
  # Total per (path, year) in arrival order; its unit: the row unit of the last value of the path
  d[, tg := .GRP, by = list(path, year)]
  tot <- d[, list(path = path[1L], year = year[1L]), keyby = tg]
  tot[, value := .table_ordered_sum(d$tg, d$value)]
  last <- d[, list(node = node[.N]), by = path]
  last[g, unit := i.unit, on = list(path, node)]
  # sub-table order (recAddTables): leaf keys "year;node", "Units;node" and the Total keys
  lk <- rbind(g[, list(path, k = paste0(year, ";", node))], g[, list(path, k = paste0("Units;", node))],
              tot[, list(path, k = paste0(year, ";Total"))], last[, list(path, k = "Units;Total")])
  minleaf <- lk[, list(k = .table_sort(k)[1L]), by = path]
  paths <- minleaf$path
  keys <- lapply(strsplit(paths, .label_sep, fixed = TRUE), function(z) z[-1L])
  len <- lengths(keys)
  skipped <- rep(FALSE, length(paths))
  if (length(len) && max(len) > 1L) {
    for (m in seq_len(max(len) - 1L)) {
      cand <- which(len > m)
      pre <- vapply(keys[cand], function(z) paste0(.label_sep, paste(z[seq_len(m)], collapse = .label_sep)), "")
      hit <- match(pre, paths)
      chk <- which(!is.na(hit))
      if (length(chk)) {
        nxt <- vapply(keys[cand[chk]], `[`, "", m + 1L)
        skipped[cand[chk][.table_lt(minleaf$k[hit[chk]], nxt)]] <- TRUE
      }
    }
  }
  em <- which(!skipped)
  top <- vapply(keys, function(z) if (length(z)) z[1L] else "", "")
  top_rank <- match(top, unique(vapply(strsplit(d$path, .label_sep, fixed = TRUE),
                                       function(z) if (length(z) > 1L) z[2L] else "", "")))
  rest <- paste0(vapply(keys, function(z) paste(z[-1L], collapse = .label_sep), ""), .label_sep, minleaf$k)
  em <- em[order(top_rank[em], rest[em], method = "radix")]
  tables <- lapply(em, function(p) {
    pth <- paths[p]
    gp <- g[path == pth]
    rn <- nodes[nodes %in% c(gp$node, append_vals)]
    vals <- matrix(0, length(rn) + 1L, length(years), dimnames = list(NULL, years))
    ci <- match(gp$year, years); ri <- match(gp$node, rn)
    ok <- !is.na(ci)
    vals[cbind(ri[ok], ci[ok])] <- gp$value[ok]
    tp <- tot[path == pth]
    ct <- match(tp$year, years)
    vals[cbind(rep(length(rn) + 1L, sum(!is.na(ct))), ct[!is.na(ct)])] <- tp$value[!is.na(ct)]
    label <- substring(gsub("@", ": ", gsub("/", ",   ", paste0("/", paste(keys[[p]], collapse = "/")), fixed = TRUE),
                            fixed = TRUE), 3L)
    structure(list(title = title, header = c(spec$axis1_name, cols), labels = matrix(character(), length(rn) + 1L, 0L),
                   node = c(rn, "Total"), values = vals,
                   units = c(gp$unit[match(rn, gp$node)], last$unit[match(pth, last$path)]),
                   cols = cols, axis1_name = spec$axis1_name, label = label),
              class = "gpq_mi_table")
  })
  structure(list(title = title, comments = spec$comments %||% NA_character_, tables = tables, cols = cols,
                 axis1_name = spec$axis1_name), class = "gpq_mi_multi")
}

# MI properties used by the table: defaultYearList and remove1975 (BaseTableModel.java:75-93, 714-744).
.table_properties <- function(properties = NULL) {
  p <- list(years = .table_default_years, remove1975 = TRUE)
  if (is.null(properties)) return(p)
  if (is.list(properties)) return(utils::modifyList(p, properties))
  doc <- xml2::read_xml(properties)
  e <- xml2::xml_find_all(doc, "//entry")
  keys <- xml2::xml_attr(e, "key"); vals <- xml2::xml_text(e)
  if ("defaultYearList" %in% keys) {
    v <- vals[match("defaultYearList", keys)]
    y <- if (v == "") character() else strsplit(v, ";", fixed = TRUE)[[1]]
    while (length(y) && y[length(y)] == "") y <- y[-length(y)]     # Java String.split drops trailing empties
    p$years <- y
  }
  if ("remove1975" %in% keys) p$remove1975 <- tolower(vals[match("remove1975", keys)]) == "true"
  p
}

# The wide ModelInterface table from accumulated groups (recAddTables, getValueAt, activeRows).
.table_wide <- function(acc, spec, title, tidy = TRUE) {
  g <- acc$groups; props <- acc$props
  years <- .table_sort(c(props$years, g$year))
  if (props$remove1975) years <- setdiff(years, "1975")
  nodes <- unique(g$node)
  append_vals <- character()
  if (isTRUE(spec$append_rewrite) && !is.null(spec$rewrite)) {
    k <- match(spec$axis1[["key"]], spec$rewrite$levels)
    if (!is.na(k)) {
      append_vals <- unname(spec$rewrite$maps[[k]])
      nodes <- c(nodes, append_vals[append_vals != ""])
    }
  }
  nodes <- .table_sort(nodes)
  # value-bearing paths, the smallest leaf key of each, emission order and mixed-depth skipping
  leaf <- rbind(g[, list(path, k = paste0(year, ";", node))], g[, list(path, k = paste0("Units;", node))])
  minleaf <- leaf[, list(k = .table_sort(k)[1L]), by = path]
  paths <- minleaf$path
  keys <- strsplit(paths, .label_sep, fixed = TRUE)
  keys <- lapply(keys, function(z) z[-1L])
  len <- lengths(keys)
  skipped <- rep(FALSE, length(paths))
  if (max(len) > 1L) {
    for (m in seq_len(max(len) - 1L)) {
      cand <- which(len > m)
      pre <- vapply(keys[cand], function(z) paste0(.label_sep, paste(z[seq_len(m)], collapse = .label_sep)), "")
      hit <- match(pre, paths)
      chk <- which(!is.na(hit))
      if (length(chk)) {
        nxt <- vapply(keys[cand[chk]], `[`, "", m + 1L)
        late <- .table_lt(minleaf$k[hit[chk]], nxt)
        skipped[cand[chk][late]] <- TRUE
      }
    }
  }
  em <- which(!skipped)
  ord <- em[order(paste0(paths[em], .label_sep, minleaf$k[em]), method = "radix")]
  # labels per emitted row (StringTokenizer on "~" then "@")
  title_str <- vapply(keys[ord], function(z) paste(z, collapse = "~"), "")
  toks <- .table_tokens(title_str, "~")
  pairs <- lapply(toks, function(tt) {
    sp <- .table_tokens(tt, "@")
    ok <- lengths(sp) == 2L
    list(first = vapply(sp[ok], `[`, "", 1L), second = vapply(sp[ok], `[`, "", 2L))
  })
  left_header <- if (length(pairs)) pairs[[1]]$first else character()
  nl <- length(left_header)
  # MI keeps a label row only when it has a valid token (leftSideVector) but a value map for every emitted path
  # (TreeMapVector), and pairs label row b with value map b (ComboTableModel.java:285, :323-325, :377-383).
  nonempty <- which(vapply(pairs, function(p) length(p$second) > 0L, logical(1)))
  lab_src <- pairs[nonempty]
  ord <- ord[seq_along(nonempty)]
  # rows: each emitted path x each node value with any value (or an appended rewrite value)
  gp <- g[, list(path, node)]
  has <- unique(gp)
  rows <- data.table(pi = rep(seq_along(ord), each = length(nodes)), node = rep(nodes, times = length(ord)))
  rows[, path := paths[ord][pi]]
  rows[, active := FALSE]
  rows[has, active := TRUE, on = list(path, node)]
  if (length(append_vals)) rows[node %in% append_vals, active := TRUE]
  rows <- rows[active == TRUE]
  lab_by_path <- matrix("N/A", length(ord), nl)
  for (p in seq_along(ord)) {
    sv <- lab_src[[p]]$second
    k <- min(length(sv), nl)
    if (k) lab_by_path[p, seq_len(k)] <- sv[seq_len(k)]
  }
  lab <- lab_by_path[rows$pi, , drop = FALSE]
  colnames(lab) <- left_header
  vals <- matrix(0, nrow(rows), length(years))
  colnames(vals) <- years
  rows[, r := .I]
  jj <- g[rows[, list(path, node, r)], on = list(path, node), nomatch = NULL]
  ci <- match(jj$year, years)
  okc <- !is.na(ci)
  vals[cbind(jj$r[okc], ci[okc])] <- jj$value[okc]
  u <- g[, list(unit = unit[1L]), by = list(path, node)]
  um <- u[rows, on = list(path, node), unit]
  # "Units" sits in the TreeSet of year keys, in string order (ComboTableModel.java:917-920, :935)
  cols <- .table_sort(c(years, "Units"))
  out <- structure(list(title = title, header = c(left_header, spec$axis1_name, cols), labels = lab,
                        node = rows$node, values = vals, units = um, cols = cols, axis1_name = spec$axis1_name),
                   class = "gpq_mi_table")
  if (!tidy) return(out)
  # tidy: the cells that received a value, in table order, labels as in the table ("N/A" -> NA)
  em_paths <- paths[ord]
  tg <- g[path %in% em_paths & year %in% years]
  tg[, pi := match(path, em_paths)]
  setorderv(tg, c("pi", "node", "year"))
  tl <- lab_by_path[tg$pi, , drop = FALSE]
  tl[tl == "N/A"] <- NA_character_
  tidy <- data.table(query = rep(title, nrow(tg)))
  for (j in seq_len(nl)) {
    nm <- left_header[j]
    if (nm == "scenario") {
      tidy[, scenario := sub(",date=.*$", "", tl[, j])]
      tidy[, rundate := ifelse(grepl(",date=", tl[, j], fixed = TRUE), sub("^.*?,date=", "", tl[, j]), NA_character_)]
    } else {
      if (nm %in% names(tidy)) nm <- paste0(nm, "_", j)
      tidy[, (nm) := tl[, j]]
    }
  }
  ax <- spec$axis1_name
  if (ax %in% names(tidy)) ax <- paste0(ax, "_axis")
  tidy[, (ax) := tg$node]
  yr <- tg$year
  tidy[, year := if (all(grepl("^-?[0-9]+$", yr))) as.integer(yr) else yr]
  tidy[, value := tg$value]
  tidy[, Units := tg$unit]
  data.table::setattr(out, "tidy", tidy)
  out
}
