# Engine: assemble a query the way ModelInterface binds it, evaluate its XPath on the store, and hand the result
# nodes to the labeller (R/label.R) and table model (R/table.R).
# ModelInterface file:line references are at JGCRI/modelinterface 97655554.

.evaluate_cols <- c("id", "parent", "depth", "tag", "name", "type", "year", "vintage", "unit", "other_attrs",
                    "value", "text", "end_id")

# ---- Query specification ------------------------------------------------------------------------------------------

.evaluate_spec <- function(xml) {
  doc <- xml2::read_xml(xml)
  .catalogue_spec_node(xml2::xml_root(doc))
}

# Collapse list (QueryGenerator.java:1232-1271): the builder's default list, then MI's regex over the RAW xPath.
.evaluate_collapse_list <- function(spec) {
  base <- switch(spec$builder,
                 supplyDemandQuery = c("sector", "subsector", "technology"),
                 emissionsQueryBuilder = c("sector", "subsector", "technology", "emissions", "GHG"),
                 resourceQuery = c("resource", "subresource", "grade"),
                 marketQuery = c("price", "supply", "demand"),
                 demographicsQuery = "total-population",
                 costCurveQuery = "PointSet",
                 character())
  re <- "[^/]*@type\\s*=\\s*'([\\w-]+)'\\s*(\\(:\\s*collapse\\s*:\\))?[^/]*/"
  m <- gregexpr(re, spec$xpath, perl = TRUE)[[1]]
  if (m[1] == -1L) return(base)
  cs <- attr(m, "capture.start"); cl <- attr(m, "capture.length")
  for (k in seq_along(m)) {
    type <- substr(spec$xpath, cs[k, 1], cs[k, 1] + cl[k, 1] - 1L)
    if (cl[k, 2] <= 0L) {
      hit <- match(type, base)                       # Vector.remove: first occurrence only
      if (!is.na(hit)) base <- base[-hit]
    } else if (!type %in% base) {
      base <- c(base, type)
    }
  }
  base
}

# Java String.split(regex) with limit 0: trailing empty strings are removed.
.evaluate_java_split <- function(x, re) {
  p <- strsplit(x, re, perl = TRUE)[[1]]
  if (!length(p)) return("")
  while (length(p) > 1L && p[length(p)] == "") p <- p[-length(p)]
  p
}

# getCompleteXPath of each builder (QueryGenerator.java:1000-1020, MarketQueryBuilder.java:274-296,
# ClimateQueryBuilder.java:159-162, CostCurveQueryBuilder.java:212-263).
.evaluate_complete_xpath <- function(spec, regions) {
  xp <- spec$xpath
  if (spec$builder == "marketQuery") {
    if (!length(regions) || regions[length(regions)] == "Global") return(xp)
    ins <- paste0(" and ContainedRegion[", paste0("(child::text() = '", regions, "')", collapse = " or "), " ] ]/")
    sp <- .evaluate_java_split(xp, "\\]/")
    if (length(sp) < 2L) .evaluate_mi_error("java.lang.ArrayIndexOutOfBoundsException: 1")
    return(paste0(sp[1], ins, sp[2]))
  }
  if (spec$builder == "ClimateQuery") return(xp)
  if (spec$builder == "costCurveQuery") {
    if (!length(regions)) .evaluate_mi_error("java.lang.ArrayIndexOutOfBoundsException: 0")   # regions[0]
    key <- spec$axis1[["key"]]
    glob <- identical(regions[1], "Global")
    if (key %in% c("DiscountedCost", "UndiscountedCost")) {
      head <- paste0("CostCurvesInfo/Regional", key, "s/", key)
      if (glob) return(paste0(head, "/", xp))
      return(paste0(head, "[", paste0(" (@name='", regions, "') or ", collapse = ""), "") |>
               (\(s) paste0(substr(s, 1L, nchar(s) - 3L), "]/", xp))())
    }
    head <- if (identical(spec$axis2_name, "Year")) "CostCurvesInfo/RegionalCostCurvesByPeriod/Curve" else
      "CostCurvesInfo/PeriodCostCurves/CostCurves/Curve"
    if (glob) return(paste0(head, "/", xp))
    cond <- if (identical(spec$axis2_name, "Year")) paste0(" (child::text()='", regions, "') or ", collapse = "") else
      paste0(" (matches(child::text(),'", regions, "')) or ", collapse = "")
    s <- paste0(head, "[ child::title[", cond)
    return(paste0(substr(s, 1L, nchar(s) - 3L), "] ]/", xp))
  }
  if (!length(regions) || regions[1] == "Global") return(paste0("region/", xp))
  paste0("region[ ", paste0("(@name='", regions, "')", collapse = " or "), " ]/", xp)
}

# StandardQueryBinding.createQuery (StandardQueryBinding.java:49-91): the "About to perform query:" string and the
# union branches, each evaluated below collection()/scenario[...]/world/.
.evaluate_bind <- function(complete, docs) {
  filt <- paste0("/scenario[ ", paste0("(@name='", docs$name, "' and @date='", docs$date, "')", collapse = " or "),
                 " ]/world/")
  branches <- .evaluate_java_split(complete, "\\s*\\|\\s*")
  list(query = paste0("collection()", filt, branches, collapse = " | "), branches = branches)
}

# An error that ModelInterface itself reports as "<title> had error: <message>".
.evaluate_mi_error <- function(message) {
  stop(errorCondition(message, class = c("gpq_error_mi_query", "gpq_error")))
}

# ---- Evaluation ---------------------------------------------------------------------------------------------------

.evaluate_env <- function(db, i) {
  env <- new.env(parent = emptyenv())
  env$db <- db; env$i <- i; env$tags <- list()
  env
}

.evaluate_skeleton <- function(env) {
  if (is.null(env$skel)) env$skel <- .store_lookup(env$db, env$i)
  env$skel
}

# Rows of one tag. `cache`: keep them for this block (predicates may read a tag repeatedly); the main path reads
# each tag once, so it does not cache (saves a full copy of large tags).
.evaluate_tag <- function(env, tag, cache = TRUE) {
  x <- env$tags[[tag]]
  if (is.null(x)) {
    x <- .store_nodes(env$db, env$i, tag, columns = .evaluate_cols)
    data.table::setcolorder(x, .evaluate_cols)
    if (cache) env$tags[[tag]] <- x
  }
  x
}

# Rows of x where keep is TRUE, without a copy when every row is kept.
.evaluate_keep <- function(x, keep) if (all(keep)) x else x[keep]

# Result element rows of one union branch, evaluated from the world element of the scenario document.
.evaluate_branch <- function(env, branch) {
  path <- .xpath_parse(.catalogue_strip_xq_comments(branch))
  sk <- .evaluate_skeleton(env)
  ctx <- sk[parent == 0L & tag == "world", .evaluate_cols, with = FALSE]
  steps <- path$steps
  # text()/node() steps give text results; '..' (parent::node()) gives elements
  textish <- function(s) s$test %in% c("text()", "node()") && s$axis != "parent"
  for (k in seq_along(steps)) {
    st <- steps[[k]]
    if (textish(st) && k != length(steps)) {
      stop("text()/node() is supported only as the last step")
    }
    # leaves are needed when the next step that is not a self:: filter reads text, climbs, or is the end
    nxt <- k + 1L
    while (nxt <= length(steps) && steps[[nxt]]$axis == "self") nxt <- nxt + 1L
    need_leaves <- nxt > length(steps) || textish(steps[[nxt]]) || steps[[nxt]]$axis == "parent"
    ctx <- .evaluate_step(env, ctx, st, need_leaves)
    if (!nrow(ctx)) break
  }
  # `ord`: the result node's own id, which gives MI's result (document) order. A text result has its element's
  # id; an element result keeps its own id while its parent row is handed on for labelling.
  if (!textish(steps[[length(steps)]]) && nrow(ctx)) {
    # Element results: MI labels tempNode.parent() and then fails on parseDouble(null) (NullPointerException),
    # after its categorize and rewrite checks. Hand on the parents, flagged, in result order.
    .evaluate_no_document_node(ctx)               # the scenario element's parent is the document node
    sk <- .evaluate_skeleton(env)
    res_id <- ctx$id
    par <- sk[list(ctx$parent), on = "id", nomatch = NULL]
    ctx <- par[, .evaluate_cols, with = FALSE]
    ctx[, `:=`(elem = TRUE, ord = res_id)]
    return(ctx)
  }
  if (nrow(ctx)) ctx[, ord := id]
  ctx
}

# The results of a query's union branches in one document, in MI's result order (by the result node; an element
# result comes before the text node of the same element), without duplicate result nodes.
.evaluate_results <- function(parts) {
  if (length(parts) == 1L) {
    r <- parts[[1]]
  } else {
    r <- rbindlist(parts, use.names = TRUE, fill = TRUE)
    if (!nrow(r)) return(r)
    if (is.null(r$elem)) r[, elem := FALSE]
    r[is.na(elem), elem := FALSE]
    r <- unique(r, by = c("ord", "elem"))
  }
  if (nrow(r)) {
    if (is.null(r$ord)) r[, ord := id]
    if (is.null(r$elem)) r[, elem := FALSE]
    r[is.na(elem), elem := FALSE]
    if (is.unsorted(r$ord) || anyDuplicated(r$ord)) r <- r[order(ord, !elem)]
  }
  r
}

.evaluate_step <- function(env, ctx, st, need_leaves) {
  axis <- st$axis; test <- st$test
  if (axis == "parent" && test == "node()") {     # '..': above the scenario element is the document node
    .evaluate_no_document_node(ctx)
    test <- "*"
  }
  if (test %in% c("text()", "node()")) {
    if (axis != "child") stop("only child text()/node() steps are supported")
    # predicates on a text node (MI's NodeFilterDecorator form) are outside the grammar
    if (length(st$preds)) stop("predicates on text()/node() are not supported")
    # a NaN value is a text node ("nan"); arrow nulls arrive as NA_real_, for which is.nan() is FALSE
    has_text <- !is.na(ctx$text) | !is.na(ctx$value) | is.nan(ctx$value)
    if (test == "node()") {
      # node() of an element with element children returns those children: MI labels this element and then
      # fails on parseDouble(null), so these rows are flagged like element results
      inner <- !is.na(ctx$end_id)
      has_text <- has_text | inner
      cand <- .evaluate_keep(ctx, has_text)
      if (any(inner[has_text])) cand[, elem := !is.na(end_id)]
      return(cand)
    }
    cand <- .evaluate_keep(ctx, has_text)
  } else if (axis == "child") {
    if (test == "*") {
      cand <- .evaluate_children_any(env, ctx, need_leaves)
    } else {
      tg <- .evaluate_tag(env, test, cache = FALSE)
      cand <- .evaluate_keep(tg, tg$parent %in% ctx$id)
    }
  } else if (axis == "descendant") {
    if (test == "*") {
      sk <- .evaluate_skeleton(env)
      cand <- sk[.evaluate_inside(sk$id, ctx), .evaluate_cols, with = FALSE]
      if (need_leaves) stop("'//*' selecting leaves is not supported")
    } else {
      tg <- .evaluate_tag(env, test, cache = FALSE)
      cand <- .evaluate_keep(tg, .evaluate_inside(tg$id, ctx))
    }
  } else if (axis == "parent") {
    # parent::* or parent::name of the scenario element is empty (the document node is not an element)
    sk <- .evaluate_skeleton(env)
    cand <- sk[id %in% ctx$parent, .evaluate_cols, with = FALSE]
    if (test != "*") cand <- cand[tag == test]
  } else if (axis == "self") {
    cand <- if (test %in% c("*", "node()")) ctx else ctx[tag == test]
  } else {
    stop(sprintf("axis '%s' is not supported here", axis))
  }
  for (p in st$preds) {
    if (!nrow(cand)) break
    keep <- .evaluate_bool(env, cand, p)
    cand <- .evaluate_keep(cand, keep)
  }
  cand
}

# Children of any name: internal ones from the skeleton, leaves from the node file when needed.
.evaluate_children_any <- function(env, ctx, need_leaves) {
  sk <- .evaluate_skeleton(env)
  ids <- unique(ctx$id)
  inner <- sk[list(ids), on = "parent", nomatch = NULL]
  inner <- inner[, .evaluate_cols, with = FALSE]
  if (!need_leaves) return(inner[order(id)])
  s <- env$db$scenarios[env$i]
  ds <- arrow::open_dataset(s$data_file)
  f <- .store_in("parent", ids) & !arrow::Expression$create("is_valid", arrow::Expression$field_ref("end_id"))
  leaves <- as.data.table(arrow::Scanner$create(ds, projection = .evaluate_cols, filter = f)$ToTable())
  out <- rbindlist(list(inner, leaves), use.names = TRUE)
  out[order(id)]
}

# TRUE where x lies strictly inside the subtree of a context node (outermost intervals, findInterval).
.evaluate_inside <- function(x, ctx) {
  ok <- !is.na(ctx$end_id)
  s <- ctx$id[ok]; e <- ctx$end_id[ok]
  if (!length(s)) return(rep(FALSE, length(x)))
  o <- order(s); s <- s[o]; e <- e[o]
  keep <- s >= c(-Inf, utils::head(cummax(e), -1L))
  s <- s[keep]; e <- e[keep]
  k <- findInterval(x, s)
  inside <- k > 0L
  inside[inside] <- x[inside] > s[k[inside]] & x[inside] < e[k[inside]]
  inside
}

# ---- Attributes ---------------------------------------------------------------------------------------------------

# Parsed other_attrs JSON, one named character vector per row (NULL when absent).
.evaluate_other_attrs <- function(oa) {
  u <- unique(oa[!is.na(oa)])
  if (!length(u)) return(vector("list", length(oa)))
  all <- jsonlite::parse_json(paste0("[", paste(u, collapse = ","), "]"))   # one parse for all distinct objects
  parsed <- lapply(all, function(p) { p <- unlist(p); stats::setNames(as.character(p), names(p)) })
  m <- match(oa, u)
  out <- vector("list", length(oa))
  out[!is.na(m)] <- parsed[m[!is.na(m)]]
  out
}

# Value of attribute `a` per row; NA when absent.
.evaluate_attr <- function(dt, a) {
  if (a %in% c("name", "type", "unit")) return(dt[[a]])
  v <- if (a %in% c("year", "vintage")) as.character(dt[[a]]) else rep(NA_character_, nrow(dt))
  need <- is.na(v) & !is.na(dt$other_attrs) & grepl(paste0("\"", a, "\":"), dt$other_attrs, fixed = TRUE)
  if (any(need)) {
    oa <- .evaluate_other_attrs(dt$other_attrs[need])
    v[need] <- vapply(oa, function(p) if (a %in% names(p)) p[[a]] else NA_character_, "")
  }
  v
}

# String value of the text child of each element row (NA when it has no text node).
.evaluate_text_value <- function(dt) {
  v <- dt$text
  num <- is.na(v) & (!is.na(dt$value) | is.nan(dt$value))   # NaN is the text "nan"
  if (any(num)) v[num] <- .table_number_text(dt$value[num], style = "python")
  v
}

# ---- Predicates ---------------------------------------------------------------------------------------------------

.evaluate_bool <- function(env, cand, e) {
  n <- nrow(cand)
  switch(e$op,
    or = {
      if (n) .evaluate_check_or(e)
      if (all(vapply(e$args, .evaluate_is_simple, logical(1)))) {
        return(Reduce(`|`, lapply(e$args, function(a) .evaluate_bool(env, cand, a))))
      }
      r <- rep(FALSE, n)
      for (a in e$args) { todo <- !r; if (any(todo)) r[todo] <- .evaluate_bool(env, cand[todo], a) }
      r
    },
    and = {
      if (all(vapply(e$args, .evaluate_is_simple, logical(1)))) {
        return(Reduce(`&`, lapply(e$args, function(a) .evaluate_bool(env, cand, a))))
      }
      r <- rep(TRUE, n)
      for (a in e$args) { todo <- r; if (any(todo)) r[todo] <- .evaluate_bool(env, cand[todo], a) }
      r
    },
    cmp = .evaluate_cmp(env, cand, e),
    fn = .evaluate_fn(env, cand, e),
    path = {
      a <- .evaluate_simple_attr(e)
      if (!is.null(a)) return(!is.na(.evaluate_attr(cand, a)))
      seq_len(n) %in% .evaluate_relpath(env, cand, e$path$steps)$.row
    },
    str = rep(nzchar(e$value), n),
    num = stop("positional predicates are not supported"),
    stop(sprintf("expression '%s' is not supported in a predicate", e$op)))
}

# BaseX merges the =/!= comparisons of an `or` that share one operand (after its own rewrites: './@a' is '@a',
# 'b[. = v]' is 'b = v', 'not(not(X))' is X, ...) into one comparison placed where the first one was:
# `X = 'a' or Y or X = 1` runs as `X = ('a', 1) or Y`. Errors of the merged comparison (casts, type errors, errors of
# a computed operand) then hit nodes that left-to-right evaluation never reaches. That rewrite is not reproduced; the
# engine refuses, when the `or` is reached, any `or` holding two or more comparisons with one operator (anywhere
# inside it) unless each is a plain path (or name()) against a string literal, for which the merge cannot raise an
# error and the result is the same either way.
.evaluate_check_or <- function(e) {
  cmps <- list()
  walk <- function(x) {
    if (!is.list(x) || is.null(x$op)) return(invisible())
    if (x$op == "cmp") cmps[[length(cmps) + 1L]] <<- x
    for (a in x$args) walk(a)
    if (!is.null(x$lhs)) walk(x$lhs)
    if (!is.null(x$rhs)) walk(x$rhs)
    if (x$op == "path") for (st in x$path$steps) for (p in st$preds) walk(p)
    invisible()
  }
  walk(e)
  plain <- function(x) {
    if (identical(x$op, "fn")) return(x$name %in% c("name", "local-name") && !length(x$args))
    identical(x$op, "path") && all(vapply(x$path$steps, function(s)
      !length(s$preds) && s$axis %in% c("child", "parent", "self", "attribute"), logical(1)))
  }
  safe <- function(x) (identical(x$rhs$op, "str") && plain(x$lhs)) || (identical(x$lhs$op, "str") && plain(x$rhs))
  for (op in c("=", "!=")) {
    g <- Filter(function(x) identical(x$cmp, op), cmps)
    if (length(g) >= 2L && !all(vapply(g, safe, logical(1)))) {
      stop(paste0("an 'or' holding several '", op, "' comparisons, not all of a plain path against a string, ",
                  "is not supported (BaseX merges these comparisons)"))
    }
  }
  invisible(e)
}

# The attribute name when `e` is a bare `@name` path, else NULL.
.evaluate_simple_attr <- function(e) {
  if (!identical(e$op, "path")) return(NULL)
  s <- e$path$steps
  if (length(s) == 1L && s[[1]]$axis == "attribute" && !length(s[[1]]$preds)) s[[1]]$test else NULL
}

# Expressions that need only the candidate's own attributes and tag (evaluated vectorised on all rows). A comparison
# with a number is not simple: its cast may fail, and BaseX evaluates and/or left to right, stopping once a node's
# result is known, so such an argument must see only the rows the earlier arguments left open.
.evaluate_is_simple <- function(e) {
  op <- e$op
  if (op %in% c("str", "num")) return(TRUE)
  if (op == "path") return(!is.null(.evaluate_simple_attr(e)))
  if (op == "cmp") {
    if (identical(e$lhs$op, "num") || identical(e$rhs$op, "num")) return(FALSE)
    return(.evaluate_is_simple(e$lhs) && .evaluate_is_simple(e$rhs))
  }
  if (op %in% c("and", "or")) return(all(vapply(e$args, .evaluate_is_simple, logical(1))))
  if (op == "fn") {
    if (e$name %in% c("true", "false")) return(TRUE)
    if (e$name %in% c("local-name", "name") && !length(e$args)) return(TRUE)
    if (e$name %in% c("not", "contains", "starts-with", "ends-with", "matches", "string")) {
      # a number argument is a type error when evaluated, and a third argument may be refused, so such a call must
      # see only the rows left open
      if (any(vapply(e$args, function(a) identical(a$op, "num"), logical(1)))) return(FALSE)
      if (!e$name %in% c("not", "string") && length(e$args) != 2L) return(FALSE)
      return(all(vapply(e$args, .evaluate_is_simple, logical(1))))
    }
  }
  FALSE
}

# Operand: list(kind = "scalar", value, num) or list(kind = "values", dt = data.table(.row, val)).
.evaluate_operand <- function(env, cand, e) {
  if (e$op == "str") return(list(kind = "scalar", value = e$value, num = FALSE))
  if (e$op == "num") return(list(kind = "scalar", value = e$value, num = TRUE))
  if (e$op == "path") {
    a <- .evaluate_simple_attr(e)
    if (!is.null(a)) {                           # one value per row (NA = absent): no table copy
      v <- .evaluate_attr(cand, a)
      return(list(kind = "attr", value = v))
    }
    return(list(kind = "values", dt = .evaluate_string_values(env, cand, e$path$steps)))
  }
  if (e$op == "fn" && e$name %in% c("local-name", "name") && !length(e$args)) {
    return(list(kind = "attr", value = cand$tag))
  }
  if (e$op == "fn" && e$name == "string" && length(e$args) == 1L && e$args[[1]]$op == "path") {
    # string() takes zero or one item (more is an XPath type error); the empty sequence gives ""
    dt <- .evaluate_string_values(env, cand, e$args[[1]]$path$steps)
    .evaluate_single_items(dt, "string()")
    miss <- setdiff(seq_len(nrow(cand)), dt$.row)
    if (length(miss)) dt <- rbind(dt, data.table(.row = miss, val = "", id = NA_integer_))
    setorderv(dt, ".row")
    return(list(kind = "values", dt = dt))
  }
  if (e$op == "seq") {
    vals <- vapply(e$args, function(a) if (a$op %in% c("str", "num")) as.character(a$value) else
      stop("only literal sequences are supported"), "")
    return(list(kind = "seq", value = vals, num = vapply(e$args, function(a) a$op == "num", logical(1))))
  }
  stop(sprintf("operand '%s' is not supported", e$op))
}

# A node value compared with a number is cast to xs:double; a value that is not an xs:double literal makes the whole
# query fail in BaseX (FORG0001), whose message the engine does not reproduce, so the query is refused. BaseX trims
# only tab, line feed, carriage return and space around the literal.
.evaluate_xs_double <- "^[ \t\r\n]*([+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]+)?|-?INF|NaN)[ \t\r\n]*$"

.evaluate_cast_error <- function() {
  stop("comparing a non-numeric value with a number (an xs:double cast error) is not supported")
}

# Items that must be single per candidate (function arguments typed xs:string?): more than one is an XPath type
# error (XPTY0004) in ModelInterface, which the engine does not reproduce, so the query is refused.
.evaluate_single_items <- function(dt, what) {
  if (anyDuplicated(dt$.row)) stop(sprintf("%s of a path with more than one item per node (an XPath type error) is not supported", what))
  invisible(dt)
}

# String values of a relative path, in document order per candidate: data.table(.row, val, id). The string value of
# an element with child elements (its descendants' text, concatenated) is not reproduced, so such a path is refused
# when its value is needed.
.evaluate_string_values <- function(env, cand, steps) {
  dt <- .evaluate_relpath(env, cand, steps)
  if (any(dt$inner)) stop("the string value of an element with child elements is not supported in a predicate")
  dt[, inner := NULL]
  dt
}

# The parent of the scenario element (parent -1) is the document node, which the store does not hold: a path that
# climbs there is refused rather than answered as if nothing were there.
.evaluate_no_document_node <- function(set) {
  if (any(set$parent < 0L, na.rm = TRUE)) stop("a path reaching the document node above <scenario> is not supported")
  invisible(set)
}

# Checks made when a comparison is evaluated for at least one node (BaseX raises these errors only then): a
# string-typed operand (a string literal, string(), name(), local-name()) compared with a number is XPTY0004; a
# comparison with a literal sequence is not reproduced.
.evaluate_check_cmp <- function(e) {
  typed_string <- function(x) identical(x$op, "str") ||
    (identical(x$op, "fn") && x$name %in% c("string", "name", "local-name"))
  if (identical(e$lhs$op, "seq") || identical(e$rhs$op, "seq")) stop("comparison with a sequence is not supported")
  if ((identical(e$lhs$op, "num") && typed_string(e$rhs)) || (identical(e$rhs$op, "num") && typed_string(e$lhs))) {
    stop("comparing a string with a number (an XPath type error) is not supported")
  }
  invisible(e)
}

.evaluate_compare <- function(a, b, op, numeric) {
  if (numeric) {
    for (x in list(a, b)) {
      if (is.character(x) && !all(is.na(x) | grepl(.evaluate_xs_double, x))) .evaluate_cast_error()
    }
    a <- suppressWarnings(as.numeric(a)); b <- suppressWarnings(as.numeric(b))
    r <- switch(op, "=" = a == b, "!=" = a != b, "<" = a < b, ">" = a > b, "<=" = a <= b, ">=" = a >= b)
    # NaN != x is true; an absent value (NA, not NaN) makes every comparison false
    if (op == "!=") {
      present_a <- !is.na(a) | is.nan(a); present_b <- !is.na(b) | is.nan(b)
      r <- r | (present_a & present_b & (is.nan(a) | is.nan(b)))
    }
    return(!is.na(r) & r)
  } else if (op %in% c("<", ">", "<=", ">=")) {
    s <- .evaluate_strcmp(a, b)
    r <- switch(op, "<" = s < 0L, ">" = s > 0L, "<=" = s <= 0L, ">=" = s >= 0L)
    return(!is.na(r) & r)
  }
  r <- switch(op, "=" = a == b, "!=" = a != b, "<" = a < b, ">" = a > b, "<=" = a <= b, ">=" = a >= b)
  !is.na(r) & r
}

# Code-point comparison of strings (Java compareTo for ASCII); returns -1/0/1.
.evaluate_strcmp <- function(a, b) {
  n <- max(length(a), length(b)); a <- rep_len(a, n); b <- rep_len(b, n)
  vapply(seq_len(n), function(k) {
    if (is.na(a[k]) || is.na(b[k])) return(NA_integer_)        # absent attribute: the comparison is false
    if (a[k] == b[k]) return(0L)
    if (identical(sort(c(a[k], b[k]), method = "radix")[1], a[k])) -1L else 1L
  }, integer(1))
}

# A per-row attribute operand as (.row, val) pairs.
.evaluate_as_values <- function(x) {
  if (x$kind != "attr") return(x)
  ok <- !is.na(x$value)
  list(kind = "values", dt = data.table(.row = which(ok), val = x$value[ok]))
}

.evaluate_cmp <- function(env, cand, e) {
  n <- nrow(cand)
  if (n) .evaluate_check_cmp(e)
  L <- .evaluate_operand(env, cand, e$lhs); R <- .evaluate_operand(env, cand, e$rhs)
  op <- e$cmp
  if (L$kind == "scalar" && R$kind == "scalar") {
    return(rep(.evaluate_compare(L$value, R$value, op, L$num || R$num), n))
  }
  if (L$kind == "scalar") {                     # put the node side on the left
    flip <- c("<" = ">", ">" = "<", "<=" = ">=", ">=" = "<=", "=" = "=", "!=" = "!=")
    tmp <- L; L <- R; R <- tmp; op <- flip[[op]]
  }
  if (R$kind == "scalar") {
    if (L$kind == "attr") return(.evaluate_compare(L$value, R$value, op, R$num))   # absent -> FALSE
    dt <- L$dt
    if (!R$num) return(seq_len(n) %in% dt$.row[.evaluate_compare(dt$val, R$value, op, FALSE)])
    # Against a number, BaseX casts each node's items in document order and stops at the first true comparison:
    # a value that cannot be cast is an error only when it comes before that (or there is no true one).
    bad <- !grepl(.evaluate_xs_double, dt$val)
    ok <- rep(FALSE, nrow(dt))
    if (any(!bad)) ok[!bad] <- .evaluate_compare(dt$val[!bad], R$value, op, TRUE)
    f <- data.table(.row = dt$.row, ok = ok, bad = bad)[, list(fo = match(TRUE, ok), fb = match(TRUE, bad)), by = ".row"]
    if (any(!is.na(f$fb) & (is.na(f$fo) | f$fb < f$fo))) .evaluate_cast_error()
    return(seq_len(n) %in% f$.row[!is.na(f$fo)])
  }
  if (L$kind == "attr" && R$kind == "attr") return(.evaluate_compare(L$value, R$value, op, FALSE))
  L <- .evaluate_as_values(L); R <- .evaluate_as_values(R)
  if (R$kind == "values") {                      # untyped vs untyped: compared as strings, any pair
    j <- merge(L$dt, R$dt, by = ".row", allow.cartesian = TRUE, suffixes = c(".l", ".r"))
    ok <- .evaluate_compare(j$val.l, j$val.r, op, FALSE)
    return(seq_len(n) %in% j$.row[ok])
  }
  stop("comparison with a sequence is not supported")
}

# The default collation; a third argument equal to the default (a string literal) is the two-argument call.
.evaluate_codepoint <- "http://www.w3.org/2005/xpath-functions/collation/codepoint"
.evaluate_drop_default_arg <- function(args, default) {
  if (length(args) == 3L && identical(args[[3]]$op, "str") && identical(args[[3]]$value, default)) args[1:2] else args
}

.evaluate_fn <- function(env, cand, e) {
  n <- nrow(cand)
  a <- e$args
  switch(e$name,
    "true" = rep(TRUE, n),
    "false" = rep(FALSE, n),
    "not" = !.evaluate_bool(env, cand, a[[1]]),
    "exists" = {
      if (a[[1]]$op != "path") stop("exists() needs a path")
      seq_len(n) %in% .evaluate_relpath(env, cand, a[[1]]$path$steps)$.row
    },
    "empty" = {
      x <- a[[1]]
      if (x$op == "path") return(!(seq_len(n) %in% .evaluate_relpath(env, cand, x$path$steps)$.row))
      if (x$op == "fn" && x$name == "index-of") {
        x$args <- .evaluate_drop_default_arg(x$args, .evaluate_codepoint)
        if (length(x$args) != 2L) stop("index-of() with a collation argument is not supported")
        s <- .evaluate_operand(env, cand, x$args[[1]])
        if (s$kind == "seq" && !length(s$value)) return(rep(TRUE, n))   # index-of((), x) is always empty
        v <- .evaluate_operand(env, cand, x$args[[2]])
        if (s$kind != "seq" && !(s$kind == "scalar")) stop("index-of() needs a literal sequence")
        # the search item (a node value, compared as a string) never equals a numeric member
        set <- if (s$kind == "seq") s$value[!s$num] else if (isTRUE(s$num)) character() else as.character(s$value)
        # the search argument takes exactly one item: none or several is an XPath type error (XPTY0004)
        none <- function() stop("index-of() without a search item for a node (an XPath type error) is not supported")
        if (v$kind == "attr") {
          if (anyNA(v$value)) none()
          return(!(v$value %in% set))
        }
        if (v$kind != "values") stop("index-of() needs a node value")
        .evaluate_single_items(v$dt, "index-of()")
        if (nrow(v$dt) < n) none()
        return(!(seq_len(n) %in% v$dt$.row[v$dt$val %in% set]))
      }
      stop("empty() argument is not supported")
    },
    "contains" = , "starts-with" = , "ends-with" = , "matches" = {
      # a third argument that changes nothing (the codepoint collation; empty matches() flags) is accepted
      a <- .evaluate_drop_default_arg(a, if (e$name == "matches") "" else .evaluate_codepoint)
      if (length(a) != 2L) stop(sprintf("%s() with a third argument (flags or a collation) is not supported", e$name))
      x <- .evaluate_operand(env, cand, a[[1]]); y <- .evaluate_operand(env, cand, a[[2]])
      if (y$kind != "scalar") stop("the second argument must be a literal")
      if (isTRUE(x$num) || isTRUE(y$num)) {
        stop(sprintf("%s() with a number argument (an XPath type error) is not supported", e$name))
      }
      s <- rep("", n)
      if (x$kind == "values") {
        .evaluate_single_items(x$dt, paste0(e$name, "()"))
        s[x$dt$.row] <- x$dt$val
      } else if (x$kind == "attr") {
        s <- x$value; s[is.na(s)] <- ""
      } else s[] <- as.character(x$value)
      pat <- as.character(y$value)
      switch(e$name, "contains" = grepl(pat, s, fixed = TRUE), "starts-with" = startsWith(s, pat),
             "ends-with" = endsWith(s, pat), "matches" = grepl(pat, s, perl = TRUE))
    },
    stop(sprintf("function '%s' is not supported as a condition", e$name)))
}

# Relative path inside a predicate, from each candidate row; returns data.table(.row, val, id, inner) with one row
# per distinct item, in document order per candidate (`id`: the item's element, or the element holding the
# attribute or text). val is the item's own text ("" for an element without text); inner marks elements with child
# elements, whose XPath string value would be their descendants' text. GCAM output has no mixed content.
.evaluate_relpath <- function(env, cand, steps) {
  set <- unclass(cand)[.evaluate_cols]          # shares the column vectors; no copy
  set$.row <- seq_len(nrow(cand))
  setDT(set)
  done <- function(out) { setorderv(out, c(".row", "id")); out }
  for (k in seq_along(steps)) {
    st <- steps[[k]]
    if (st$axis == "attribute") {
      if (k != length(steps)) stop("an attribute must be the last step")
      v <- .evaluate_attr(set, st$test)
      return(done(data.table(.row = set$.row, val = v, id = set$id, inner = FALSE)[!is.na(val)]))
    }
    if (st$test %in% c("text()", "node()") && st$axis == "child") {
      if (k != length(steps)) stop("text() must be the last step")
      if (length(st$preds)) stop("predicates on text()/node() are not supported")
      # child::text() is the element's text; child::node() is its text, or its child elements when it has them
      v <- .evaluate_text_value(set)
      inner <- st$test == "node()" & !is.na(set$end_id)
      return(done(data.table(.row = set$.row, val = v, id = set$id, inner = inner)[!is.na(val) | inner]))
    }
    if (st$axis == "child") {
      ch <- if (st$test == "*") .evaluate_children_any(env, set, need_leaves = TRUE) else
        .evaluate_tag(env, st$test)[parent %in% set$id]
      set <- ch[set[, list(parent = id, .row)], on = "parent", nomatch = NULL, allow.cartesian = TRUE]
    } else if (st$axis == "parent") {
      if (st$test == "text()") {                 # a parent is never a text node
        set <- set[0L]
      } else {
        # '..' (parent::node()) above the scenario element is the document node: refused; parent::* there is empty
        if (st$test == "node()") .evaluate_no_document_node(set)
        sk <- .evaluate_skeleton(env)
        set <- sk[set[, list(id = parent, .row)], on = "id", nomatch = NULL]
        set <- set[, c(.evaluate_cols, ".row"), with = FALSE]
        if (!st$test %in% c("*", "node()")) set <- set[tag == st$test]
        set <- unique(set, by = c(".row", "id"))   # several children share one parent: the path gives it once
      }
    } else if (st$axis == "self") {
      # self::text() is empty on an element; self::node() ('.') and self::* keep it
      if (st$test == "text()") set <- set[0L] else if (!st$test %in% c("*", "node()")) set <- set[tag == st$test]
    } else {
      stop(sprintf("axis '%s' is not supported in a predicate", st$axis))
    }
    for (p in st$preds) {
      if (!nrow(set)) break
      keep <- .evaluate_bool(env, set, p)
      set <- set[keep]
    }
    if (!nrow(set)) break
  }
  v <- .evaluate_text_value(set)
  v[is.na(v)] <- ""
  done(data.table(.row = set$.row, val = v, id = set$id, inner = !is.na(set$end_id)))
}

# ---- Blocks and the R entry point ---------------------------------------------------------------------------------

# Region names in document order of first occurrence, as MI lists them (DbViewer.getRegions).
.evaluate_all_regions <- function(db) {
  out <- character()
  for (i in seq_len(nrow(db$scenarios))) {
    r <- .store_nodes(db, i, "region", columns = c("id", "depth", "name", "type"))
    r <- r[depth == 2L & type == "region"]
    out <- c(out, r$name)
  }
  unique(out)
}

# One ModelInterface block: a query on a set of scenario documents and regions.
.evaluate_block <- function(db, docs, spec, regions, title, properties = NULL, position = NA_integer_,
                            tidy = TRUE) {
  blk <- list(title = title, position = position, regions = regions, query = NA_character_, table = NULL,
              tidy = NULL, error = NULL)
  is_global <- length(regions) == 1L && identical(regions[[1]], "Global")
  qstr <- NA_character_
  res <- tryCatch({
    if (!isTRUE(spec$valid)) .evaluate_mi_error("java.lang.Exception: Could not find a valid query to run.")
    # group="true": MI builds a MultiTableModel instead (one table per result path, a "(N Tables)" title line;
    # BatchWindow.java:193); the engine builds it for recipe results only (.recipes_block, .table_multi)
    if (isTRUE(spec$group)) {
      stop("group=\"true\" queries (ModelInterface's multi-table layout) are supported only for calculated queries with a recipe")
    }
    # MI's NodeFilterDecoratorQueryBinding form (an xPath ending in text()[...] or node()[...]) is not reproduced
    if (grepl("^[^\n\r]*(?:text|node)\\(\\)\\[[^\n\r]*\\]$", spec$xpath, perl = TRUE)) {
      stop("an xPath ending in text()[...] or node()[...] (MI's node-level filter form) is not supported")
    }
    complete <- .evaluate_complete_xpath(spec, regions)
    # The binding filters collection() by (name, date): every document with a selected pair is read, once, in
    # database order (MI sums duplicate documents). The logged filter lists each pair once, in the given order.
    sel <- db$scenarios[docs]
    sel <- sel[!duplicated(paste(name, date, sep = "\r"))]
    b <- .evaluate_bind(complete, sel)
    qstr <- b$query
    run_docs <- which(paste(db$scenarios$name, db$scenarios$date, sep = "\r") %in% paste(sel$name, sel$date, sep = "\r"))
    collapse <- .evaluate_collapse_list(spec)
    labs <- vector("list", length(run_docs))
    for (k in seq_along(run_docs)) {
      env <- .evaluate_env(db, run_docs[[k]])
      parts <- lapply(b$branches, function(br) .evaluate_branch(env, br))
      r <- .evaluate_results(parts)
      rm(parts)
      if (nrow(r) && spec$builder == "costCurveQuery") {
        stop("cost-curve results (CostCurvesInfo) need CostCurveQueryBuilder's labelling, which is not implemented")
      }
      if (nrow(r)) labs[[k]] <- .label_results(env, r, spec, collapse, is_global)
      rm(r, env)
    }
    lab <- rbindlist(labs, use.names = TRUE)
    rm(labs)
    big <- nrow(lab) > 5e5
    acc <- .table_block(lab, spec, title, properties)
    rm(lab)
    if (big) invisible(gc(FALSE))                # return large intermediates before the table is built
    w <- .table_wide(acc, spec, title, tidy = tidy)
    rm(acc)
    if (big) invisible(gc(FALSE))
    w
  }, gpq_error_mi_query = function(e) {
       if (isTRUE(e$no_csv)) stop(e)            # MI writes no CSV at all for this batch
       structure(list(message = conditionMessage(e)), class = "mi_error")
     },
     error = function(e) {
       if (inherits(e, "gpq_error")) stop(e)
       .gpq_abort("gpq_error_unsupported_query",
                  sprintf("The query '%s' is outside the supported grammar: %s", title, conditionMessage(e)),
                  query = title)
     })
  blk$query <- qstr
  if (inherits(res, "mi_error")) blk$error <- res$message else { blk$table <- res; blk$tidy <- attr(res, "tidy") }
  blk
}

# Scenario documents selected by `scenarios`.
.evaluate_docs <- function(db, scenarios = NULL) {
  sc <- db$scenarios
  if (is.null(scenarios)) return(seq_len(nrow(sc)))
  out <- integer()
  for (s in scenarios) {
    nm <- sub(",date=.*$", "", s)
    dt <- if (grepl(",date=", s, fixed = TRUE)) sub("^.*,date=", "", s) else NA_character_
    hit <- which(sc$name == nm & (is.na(dt) | sc$date == dt))
    if (!length(hit)) {
      .gpq_abort("gpq_error_unknown_scenario", sprintf("The scenario '%s' is not in the store %s.", s, db$path),
                 scenario = s, candidates = .gpq_suggest(nm, unique(sc$name)))
    }
    if (length(unique(sc$date[hit])) > 1L) {
      .gpq_abort("gpq_error_ambiguous_scenario",
                 sprintf("The scenario name '%s' has %d run dates in %s.", nm, length(unique(sc$date[hit])), db$path),
                 scenario = s, candidates = paste0(nm, ",date=", unique(sc$date[hit])),
                 next_step = "Give the scenario as \"name,date=<date>\".")
    }
    out <- c(out, hit)
  }
  sort(unique(out))                              # database (collection) order, as the scenario filter reads them
}

# Documents ModelInterface reads for the chosen scenario items: every document with the same (name, date), in
# database order (DbViewer/RunMIQuery pick items; the (name, date) filter then selects all matching documents).
.evaluate_expand_docs <- function(sc, picked) {
  if (!length(picked)) return(integer())
  key <- paste(sc$name, sc$date, sep = "\r")
  which(key %in% key[picked])
}

# The catalogue for a store: the session catalogue, else <GCAM output>/queries/Main_queries.xml next to the store.
.evaluate_catalog <- function(db, catalog) {
  if (!is.null(catalog)) return(if (is.character(catalog)) gpq_catalog(catalog) else catalog)
  if (!is.null(.gpq_env$catalog)) return(.gpq_env$catalog)
  f <- file.path(dirname(db$path), "queries", "Main_queries.xml")
  if (file.exists(f)) return(gpq_catalog(f))
  gpq_catalog(NULL)
}

# MI batch rule: named regions run together; "Global" runs again on its own (BatchWindow.java:321-372).
.evaluate_region_sets <- function(db, regions) {
  if (is.null(regions)) return(list(.evaluate_all_regions(db)))
  glob <- "Global" %in% regions
  rest <- setdiff(regions, "Global")
  if (length(rest)) {
    known <- .evaluate_all_regions(db)
    bad <- setdiff(rest, known)
    if (length(bad)) {
      .gpq_abort("gpq_error_unknown_region", sprintf("The region '%s' is not in the store.", bad[1]),
                 region = bad[1], candidates = .gpq_suggest(bad[1], known))
    }
  }
  c(if (length(rest)) list(rest), if (glob) list("Global"))
}

# The blocks of gpq_query() (catalogue rows already resolved); `tidy`: also build each block's long table.
.evaluate_query <- function(db, rows, cat, scenarios, regions, on_calculated, properties, tidy) {
  docs <- .evaluate_docs(db, scenarios)
  region_sets <- .evaluate_region_sets(db, regions)
  blocks <- list()
  for (k in seq_along(rows)) {
    r <- rows[[k]]
    if (is.na(r)) {
      spec <- .evaluate_spec(attr(r, "xml")); pos <- NA_integer_
      kind <- .catalogue_classify(spec$xpath)$kind
    } else {
      spec <- .evaluate_spec(cat$xml[r]); pos <- cat$position[r]; kind <- cat$kind[r]
    }
    if (kind == "calculated") {
      if (on_calculated == "skip") next
      if (on_calculated == "error") {
        .gpq_abort("gpq_error_calculated_query",
                   sprintf("The query '%s' is a calculated query: not run by the engine.", spec$title), query = spec$title)
      }
      recipe <- .recipes_for(if (is.na(r)) attr(r, "xml") else cat$xml[r], spec)
      for (rs in region_sets) {
        blocks[[length(blocks) + 1L]] <- .recipes_block(db, docs, spec, rs, recipe, properties, pos, tidy = tidy)
      }
      next
    }
    for (rs in region_sets) {
      blocks[[length(blocks) + 1L]] <- .evaluate_block(db, docs, spec, rs, spec$title, properties, pos, tidy = tidy)
    }
  }
  structure(blocks, class = "gpq_mi_result", store = db$path,
            document_ids = db$scenarios$document_id[docs], catalog_sha256 = attr(cat, "sha256"))
}

#' Run catalogue queries on a store
#'
#' Runs GCAM-native ModelInterface queries on a Parquet store and returns ModelInterface's tables
#' (`output = "mi"`) or the same numbers as a long table (`output = "tidy"`).
#'
#' @param db A `gpq_db` from [gpq_open()], or a path passed to it.
#' @param query A title, a catalogue position, raw query XML (a string starting with `<`), rows of [gpq_find()],
#'   or a vector of these.
#' @param scenarios Scenario names (or `"name,date=<date>"`); `NULL` runs every scenario document.
#' @param regions Region names; `NULL` is every region and `"Global"` is ModelInterface's Global mode.
#' @param output `"tidy"` (default), `"mi"` or `"rgcam"`.
#' @param catalog A catalogue from [gpq_catalog()] or the path of a query file.
#' @param bind For several queries: one long table instead of a named list (tidy output).
#' @param on_calculated What to do with a calculated query: `"recipe"`, `"error"` or `"skip"`. Recipes
#'   ([gpq_recipes()]) run in every output; a calculated query without a recipe for its exact text is an error with
#'   `"recipe"`. Tidy output of a recipe keeps values that ModelInterface cannot parse (such as `-Inf`), where its
#'   block is an error line.
#' @param workers Number of worker processes (only 1 in this release).
#' @param properties ModelInterface properties for the year columns: a `model_interface.properties` file or
#'   `list(years =, remove1975 =)`. `NULL` uses ModelInterface's built-in defaults.
#' @return For `"mi"`, an object of class `gpq_mi_result`; for `"tidy"`, a data.table (or a list of them).
#' @export
gpq_query <- function(db, query, scenarios = NULL, regions = NULL, output = c("tidy", "mi", "rgcam"),
                      catalog = NULL, bind = FALSE, on_calculated = c("recipe", "error", "skip"), workers = 1,
                      properties = NULL) {
  output <- match.arg(output)
  on_calculated <- match.arg(on_calculated)
  if (!inherits(db, "gpq_db")) db <- gpq_open(db)
  cat <- .evaluate_catalog(db, catalog)
  rows <- .catalogue_resolve(query, cat)
  if (output == "rgcam") {
    # rgcam's runQuery on this store; scenarios as rgcam names them ("name" or "name date")
    xml_of <- function(r) if (is.na(r)) attr(r, "xml") else cat$xml[r]
    out <- lapply(rows, function(r) .rgcam_run(db, xml_of(r), scenarios, regions))
    names(out) <- vapply(rows, function(r) .evaluate_spec(xml_of(r))$title, "")
    return(if (length(out) == 1L) out[[1]] else out)
  }
  res <- .evaluate_query(db, rows, cat, scenarios, regions, on_calculated, properties, tidy = output == "tidy")
  if (output == "mi") return(res)
  blocks <- res
  tidy <- lapply(blocks, function(b) {
    if (!is.null(b$error)) .gpq_abort("gpq_error_mi_query", paste0(b$title, " had error: ", b$error), query = b$title)
    b$tidy
  })
  names(tidy) <- vapply(blocks, `[[`, "", "title")
  if (length(tidy) == 1L) return(tidy[[1]])
  if (bind) return(rbindlist(tidy, use.names = TRUE, fill = TRUE))
  tidy
}
