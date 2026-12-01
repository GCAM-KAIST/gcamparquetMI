# XPath subset: tokenizer and parser").
# Anything outside the grammar raises an error, so the query is reported as unsupported; nothing is approximated.
#
# Path AST:  list(kind = "path", steps = list(step, ...))
# Step:      list(axis = "child" | "descendant" | "parent" | "self" | "attribute", test = <name> | "*" |
#                 "text()" | "node()", preds = list(expr, ...))
# Expr:      list(op = "or" | "and", args) | list(op = "cmp", cmp, lhs, rhs) | list(op = "fn", name, args) |
#            list(op = "str", value) | list(op = "num", value) | list(op = "seq", args) | list(op = "path", path)

.xpath_functions <- c("not", "contains", "starts-with", "ends-with", "matches", "local-name", "name", "true",
                      "false", "exists", "empty", "index-of", "string")

.xpath_axes <- c("child", "descendant", "parent", "self", "attribute", "descendant-or-self")

.xpath_tokenize <- function(s) {
  chars <- strsplit(s, "")[[1]]
  n <- length(chars)
  tok <- character(); typ <- character()
  i <- 1L
  namestart <- function(ch) grepl("[A-Za-z_]", ch)
  namechar <- function(ch) grepl("[A-Za-z0-9_.\\-]", ch)
  while (i <= n) {
    ch <- chars[i]
    if (grepl("\\s", ch)) { i <- i + 1L; next }
    two <- if (i < n) paste0(ch, chars[i + 1L]) else ch
    if (two %in% c("//", "!=", "<=", ">=", "::", "..")) {
      tok <- c(tok, two); typ <- c(typ, "op"); i <- i + 2L; next
    }
    if (ch %in% c("/", "[", "]", "(", ")", ",", "@", "|", "*", "=", "<", ">", ".")) {
      if (ch == "." && i < n && grepl("[0-9]", chars[i + 1L])) {
        # a number like .5
      } else {
        tok <- c(tok, ch); typ <- c(typ, "op"); i <- i + 1L; next
      }
    }
    if (ch %in% c("'", "\"")) {
      q <- ch; j <- i + 1L; buf <- character()
      repeat {
        if (j > n) stop("unterminated string literal")
        if (chars[j] == q) {
          if (j < n && chars[j + 1L] == q) { buf <- c(buf, q); j <- j + 2L; next }
          break
        }
        buf <- c(buf, chars[j]); j <- j + 1L
      }
      tok <- c(tok, paste(buf, collapse = "")); typ <- c(typ, "str"); i <- j + 1L; next
    }
    if (grepl("[0-9.]", ch) || (ch == "-" && i < n && grepl("[0-9.]", chars[i + 1L]) &&
                                (!length(typ) || (typ[length(typ)] == "op" && !tok[length(tok)] %in% c(")", "]"))))) {
      j <- i + 1L
      while (j <= n && grepl("[0-9.eE]", chars[j])) {
        if (chars[j] %in% c("e", "E") && j < n && chars[j + 1L] %in% c("+", "-")) j <- j + 1L
        j <- j + 1L
      }
      tok <- c(tok, paste(chars[i:(j - 1L)], collapse = "")); typ <- c(typ, "num"); i <- j; next
    }
    if (namestart(ch)) {
      j <- i + 1L
      while (j <= n && (namechar(chars[j]) ||
                        (chars[j] == ":" && j < n && chars[j + 1L] != ":" && namestart(chars[j + 1L]) &&
                         !(j > 1L && chars[j - 1L] == ":")))) j <- j + 1L
      tok <- c(tok, paste(chars[i:(j - 1L)], collapse = "")); typ <- c(typ, "name"); i <- j; next
    }
    stop(sprintf("unexpected character '%s'", ch))
  }
  list(tok = tok, typ = typ)
}

#' @noRd
.xpath_parse <- function(s) {
  tk <- .xpath_tokenize(s)
  st <- new.env(parent = emptyenv())
  st$tok <- tk$tok; st$typ <- tk$typ; st$i <- 1L
  path <- .xpath_parse_path(st, top = TRUE)
  if (st$i <= length(st$tok)) stop(sprintf("unexpected token '%s'", st$tok[st$i]))
  path
}

.xpath_peek <- function(st, k = 0L) if (st$i + k <= length(st$tok)) st$tok[st$i + k] else ""
.xpath_peek_type <- function(st, k = 0L) if (st$i + k <= length(st$tok)) st$typ[st$i + k] else ""
.xpath_next <- function(st) { t <- .xpath_peek(st); st$i <- st$i + 1L; t }
.xpath_expect <- function(st, t) {
  if (.xpath_peek(st) != t || .xpath_peek_type(st) != "op") stop(sprintf("expected '%s', found '%s'", t, .xpath_peek(st)))
  st$i <- st$i + 1L
}

# A location path. `top`: the query path itself (a leading "/" there means descendant of the context, as in
# "region/" + "/LandNode..."); inside predicates a path is relative to the candidate node.
.xpath_parse_path <- function(st, top = FALSE) {
  steps <- list()
  axis_next <- "child"
  if (.xpath_peek(st) == "//" ) {
    # the query path follows "region/" (or "world/"), so a leading "//" makes "///", a syntax error in ModelInterface's
    # query; in a predicate it is an absolute path from the document root
    stop(if (top) "a query path starting with '//' is not a valid ModelInterface query" else
      "absolute paths are not supported in predicates")
  } else if (.xpath_peek(st) == "/") {
    .xpath_next(st)
    axis_next <- if (top) "descendant" else stop("absolute paths are not supported in predicates")
  }
  repeat {
    steps[[length(steps) + 1L]] <- .xpath_parse_step(st, axis_next)
    sep <- .xpath_peek(st)
    if (sep == "/" && .xpath_peek_type(st) == "op") { .xpath_next(st); axis_next <- "child" }
    else if (sep == "//") { .xpath_next(st); axis_next <- "descendant" }
    else break
  }
  list(kind = "path", steps = steps)
}

.xpath_parse_step <- function(st, axis) {
  t <- .xpath_peek(st); ty <- .xpath_peek_type(st)
  if (t == "@" && ty == "op") {
    .xpath_next(st)
    nm <- .xpath_next(st)
    if (!grepl("^[A-Za-z_]", nm)) stop("bad or wildcard attribute name")   # @* is outside the grammar
    if (axis != "child") stop("descendant attributes are not supported")
    return(list(axis = "attribute", test = nm, preds = list()))
  }
  if (t %in% c(".", "..") && ty == "op" && axis == "descendant") stop("'//' before '.' or '..' is not supported")
  if (t == "." && ty == "op") { .xpath_next(st); return(list(axis = "self", test = "node()", preds = .xpath_parse_preds(st))) }
  # '..' is parent::node(): above the scenario element it is the document node (refused), where parent::* is empty
  if (t == ".." && ty == "op") { .xpath_next(st); return(list(axis = "parent", test = "node()", preds = .xpath_parse_preds(st))) }
  if (ty == "name" && .xpath_peek(st, 1L) == "::") {
    ax <- .xpath_next(st); .xpath_next(st)
    if (!ax %in% .xpath_axes) stop(sprintf("axis '%s' is not supported", ax))
    if (axis == "descendant" && ax != "child") stop("'//' before an explicit axis is not supported")
    if (axis == "descendant") ax <- "descendant"
    if (ax == "attribute") {
      nm <- .xpath_next(st)
      if (!grepl("^[A-Za-z_]", nm)) stop("bad or wildcard attribute name")   # attribute::* is outside the grammar
      return(list(axis = "attribute", test = nm, preds = list()))
    }
    axis <- ax
    t <- .xpath_peek(st); ty <- .xpath_peek_type(st)
  }
  if (t == "*" && ty == "op") {
    .xpath_next(st); test <- "*"
  } else if (ty == "name" && t %in% c("text", "node") && .xpath_peek(st, 1L) == "(") {
    .xpath_next(st); .xpath_expect(st, "("); .xpath_expect(st, ")"); test <- paste0(t, "()")
  } else if (ty == "name" && .xpath_peek(st, 1L) != "(") {
    test <- .xpath_next(st)
  } else {
    stop(sprintf("unexpected token '%s' in a path", t))
  }
  list(axis = axis, test = test, preds = .xpath_parse_preds(st))
}

.xpath_parse_preds <- function(st) {
  preds <- list()
  while (.xpath_peek(st) == "[" && .xpath_peek_type(st) == "op") {
    .xpath_next(st)
    preds[[length(preds) + 1L]] <- .xpath_parse_expr(st)
    .xpath_expect(st, "]")
  }
  preds
}

.xpath_parse_expr <- function(st) {
  args <- list(.xpath_parse_and(st))
  while (.xpath_peek(st) == "or" && .xpath_peek_type(st) == "name") { .xpath_next(st); args[[length(args) + 1L]] <- .xpath_parse_and(st) }
  if (length(args) == 1L) args[[1L]] else list(op = "or", args = args)
}

.xpath_parse_and <- function(st) {
  args <- list(.xpath_parse_cmp(st))
  while (.xpath_peek(st) == "and" && .xpath_peek_type(st) == "name") { .xpath_next(st); args[[length(args) + 1L]] <- .xpath_parse_cmp(st) }
  if (length(args) == 1L) args[[1L]] else list(op = "and", args = args)
}

.xpath_parse_cmp <- function(st) {
  lhs <- .xpath_parse_primary(st)
  op <- .xpath_peek(st)
  if (op %in% c("=", "!=", "<", ">", "<=", ">=") && .xpath_peek_type(st) == "op") {
    .xpath_next(st)
    rhs <- .xpath_parse_primary(st)
    return(list(op = "cmp", cmp = op, lhs = lhs, rhs = rhs))
  }
  lhs
}

.xpath_parse_primary <- function(st) {
  t <- .xpath_peek(st); ty <- .xpath_peek_type(st)
  if (ty == "str") { .xpath_next(st); return(list(op = "str", value = t)) }
  if (ty == "num") { .xpath_next(st); return(list(op = "num", value = as.numeric(t))) }
  if (t == "(" && ty == "op") {
    .xpath_next(st)
    if (.xpath_peek(st) == ")" ) { .xpath_next(st); return(list(op = "seq", args = list())) }
    items <- list(.xpath_parse_expr(st))
    while (.xpath_peek(st) == "," && .xpath_peek_type(st) == "op") { .xpath_next(st); items[[length(items) + 1L]] <- .xpath_parse_expr(st) }
    .xpath_expect(st, ")")
    if (length(items) == 1L) return(items[[1L]])
    return(list(op = "seq", args = items))
  }
  if (ty == "name" && .xpath_peek(st, 1L) == "(" && !t %in% c("text", "node")) {
    nm <- sub("^fn:", "", .xpath_next(st))
    if (!nm %in% .xpath_functions) stop(sprintf("function '%s' is not supported", nm))
    .xpath_expect(st, "(")
    args <- list()
    if (.xpath_peek(st) != ")") {
      args[[1L]] <- .xpath_parse_expr(st)
      while (.xpath_peek(st) == "," && .xpath_peek_type(st) == "op") { .xpath_next(st); args[[length(args) + 1L]] <- .xpath_parse_expr(st) }
    }
    .xpath_expect(st, ")")
    return(list(op = "fn", name = nm, args = args))
  }
  if ((ty == "name") || (ty == "op" && t %in% c("@", "*", ".", ".."))) {
    return(list(op = "path", path = .xpath_parse_path(st, top = FALSE)))
  }
  stop(sprintf("unexpected token '%s' in a predicate", t))
}
