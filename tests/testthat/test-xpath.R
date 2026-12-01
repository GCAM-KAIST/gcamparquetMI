test_that("the parser reads the catalogue's path shapes", {
  p <- .xpath_parse("*[@type='sector' (:collapse:)]/*[@type='subsector']//output-primary/physical-output/node()" |>
                      .catalogue_strip_xq_comments())
  expect_length(p$steps, 5)
  expect_identical(p$steps[[3]]$axis, "descendant")
  expect_identical(p$steps[[5]]$test, "node()")
  p2 <- .xpath_parse("/LandNode[@name='root' or @type='LandNode']//land-allocation/text()")
  expect_identical(p2$steps[[1]]$axis, "descendant")
  expect_identical(p2$steps[[1]]$preds[[1]]$op, "or")
  p3 <- .xpath_parse("x[exists(child::keyword[@primary-renewable]) and not(starts-with(@name, 'a'))]/y[@vintage=parent::*/parent::*/@year]/text()")
  expect_identical(p3$steps[[1]]$preds[[1]]$args[[1]]$name, "exists")
  expect_identical(p3$steps[[2]]$preds[[1]]$rhs$path$steps[[1]]$axis, "parent")
})

test_that("outside the grammar is an error, never an approximation", {
  expect_error(.xpath_parse("a[sum(b) > 1]/text()"))
  expect_error(.xpath_parse("a/ancestor::b/text()"))
})

test_that("axis levels and the collapse list follow ModelInterface", {
  expect_identical(.catalogue_axis_level("input[@name]"), c(key = "input", attr = "name"))
  expect_identical(.catalogue_axis_level("LandLeaf"), c(key = "LandLeaf", attr = NA_character_))
  spec <- list(builder = "supplyDemandQuery",
               xpath = "*[@type='sector' (:collapse:)]/*[@type='subsector']/*[@type='technology']/output/node()")
  expect_identical(.evaluate_collapse_list(spec), "sector")
  spec$builder <- "query"
  spec$xpath <- "*[@type='sector' (:collapse:)]/x"
  expect_identical(.evaluate_collapse_list(spec), "sector")
})

test_that("queries are bound as StandardQueryBinding binds them", {
  docs <- data.frame(name = "S", date = "D")
  b <- .evaluate_bind("region/a | b", docs)
  expect_identical(b$query, "collection()/scenario[ (@name='S' and @date='D') ]/world/region/a | collection()/scenario[ (@name='S' and @date='D') ]/world/b")
  spec <- list(builder = "supplyDemandQuery", xpath = "x/text()")
  expect_identical(.evaluate_complete_xpath(spec, c("A", "B")), "region[ (@name='A') or (@name='B') ]/x/text()")
  expect_identical(.evaluate_complete_xpath(spec, "Global"), "region/x/text()")
  spec$builder <- "marketQuery"; spec$xpath <- "Marketplace/market[true()]/price/node()"
  expect_identical(.evaluate_complete_xpath(spec, "USA"),
                   "Marketplace/market[true() and ContainedRegion[(child::text() = 'USA') ] ]/price/node()")
})

test_that("wildcard attributes and predicates on text() are outside the grammar", {
  expect_error(.xpath_parse("a[@*='x']/text()"))
  expect_identical(.catalogue_strip_xq_comments("a(: one\n two :)/b"), "a /b")      # comments span lines
})

test_that("comment stripping keeps string literals and nesting", {
  expect_identical(.catalogue_strip_xq_comments("a[@n='(: x :)'](: c (: d :) :)/b"), "a[@n='(: x :)'] /b")
  expect_identical(.catalogue_strip_xq_comments("a[@n=\"it\"\"s\"]"), "a[@n=\"it\"\"s\"]")
})

test_that("results keep MI's result order and union duplicates are removed by result node", {
  p1 <- data.table::data.table(id = c(5L, 9L), ord = c(5L, 9L), elem = FALSE)
  p2 <- data.table::data.table(id = c(2L, 5L), ord = c(7L, 5L), elem = c(TRUE, FALSE))   # element result 7, parent 2
  r <- .evaluate_results(list(p1, p2))
  expect_identical(r$ord, c(5L, 7L, 9L))
  expect_identical(r$id, c(5L, 2L, 9L))
})

test_that("cases where ModelInterface raises an XPath error are refused, never answered", {
  # numeric comparison: absent attributes are false; a non-numeric value is an xs:double cast error (FORG0001)
  expect_identical(.evaluate_compare(c("2050", NA, " 1990 ", "INF"), 2000, ">", TRUE), c(TRUE, FALSE, FALSE, TRUE))
  expect_error(.evaluate_compare(c("2050", "abc"), 2000, ">", TRUE), "xs:double")
  expect_error(.evaluate_compare("0x10", 1, "=", TRUE), "xs:double")          # R would read hexadecimal
  # string arguments take zero or one item per node (XPTY0004)
  expect_error(.evaluate_single_items(data.table::data.table(.row = c(1L, 1L), val = c("a", "b")), "contains()"),
               "more than one item")
  expect_silent(.evaluate_single_items(data.table::data.table(.row = 1:2, val = c("a", "b")), "contains()"))
})

# A small document for predicate tests, without a store: r holds five e elements.
#   e2 (type s, name "2") has children b "7", b "abc"; e5 (q, "abc") is empty; e6 (s, "1") has b "7";
#   e8 (s, "NaN") has b "abc", b "7"; e11 (q, "z") is empty.
.test_doc <- function() {
  nodes <- data.table::data.table(
    id = 1:11, parent = c(-1L, 1L, 2L, 2L, 1L, 1L, 6L, 1L, 8L, 8L, 1L),   # r stands for the scenario element
    depth = c(0L, 1L, 2L, 2L, 1L, 1L, 2L, 1L, 2L, 2L, 1L),
    tag = c("r", "e", "b", "b", "e", "e", "b", "e", "b", "b", "e"),
    name = c(NA, "2", NA, NA, "abc", "1", NA, "NaN", NA, NA, "z"),
    type = c(NA, "s", NA, NA, "q", "s", NA, "s", NA, NA, "q"),
    year = NA_integer_, vintage = NA_integer_, unit = NA_character_, other_attrs = NA_character_, value = NA_real_,
    text = c(NA, NA, "7", "abc", NA, NA, "7", NA, "abc", "7", NA),
    end_id = c(12L, 5L, NA, NA, NA, 8L, NA, 11L, NA, NA, NA))
  env <- new.env(parent = emptyenv())
  env$tags <- list(b = nodes[tag == "b"], e = nodes[tag == "e"])
  env$skel <- nodes
  list(env = env, cand = nodes[tag == "e"])
}
.test_ev <- function(d, p, rows = NULL) {
  cand <- if (is.null(rows)) d$cand else d$cand[rows]
  .evaluate_bool(d$env, cand, .xpath_parse(paste0("e[", p, "]"))$steps[[1]]$preds[[1]])
}

test_that("'.' and node() in predicates: existence works, the value of an element with children is refused", {
  d <- .test_doc()
  expect_identical(.test_ev(d, "."), rep(TRUE, 5))                  # every element exists, empty ones too
  expect_identical(.test_ev(d, "node()"), c(TRUE, FALSE, TRUE, TRUE, FALSE))
  expect_error(.test_ev(d, ". = '7abc'"), "child elements")
  expect_error(.test_ev(d, "contains(., 'x')"), "child elements")
  expect_error(.test_ev(d, "node() = '7'"), "child elements")
  expect_error(.test_ev(d, "string(.) = ''"), "child elements")
  expect_identical(.test_ev(d, ". = ''", rows = c(2L, 5L)), c(TRUE, TRUE))   # empty elements: ""
  expect_identical(.test_ev(d, "b = 'abc'"), c(TRUE, FALSE, FALSE, TRUE, FALSE))
  # self::text() and parent::text() are empty on elements; parent::node() and '..' are the parent (values from BaseX 9.5)
  expect_identical(.test_ev(d, "self::text()"), rep(FALSE, 5))
  expect_identical(.test_ev(d, "b/self::text()"), rep(FALSE, 5))
  expect_identical(.test_ev(d, "string(self::text()) = ''"), rep(TRUE, 5))
  expect_identical(.test_ev(d, "parent::text()"), rep(FALSE, 5))
  expect_identical(.test_ev(d, "parent::node()"), rep(TRUE, 5))
  expect_identical(.test_ev(d, "b/parent::node()"), c(TRUE, FALSE, TRUE, TRUE, FALSE))
  expect_identical(.test_ev(d, "b/..[@name='2']"), c(TRUE, FALSE, FALSE, FALSE, FALSE))
  # above the scenario element is the document node, which the store does not hold: '..' is refused there, while
  # parent::* is empty (the document node is not an element)
  expect_error(.test_ev(d, "../.."), "document node")
  expect_identical(.test_ev(d, "../parent::*"), rep(FALSE, 5))
  # forms ModelInterface's query cannot hold, or that the grammar does not reproduce
  expect_error(.xpath_parse("e//.."), "'//' before")
  expect_error(.xpath_parse("//e/text()"), "not a valid ModelInterface query")
  expect_error(.xpath_parse("e[//b]"))                       # an absolute path inside a predicate
})

test_that("main-path steps at the scenario element follow XPath", {
  nodes <- data.table::data.table(
    id = 0:3, parent = c(-1L, 0L, 1L, 2L), depth = 0:3, tag = c("scenario", "world", "region", "x"),
    name = c("s", NA, "USA", NA), type = NA_character_, year = NA_integer_, vintage = NA_integer_,
    unit = NA_character_, other_attrs = NA_character_, value = c(NA, NA, NA, 1), text = NA_character_,
    end_id = c(4L, 4L, 4L, NA))
  env <- new.env(parent = emptyenv())
  env$skel <- nodes[!is.na(end_id)]                          # the skeleton holds internal nodes only
  env$tags <- list(region = nodes[tag == "region"], x = nodes[tag == "x"])
  n <- function(b) nrow(.evaluate_branch(env, b))
  expect_identical(n("region/x/text()"), 1L)
  expect_identical(n("region[../..]/x/text()"), 1L)
  expect_error(n("region[../../..]/x/text()"), "document node")
  expect_identical(n("region[../../parent::*]/x/text()"), 0L)
  expect_identical(n("region/x/../x/text()"), 1L)            # '..' inside the main path is an element step
  expect_error(n("region/../.."), "document node")           # the scenario element as a result
})

test_that("numeric comparisons follow BaseX's evaluation order and casts", {
  d <- .test_doc()
  # and/or stop once a node's result is known, so later casts on other rows never happen
  expect_identical(.test_ev(d, "@type='s' and @name > 0"), c(TRUE, FALSE, TRUE, FALSE, FALSE))
  expect_identical(.test_ev(d, "@type='q' or @name > 0"), c(TRUE, TRUE, TRUE, FALSE, TRUE))
  expect_identical(.test_ev(d, "@type='q' or (@type='s' and @name > 0)"), c(TRUE, TRUE, TRUE, FALSE, TRUE))
  expect_identical(.test_ev(d, "not(@type='q' or @name > 0)"), c(FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_error(.test_ev(d, "@name > 0"), "xs:double")
  expect_error(.test_ev(d, "@name > 0 and @type='s'"), "xs:double")              # reached first: BaseX fails too
  # BaseX merges an or's =/!= comparisons that share an operand (after its own rewrites), so their errors move:
  # an or with several comparisons of one operator is refused unless all are a plain path against a string
  expect_error(.test_ev(d, "@name = 'abc' or @type='q' or @name = 1"), "merges these comparisons")
  expect_error(.test_ev(d, "@name != 'abc' or (@type='q' or 1 != @name)"), "merges these comparisons")
  expect_error(.test_ev(d, "./@name = 'abc' or @type='q' or @name = 1"), "merges these comparisons")
  expect_error(.test_ev(d, "@name = @type or @type='q' or @name = 'x'"), "merges these comparisons")
  expect_error(.test_ev(d, "@name = 'x' or @type = 'q' or @name = string(b)"), "merges these comparisons")
  expect_error(.test_ev(d, "b = 'x' or @type='q' or b[. = 1]"), "merges these comparisons")
  expect_error(.test_ev(d, "@name = 'x' or not(not(@name = 1))"), "merges these comparisons")
  expect_identical(.test_ev(d, "@name = 'abc' or @type='q' or @name = 'z'"), c(FALSE, TRUE, FALSE, FALSE, TRUE))
  expect_identical(.test_ev(d, "@name = 'abc' or exists(b[@name = 'x']) or ./@name = 'z'"),
                   c(FALSE, TRUE, FALSE, FALSE, TRUE))
  expect_identical(.test_ev(d, "@type = 'q' or @name > 0", rows = c(1L, 3L)), c(TRUE, TRUE))   # one comparison per operator
  expect_identical(.test_ev(d, "@type='s' and @name != 'x' and @name > 0"), c(TRUE, FALSE, TRUE, FALSE, FALSE))
  # several items: the first true comparison in document order wins; a failing cast before it is an error
  expect_identical(.test_ev(d, "b > 5", rows = c(1L, 2L, 3L)), c(TRUE, FALSE, TRUE))
  expect_error(.test_ev(d, "b > 5"), "xs:double")                    # e8: "abc" comes before "7"
  # NaN: != is true, = and < are false
  expect_identical(.test_ev(d, "@name != 5", rows = c(1L, 3L, 4L)), c(TRUE, TRUE, TRUE))
  expect_identical(.test_ev(d, "@name = 5", rows = c(1L, 3L, 4L)), c(FALSE, FALSE, FALSE))
  expect_identical(.test_ev(d, "@name < 5", rows = c(1L, 3L, 4L)), c(TRUE, TRUE, FALSE))
  # only tab, line feed, carriage return and space are trimmed
  expect_identical(grepl(.evaluate_xs_double, c(" 5 ", "\t5\n", "\r5", "5 ", "\f5", "1e3", ".5", "5.", "-INF")),
                   c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE))
  expect_false(any(grepl(.evaluate_xs_double, c("+INF", "+NaN", "-NaN", "nan", "NAN", "inf", "Inf", "Infinity", "",
                                                " ", ".", "1e+", "5d"))))
  expect_identical(.evaluate_compare(c(NA, "NaN", "INF", "-INF"), 5, "!=", TRUE), c(FALSE, TRUE, TRUE, TRUE))
  expect_identical(.evaluate_compare(c(NA, "NaN", "INF", "-INF"), 5, ">", TRUE), c(FALSE, FALSE, TRUE, FALSE))
  # a string-typed operand against a number is a type error when the comparison is reached for a node
  expect_error(.test_ev(d, "string(@name) > 0"), "string with a number")
  expect_error(.test_ev(d, "name() = 1"), "string with a number")
  expect_error(.test_ev(d, "@type='q' or local-name() = 1"), "string with a number|merges these comparisons")
  expect_identical(.test_ev(d, "@type='s' or string(@name) > 0", rows = c(1L, 3L, 4L)), rep(TRUE, 3))
  expect_identical(.test_ev(d, "@type='q' and '5' = 5", rows = c(1L, 3L, 4L)), rep(FALSE, 3))
  # literal sequences in comparisons are refused when reached
  expect_error(.test_ev(d, "('a', 'b') = 'a'"), "sequence")
  expect_identical(.test_ev(d, "@type='x' and @name = ('z', '2')"), rep(FALSE, 5))
  # contains() and its kin: a number argument is a type error; a third argument is refused
  expect_error(.test_ev(d, "contains(@name, 1)"), "number argument")
  expect_identical(.test_ev(d, "@type='x' and contains(@name, 1)"), rep(FALSE, 5))
  expect_error(.test_ev(d, "matches(@name, 'a', 'i')"), "third argument")
  expect_identical(.test_ev(d, "@type='x' and matches(@name, 'a', 'i')"), rep(FALSE, 5))   # never reached
  # a third argument equal to the default is the two-argument call
  expect_identical(.test_ev(d, "contains(@name, 'b', 'http://www.w3.org/2005/xpath-functions/collation/codepoint')"),
                   c(FALSE, TRUE, FALSE, FALSE, FALSE))
  expect_identical(.test_ev(d, "matches(@name, '^a', '')"), c(FALSE, TRUE, FALSE, FALSE, FALSE))
})

test_that("string(), index-of() and distinct nodes follow XPath", {
  d <- .test_doc()
  expect_identical(.test_ev(d, "string(@unit) = ''"), rep(TRUE, 5))   # string() of nothing is ""
  expect_error(.test_ev(d, "string(b) = '7'"), "more than one item")
  # b/.. reaches e2 twice but is one node
  expect_identical(.test_ev(d, "contains(b/../@name, '2')"), c(TRUE, FALSE, FALSE, FALSE, FALSE))
  # index-of(): numeric members never equal a node value; no search item is a type error
  expect_identical(.test_ev(d, "empty(index-of(('2', 1), @name))", rows = c(1L, 3L)), c(FALSE, TRUE))
  expect_error(.test_ev(d, "empty(index-of(('a', 'b'), @unit))"), "without a search item")
  expect_error(.test_ev(d, "empty(index-of(('a', 'b'), b))", rows = c(3L, 2L)), "without a search item")
  expect_identical(.test_ev(d, "empty(index-of((), @unit))"), rep(TRUE, 5))      # nothing to find: always empty
  expect_error(.test_ev(d, "empty(index-of(('7'), b))", rows = 1L), "more than one item")
  expect_identical(.test_ev(d, "@name = '1' and empty(index-of(('7'), b))"), rep(FALSE, 5))
  expect_error(.test_ev(d, "empty(index-of(('7'), b)) and @name = '1'"), "more than one item")
  expect_error(.test_ev(d, "empty(index-of(('a'), @name, 'collation'))"), "collation")
  # string() of a path, present for some nodes and missing for others, stays aligned with its nodes
  expect_identical(.test_ev(d, "string(b) != '7'", rows = c(5L, 3L, 2L)), c(TRUE, FALSE, TRUE))
  expect_identical(.test_ev(d, "string(b) = b", rows = c(2L, 3L, 5L)), c(FALSE, TRUE, FALSE))
})

test_that("gpq_compare_mi() finds a group query's block by its 'Comments:' line", {
  e <- function(t, m) list(title = t, error = m)
  g <- function(t) list(title = t, table = NULL, error = "calculated query: not run by the engine",
                        calculated = TRUE, group = TRUE)
  x <- structure(list(e("A", "x1"), g("G, h"), e("B", "x2"), e("A", "x3"), g("G, h"), e("B", "x4")),
                 class = "gpq_mi_result")
  group_lines <- function() c("\"G, h Comments: None (2 Tables)\"",
                               "\"  r: USA\"", "\"G, h\"", "input,region,2005,Units,", "a,Global,1.0,EJ,",
                               "\"  r: China\"", "\"G, h\"", "input,region,2005,Units,", "a,Global,2.0,EJ,")
  mi <- c("A had error: x1", group_lines(), "B had error: x2",
          "A had error: x3", "G, h had error: java.lang.Exception: The query returned no results.", "B had error: x4")
  cmp <- gpq_compare_mi(x, mi)
  expect_identical(cmp$status, c("identical", "not run", "identical", "identical", "not run", "identical"))
  expect_identical(cmp$lines[c(1, 3, 4, 6)], c(1L, 1L, 1L, 1L))
})
