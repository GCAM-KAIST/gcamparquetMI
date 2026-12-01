test_that("numbers are laid out as Java Double.toString", {
  x <- c(0, -0, 1, 1.5, 0.1, 1e-5, 123456789012, 1e22, 2005, 1e7, 9999999.5, 0.001, 0.00099, NaN, Inf, -Inf, -2.5)
  expect_identical(
    .table_number_text(x, "java"),
    c("0.0", "-0.0", "1.0", "1.5", "0.1", "1.0E-5", "1.23456789012E11", "1.0E22", "2005.0", "1.0E7", "9999999.5",
      "0.001", "9.9E-4", "NaN", "Infinity", "-Infinity", "-2.5"))
})

test_that("numbers are laid out as Python repr", {
  x <- c(0, 1, 1.5, 1e-5, 1e16, 123456789012, 0.0001, NaN, Inf)
  expect_identical(.table_number_text(x, "python"),
                   c("0.0", "1.0", "1.5", "1e-05", "1e+16", "123456789012.0", "0.0001", "nan", "inf"))
})

test_that("the ordered sum adds left to right in double precision", {
  v <- c(1e16, 1, 1, -1e16, 0.1, 0.2)
  g <- c(1L, 1L, 1L, 1L, 2L, 2L)
  s <- .table_ordered_sum(g, v)
  expect_identical(s[1], ((1e16 + 1) + 1) + -1e16)   # 0 in double; long double would give 2
  expect_identical(s[2], 0.1 + 0.2)
  expect_identical(.table_ordered_sum(1L, -0), -0)
  expect_identical(1 / .table_ordered_sum(1L, -0), -Inf)
})

test_that("Java parseDouble acceptance", {
  expect_identical(.table_java_double_ok(c("1.5", " 2 ", "1e-5", "NaN", "Infinity", "-nan(ind)", "nan", "inf", "1.5f", "")),
                   c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, FALSE))
})

test_that("StringTokenizer drops empty tokens", {
  expect_identical(.table_tokens(c("a~b~~c", "~x~"), "~"), list(c("a", "b", "c"), "x"))
})

# ---- non-numeric values and edge cases ----

lab_tbl <- function(path, nval, yval, value, text = NA_character_, unit = "EJ", elem = FALSE) {
  data.table::data.table(id = seq_along(value), tag = "x", unit = unit, value = value, text = text,
                         path = path, nval = nval, yval = yval, elem = elem)
}
spec0 <- list(axis1 = c(key = "technology", attr = NA), axis2 = c(key = "x", attr = "year"), axis1_name = "technology",
              sumAll = FALSE, rewrite = NULL, label_column = NA_character_, append_rewrite = FALSE)

test_that("a NaN leaf gives MI's NumberFormatException line for 'nan'", {
  l <- lab_tbl("\001scenario@s,date=d", "coal", "2005", NaN)
  expect_error(.table_block(l, spec0, "t"), "For input string: \"nan\"", class = "gpq_error_mi_query")
})

test_that("only values a rewrite turns into an empty label are dropped", {
  l <- lab_tbl("\001scenario@s,date=d", c("", "coal"), c("2005", "2005"), c(1, 2))
  acc <- .table_block(l, spec0, "t")
  expect_setequal(acc$groups$node, c("", "coal"))                          # "" without a rewrite is kept
  sp <- spec0; sp$rewrite <- list(levels = "technology", maps = list(c(coal = "")))
  acc2 <- .table_block(l, sp, "t")
  expect_identical(acc2$groups$node, "")
  l3 <- lab_tbl("\001scenario@s,date=d", "coal", "2005", 1)
  expect_error(.table_block(l3, sp, "t"), "writes no CSV")                 # every value rewritten to ""
})

test_that("a rewrite whose from is the empty string applies", {
  sp <- list(rewrite = list(levels = "t", maps = list(c("x", "y") |> stats::setNames(c("", "a")))))
  expect_identical(.label_rewrite(sp, c("t", "t", "t"), c("", "a", "b")), c("x", "y", "b"))
})

test_that("element results give the NullPointerException line after the categorize check", {
  l <- lab_tbl("\001scenario@s,date=d", "coal", "2005", NA_real_, elem = TRUE)
  expect_error(.table_block(l, spec0, "t"), "NullPointerException", class = "gpq_error_mi_query")
  l2 <- lab_tbl("\001scenario@s,date=d", NA_character_, "2005", NA_real_, elem = TRUE)
  expect_error(.table_block(l2, spec0, "t"), "Could not determine how to categorize")
})

test_that("Units sits in the column TreeSet in string order", {
  l <- lab_tbl("\001scenario@s,date=d", "coal", "x2005", 1)
  w <- .table_wide(.table_block(l, spec0, "t", properties = list(years = character())), spec0, "t")
  expect_identical(w$cols, c("Units", "x2005"))
  lines <- .write_mi_block_lines(list(title = "t", table = w))
  expect_identical(lines[2], "scenario,region,technology,Units,x2005,")
  expect_identical(lines[3], "s,date=d,Global,coal,EJ,1.0," |> sub(pattern = "^s,date=d", replacement = "\"s,date=d\""))
})

test_that("defaultYearList is split like Java String.split", {
  f <- tempfile(fileext = ".properties")
  writeLines(c('<?xml version="1.0" encoding="UTF-8" standalone="no"?>',
               '<!DOCTYPE properties SYSTEM "http://java.sun.com/dtd/properties.dtd">',
               '<properties><entry key="defaultYearList">2005;;2010;;</entry></properties>'), f)
  expect_identical(.table_properties(f)$years, c("2005", "", "2010"))
  writeLines(sub("2005;;2010;;", ";", readLines(f)), f)
  expect_identical(.table_properties(f)$years, character())
})

test_that("Java rejects NaN or Infinity with a type suffix", {
  expect_identical(.table_java_double_ok(c("NaNf", "Infinityd", "1.5d", "NaN")), c(FALSE, FALSE, TRUE, TRUE))
})

test_that("the comparison accepts only JDK 8 mantissa digits of the same double", {
  l <- lab_tbl("\001scenario@s,date=d", "coal", "2005", 1.79983440704523776e17)
  w <- .table_wide(.table_block(l, spec0, "t", properties = list(years = character())), spec0, "t")
  res <- structure(list(list(title = "t", table = w)), class = "gpq_mi_result")
  ours <- .write_mi_block_lines(res[[1]])
  jdk8 <- sub("1.7998344070452378E17", "1.79983440704523776E17", ours, fixed = TRUE)
  expect_identical(gpq_compare_mi(res, jdk8)$status, "identical (JDK 8 digits)")
  zero <- sub("1.7998344070452378E17", "-0.0", ours, fixed = TRUE)
  expect_identical(gpq_compare_mi(res, zero)$status, "differs")
})
