test_that("gpq_compare_mi() ends a block at the next block of ModelInterface's CSV, also one that x does not hold", {
  e <- function(t, m) list(title = t, error = m)
  x <- structure(list(e("A", "x1"), e("B", "x2")), class = "gpq_mi_result")
  # the CSV holds more queries than x (a batch with fewer queries compared with a fuller run)
  mi <- c("A had error: x1", "B had error: x2",
          "C", "scenario,region,2005,Units,", "\"s,date=1\",USA,1.0,EJ,",
          "\"D, e\"", "scenario,region,2005,Units,", "\"s,date=1\",USA,2.0,EJ,")
  cmp <- gpq_compare_mi(x, mi)
  expect_identical(cmp$status, c("identical", "identical"))
  expect_identical(cmp$lines, c(1L, 1L))
  # a data row never starts a block: rows ModelInterface has beyond ours are still reported
  mi2 <- c("A had error: x1", "\"s,date=1\",USA,1.0,EJ,", "B had error: x2")
  cmp2 <- gpq_compare_mi(x, mi2)
  expect_identical(cmp2$status, c("differs", "identical"))
  expect_identical(cmp2$lines, c(2L, 1L))
})

test_that(".write_mi_block_starts() finds title, error and group-header lines only", {
  mi <- c("A", "scenario,region,2005,Units,", "\"s,date=1\",USA,1.0,EJ,",
          "\"B, c\"", "scenario,region,2005,Units,",
          "D had error: java.lang.OutOfMemoryError: Java heap space",
          "\"E, f had error: x\"",
          "\"G, h Comments: None (2 Tables)\"", "\"  r: USA\"", "\"G, h\"", "input,region,2005,Units,",
          "a,Global,1.0,EJ,",
          "I", "scenario,region,2005,Units,",
          "J Comments: None (1 Table)", "\"  scenario: s,date=1,   region: USA\"", "J",
          "Primary Fuel,region,2005,Units,", "a,Global,1.0,EJ,")
  expect_identical(.write_mi_block_starts(mi), c(1L, 4L, 6L, 7L, 8L, 13L, 15L))
})
