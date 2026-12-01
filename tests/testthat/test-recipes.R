# Recipes for gcamreport's 3 calculated queries.
# Tests that need a GCAM database use the v1 store named by the environment variable GPQ_TEST_STORE (a GCAM 9
# run to 2100 with the core regions) and are skipped when it is not set.
store <- Sys.getenv("GPQ_TEST_STORE", file.path(tempdir(), "no_store_pqt"))

test_that("numbers are written as BaseX 9.5 writes xs:double", {
  # left: values computed in XQuery; right: string() of them in BaseX-9.5.0.jar (rgcam's bundled copy)
  x <- c(0.000123456789012345678, 123456.789012345678, 1234567.89012345678, 1e-7 / 3, 0 / 0, 1 / 0, -1 / 0, 5,
         1.5e20, 0.1 + 0.2, 3.0 * 1.1, 1e6, 999999.9999999999, 0.001 / 7, 123456, 1e5, 999999, 1e-6, 9.99e-7,
         1.0000000000000002e-6, -2.5, -0, 0, 1e15, 0.5, 1, 2 / 3, -1e-7, 1.0e-5 / 3, 0.0001 / 3, 0.01 / 3, 0.1 / 3,
         1 / 3, 10 / 3, 99999.99 / 7, 4.35 * 100)
  basex <- c("0.00012345678901235", "123456.78901234567", "1.2345678901234567E6", "3.3333333333333334E-8", "NaN",
             "INF", "-INF", "5", "1.5E20", "0.30000000000000004", "3.3000000000000003", "1.0E6", "999999.9999999999",
             "0.00014285714285714", "123456", "100000", "999999", "0.000001", "9.99E-7", "0.000001", "-2.5", "-0",
             "0", "1.0E15", "0.5", "1", "0.6666666666666666", "-1.0E-7", "0.00000333333333333",
             "0.00003333333333333", "0.00333333333333333", "0.03333333333333333", "0.3333333333333333",
             "3.3333333333333335", "14285.712857142858", "434.99999999999994")
  expect_identical(.recipes_text(x), basex)
  expect_identical(.recipes_num(c("NaN", "INF", "-INF", "0.000001", "1.0E6", "-0")), c(NaN, Inf, -Inf, 1e-6, 1e6, -0))
  # carries through 9s and "5" tails decided by the binary value (BaseX-9.5.0.jar, same values)
  y <- c(0.009999999999999998, 0.00999999999999999 + 2e-18, 0.0000099999999999999995, 0.012345678901234565,
         0.012345678901234575, 0.0012345678901234565, 1.25e-5, 0.1234567890123456 / 1000)
  expect_identical(.recipes_text(y), c("0.01", "0.00999999999999999", "0.00001", "0.01234567890123456",
                                       "0.01234567890123458", "0.00123456789012346", "0.0000125",
                                       "0.00012345678901235"))
})

test_that("left-to-right sums are plain double additions", {
  expect_identical(.recipes_sum(numeric()), 0)
  expect_identical(.recipes_sum(c(1e16, 1, 1)), (1e16 + 1) + 1)
  expect_identical(.recipes_gsum(c(1L, 2L, 1L), c(1, 2, 3), 3L), c(4, 2, 0))
})

test_that("gpq_recipes() lists the three gcamreport recipes with their provenance", {
  r <- gpq_recipes()
  expect_identical(r$id[1:3], c("primary_energy_ccs", "land_allocation_crop_water", "co2_sector_nobio_exres"))
  expect_identical(r$provenance, paste0("recipe:", r$id, "@1"))
  expect_true(all(nchar(r$sha256) >= 64))
  expect_true(all(c("tolerance", "max_rel_diff", "title") %in% names(r)))
})

test_that("recipes are found by the hash of the exact query text, never by title alone", {
  skip_if_not_installed("gcamreport")
  skip_if_not_installed("digest")
  q <- gcamreport::queries_general_v9.1
  gr <- gpq_recipes()[1:3]                         # the gcamreport recipes
  ids <- vapply(gr$title, function(t) .recipes_find(q[[t]]$query)$id, "")
  expect_identical(unname(ids), gr$id)
  # whitespace is normalised as rgcam does it
  expect_identical(.recipes_find(gsub(" ", "  ", q[["land allocation by crop and water source"]]$query))$id,
                   "land_allocation_crop_water")
  # a changed definition with the same title is not run by the old recipe
  changed <- sub("0.001", "0.002", q[["primary energy consumption with CCS by region (direct equivalent)"]]$query,
                 fixed = TRUE)
  expect_null(.recipes_find(changed))
  # v7.0's definitions differ
  q70 <- gcamreport::queries_general_v7.0
  expect_null(.recipes_find(q70[["land allocation by crop and water source"]]$query))
})

test_that("a calculated query without a recipe is refused in rgcam mode", {
  skip_if_not(dir.exists(store), "GPQ_TEST_STORE is not set to a store on this machine")
  skip_if_not_installed("gcamreport")
  db <- gpq_open(store)
  q <- gcamreport::queries_general_v9.1[["primary energy consumption with CCS by region (direct equivalent)"]]$query
  changed <- sub("0.001", "0.002", q, fixed = TRUE)
  expect_error(.rgcam_run(db, changed, gpq_scenarios(db)$name[1], character()), class = "gpq_error_calculated_query")
})

test_that("every registered recipe text has its own hash", {
  r <- gpq_recipes()
  h <- unlist(strsplit(r$sha256, ",", fixed = TRUE))
  expect_false(anyDuplicated(h) > 0)
  expect_true(all(c("primary_energy_avg_fossil", "primary_energy_direct", "primary_energy_direct_usa",
                    "floorspace_per_capita", "co2_assigned_sector_nobio_exres", "h2_mhdv_by_fuel",
                    "delivered_gas_by_fuel", "ldv_energy_by_fuel") %in% r$id))
})
