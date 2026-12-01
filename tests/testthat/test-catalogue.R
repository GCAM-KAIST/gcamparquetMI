test_that("query files are read the way ModelInterface reads them", {
  f <- tempfile(fileext = ".xml")
  writeLines(c(
    "<queries><queryGroup name='energy'>",
    "  <supplyDemandQuery title='a, b'>",
    "    <axis1 name='fuel'>input[@name]</axis1>",
    "    <axis2 name='Year'>demand-physical[@vintage]</axis2>",
    "    <xPath buildList='true' dataName='input' group='false' sumAll='false'>",
    "      <![CDATA[*[@type='sector']//input/demand-physical/node()]]></xPath>",
    "    <labelRewriteList append-values='false'><level name='input'>",
    "      <rewrite from='x' to='y'/><rewrite from='x' to='z'/></level></labelRewriteList>",
    "    <comments/>",
    "  </supplyDemandQuery>",
    "  <query title='calc'><axis1 name='a'>a</axis1><axis2 name='Year'>b</axis2>",
    "    <xPath>declare function local:f($x) { $x }; local:f(collection()/scenario)</xPath></query>",
    "</queryGroup></queries>"), f)
  cat <- gpq_catalog(f)
  expect_identical(cat$title, c("a, b", "calc"))
  expect_identical(cat$kind, c("native", "calculated"))
  expect_identical(cat$group, c("energy", "energy"))
  s <- .evaluate_spec(cat$xml[1])
  expect_identical(s$xpath, "*[@type='sector']//input/demand-physical/node()")   # first child: the CDATA
  expect_identical(unname(s$axis1), c("input", "name"))
  expect_identical(s$rewrite$maps[[1]][["x"]], "z")                               # HashMap: the last one wins
  expect_identical(gpq_find("a, b", cat)$position, 1L)
  expect_error(.catalogue_resolve("nope", cat), class = "gpq_error_query_not_found")
})
