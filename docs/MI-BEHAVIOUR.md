# ModelInterface behaviour reproduced by the engine

Each entry names the ModelInterface (MI) source at
[JGCRI/modelinterface 97655554](https://github.com/JGCRI/modelinterface/tree/97655554654a61ee684e6fb8ee6545a180ec47f6),
the R function that reproduces it, and how it is checked. "Pilot" means the 50-query ModelInterface batch on
a GCAM 9 test run (GCAM 9 catalogue, all regions), compared line by line.

## Reading the query file

| Rule | MI source | R | Check |
|---|---|---|---|
| Whitespace-only text nodes are dropped when the query file is read | ParseFilter.java; DbViewer.readQueries | `.catalogue_first_value()` | pilot |
| Each child (axis1, axis2, xPath, comments) takes the value of its first remaining child node | QueryGenerator.java:173-233 | `.catalogue_spec_node()` | pilot |
| `axis[@attr]` is split with fixed character offsets | QueryGenerator.parseAxisLevel, :1290-1298 | `.catalogue_axis_level()` | test-xpath.R |
| A repeated rewrite `from` keeps the last `to` (HashMap) | QueryGenerator.java:188-203 | `.catalogue_spec_node()` | - |
| Calculated queries: the run-function regex, and declare/FLWOR/constructors/aggregates/div/collection()/if | QueryGenerator.java:1484-1486; research classifier | `.catalogue_classify()` | GCAM 9 catalogue 370/11 |

## Assembling the query

| Rule | MI source | R | Check |
|---|---|---|---|
| Default builders prefix `region/` (no regions, or regions[0] is Global), else `region[ (@name='A') or ... ]/` | QueryGenerator.defaultCompleteXPath, :1000-1020 | `.evaluate_complete_xpath()` | test-xpath.R, pilot |
| Market queries: raw xPath when the last region is Global; otherwise ContainedRegion is inserted at the first `]/`, and only the first two `]/` pieces are kept | MarketQueryBuilder.java:274-296 | `.evaluate_complete_xpath()` | test-xpath.R, pilot |
| Climate queries ignore regions | ClimateQueryBuilder.java:159-162 | `.evaluate_complete_xpath()` | pilot |
| Cost curves use CostCurvesInfo paths | CostCurveQueryBuilder.java:212-263 | `.evaluate_complete_xpath()` | pilot (no results) |
| Union branches are split on `\s*\|\s*` after the region prefix, so only the first branch carries it | StandardQueryBinding.java:49-68 | `.evaluate_bind()` | test-xpath.R |
| Scenario filter: name and date | StandardQueryBinding.java:69-91 | `.evaluate_bind()` | pilot |
| All regions = region names in document order of first occurrence | DbViewer.getRegions | `.evaluate_all_regions()` | pilot |
| Batch: named regions run together, Global runs again on its own; all-regions overrides both | BatchWindow.java:321-372 | `gpq_batch()`, `.evaluate_region_sets()` | pilot |
| Batch without scenarios runs the last scenario in the database | DbViewer.java:1872-1888 | `gpq_batch()` | pilot |

## Collapse list and labels

| Rule | MI source | R | Check |
|---|---|---|---|
| Builder default collapse lists | each builder's getDefaultCollpaseList | `.evaluate_collapse_list()` | test-xpath.R |
| The collapse regex runs over the raw xPath (comments included); only the first occurrence is removed | QueryGenerator.createCollapseList, :1251-1271 | `.evaluate_collapse_list()` | test-xpath.R |
| type = @type, else the tag; node and year levels match on type or tag; the deepest match wins | QueryGenerator.java:823-885 | `.label_contrib()`, `.label_results()` | pilot |
| getAllAttr: name first, then sorted attributes except name/type/unit/year unless shown | XMLDB.java:327-344 | `.label_all_attr()` | pilot |
| A level is kept unless it is an axis level, a Global-mode region, attribute-less, or collapsed; rewrites are keyed by the full label | QueryGenerator.java:868-883 | `.label_contrib()` | pilot |
| Demographics and GDP labelling (Global value, ageGroup, male/female levels) | DemographicsQueryBuilder.java:388-458; GDPQueryBuilder.java:211-264 | `.label_contrib()` | pilot |
| Climate presets the node value to the result's tag | ClimateQueryBuilder.java:169-172 | `.label_results()` | pilot |

## Accumulation and table

| Rule | MI source | R | Check |
|---|---|---|---|
| "Could not determine how to categorize the results" when an axis value is missing | ComboTableModel.java:856-860 | `.table_block()` | - |
| sumAll gives "All <axis1>"; the node rewrite follows; a rewrite to "" drops the value | ComboTableModel.java:867-878 | `.table_block()` | - |
| Units: the first seen per row, else "None Specified" | ComboTableModel.java:883-888 | `.table_block()` | pilot |
| Java parseDouble on the stored text; `-nan(ind)` gives MI's NumberFormatException line | ComboTableModel.java:896 | `.table_java_double_ok()` | pilot (food demand per capita) |
| Sums: first value, then left-to-right double addition in result order (never R sum()) | ComboTableModel.java:897-899 | `.table_ordered_sum()` | test-table.R, pilot |
| No results: "The query returned no results." | ComboTableModel.java:913-915 | `.table_block()` | pilot |
| Year columns: default years plus years seen, sorted as strings, minus 1975 when remove1975; then Units | ComboTableModel.java:917-920; BaseTableModel.java:714-744 | `.table_wide()`, `.table_properties()` | pilot |
| Row order: paths in sorted map order, each path's row emitted at its first leaf key; deeper maps after that key are skipped | ComboTableModel.recAddTables, :280-331 | `.table_wide()` | pilot |
| Labels split by StringTokenizer on "~" then "@"; a token without exactly two parts is dropped; short rows give "N/A" | ComboTableModel.java:296-325, :403-407 | `.table_wide()` | test-table.R |
| Rows: every (path, node value) that received a value; empty cells are 0.0 | ComboTableModel.java:820-834, :388-390 | `.table_wide()` | pilot |

## Batch CSV

| Rule | MI source | R | Check |
|---|---|---|---|
| Title quoted only when it holds a comma; a comma after every cell; "region,"/"Global," inserted when no column is named region | BaseTableModel.exportToText, :664-702 | `.write_mi_block_lines()` | pilot |
| Error blocks: "<title> had error: <exception>" | BatchWindow.java:595-599 | `.write_mi_block_lines()` | pilot |
| Numbers in Java Double.toString layout from shortest round-trip digits | BaseTableModel.java:691 | `.table_number_text()` | test-table.R, pilot |
| CRLF line ends on Windows | BaseTableModel.java:665 | `gpq_write_mi_csv()` | pilot |

## Further rules

| Rule | MI source | R | Check |
|---|---|---|---|
| Scenario items are chosen as MI chooses them (last match of a name, or the last scenario when none is given); the (name, date) filter then reads every document with that pair, once, in database order, so duplicate documents are summed | DbViewer.java:1869-1888; ScenarioListItem.findClosestScenario; StandardQueryBinding.java:73-91 | `gpq_batch()`, `.evaluate_block()`, `.evaluate_expand_docs()`, `.rgcam_records()` | review |
| batchQuerySplitRunsInDifferentSheets: one run per scenario, scenario outer, queries inner | DbViewer.java:1819, 1844-1845, 1911-1920; BatchWindow.java:300-302 | `gpq_batch()` | review |
| Inline `<queries>` in the batch command; both a queryFile and inline queries is an error | DbViewer.java:1831-1832, 1891-1903 | `gpq_batch()` | review |
| Each aQuery uses the LAST child element that constructs as a query | BatchWindow.java:322-345 | `gpq_batch()` | review |
| Cases where MI writes no CSV: no scenario found, no aQuery, an aQuery without regions, every value of a block rewritten to "" (without chartLabelColumn) | DbViewer.java:1883-1885; BatchWindow.java:358-372; BaseTableModel.java:675 | `gpq_batch()`, `.table_block()` | review |
| A query without axis1 or axis2 gives "Could not find a valid query to run." | QueryGenerator.isValid | `.evaluate_block()` | review |
| A NaN value is the text "nan" (a text node), which gives MI's NumberFormatException line | ComboTableModel.java:896; FORMAT.md | `.evaluate_step()`, `.evaluate_text_value()` | test-table.R |
| Element results (a final element step, or node() over elements) are labelled from their parent and give "java.lang.NullPointerException", after the categorize and rewrite checks | ComboTableModel.java:850-899 | `.evaluate_branch()`, `.table_block()` | test-table.R |
| Only a value that a node-level rewrite turns into "" is dropped; a rewrite key "" applies | ComboTableModel.java:873-878; QueryGenerator.java:188-203 | `.table_block()`, `.label_rewrite()` | test-table.R |
| "Units" takes its place in the TreeSet of year keys (string order), not always last | ComboTableModel.java:917-920, :935 | `.table_wide()`, `.write_mi_block_lines()` | test-table.R |
| defaultYearList is split like Java String.split (trailing empty fields dropped) | BaseTableModel.java:714-744 | `.table_properties()` | test-table.R |
| Label rows without a valid token are dropped while every value map stays, and label row b pairs with value map b | ComboTableModel.java:285, :323-325, :377-383 | `.table_wide()` | review |
| Demographics and GDP pass no showAttribute list for kept levels | DemographicsQueryBuilder.java:430-445; GDPQueryBuilder.java:244-256 | `.label_contrib()` | review |
| Cost-curve queries: regions[0] with no regions is an ArrayIndexOutOfBoundsException; cost-curve results are reported as unsupported (their labelling is not implemented) | CostCurveQueryBuilder.java:212-329 | `.evaluate_complete_xpath()`, `.evaluate_block()` | review |
| `group="true"` queries are printed as a MultiTableModel: a "<title> Comments: <comments or None> (N Tables)" line ("(1 Table)" for one or none), then per result path its label line ('/' as ",   ", '@' as ": ", first two characters dropped), the bare title, the header and the rows. The first path level (scenario) comes in order of first result (LinkedHashMap), deeper levels in key order; one shared set of year columns; a sub-table holds only its own rows, then Total, the left-to-right sum of every value of the sub-table in result order (not of the printed rows), with the unit of the row of the last value. Reproduced for recipe results (the three group queries of GCAM 9's catalogues are calculated); native group queries are refused as unsupported | BatchWindow.java:193; MultiTableModel.java:296-384, 530-711; NewDataTableModel.java:214-323 | `.table_multi()`, `.write_mi_block_lines()`, `.evaluate_block()` | test-recipes.R, test-store.R |
| Predicates follow BaseX's evaluation order: and/or run left to right and stop once a node's result is known; against a number, a node's items are cast in document order and the first true comparison wins. BaseX merges an or's =/!= comparisons that share an operand after its own rewrites (`X = 'a' or Y or X = 1` runs as `X = ('a', 1) or Y`; './@a' is '@a'; 'b[. = v]' is 'b = v'), with any second operand, so their errors fall on other nodes. This rewrite is not reproduced: an or holding two or more comparisons with one operator (anywhere inside it) is refused when reached, unless each is a plain path or name() against a string literal, where merging cannot raise an error. All 1,895 or-nodes of the native queries in the GCAM 9 catalogues tested are of that plain form | XPath 2.0 general comparisons; BaseX 9.5 And/Or, CmpG and its or-rewrite (checked 1 December 2026) | `.evaluate_bool()`, `.evaluate_is_simple()`, `.evaluate_cmp()`, `.evaluate_check_or()` | test-xpath.R |
| Refused when reached for a node, because BaseX raises an XPath error there whose message is not reproduced: a node value that is not an xs:double literal compared with a number (FORG0001; only tab, LF, CR and space are trimmed); a string literal, string(), name() or local-name() compared with a number, and contains(), starts-with(), ends-with() or matches() given a number (XPTY0004); those four functions and string() given more than one item for a node, and index-of() given none or more than one search item (XPTY0004) | XPath 2.0 / F&O function signatures | `.evaluate_compare()`, `.evaluate_cmp()`, `.evaluate_check_cmp()`, `.evaluate_single_items()`, `.evaluate_fn()` | test-xpath.R, test-store.R |
| Refused, because the answer is not reproduced: the string value of an element with child elements inside a predicate (through a path, '.', node() or string()); comparisons with a literal sequence; a third argument (flags or a collation) of contains(), starts-with(), ends-with(), matches() or index-of(), unless it is the default (the codepoint collation; empty matches() flags); '..' or parent::node() above the scenario element (the document node), also as a result; '//' before '.' or '..'; a query path starting with '//' (MI's query would hold '///'). Answered as XPath does: existence tests ('.', node(), a path); self::text() and parent::text() are empty; parent::node() and '..' (with predicates) are the parent; parent::* of the scenario element is empty; string() of an empty path is ""; NaN != x is true; a path reaching one node twice gives it once; numeric members of index-of()'s sequence never equal a node value; index-of((), x) is empty | XPath 2.0 | `.evaluate_relpath()`, `.evaluate_step()`, `.evaluate_string_values()`, `.evaluate_operand()`, `.xpath_parse_step()` | test-xpath.R, test-store.R |
| Known conservative refusals (BaseX answers, the engine refuses): inside a nested path predicate such as e[b[@x > 5]], every b is evaluated, while BaseX stops at the first match, so a value that cannot be cast after that match is refused; an element with child elements anywhere in a compared path is refused even after a true comparison; contains(x, '') and "x and false()" / "x or true()" with a multi-item x, and "A and (B or A)", which BaseX simplifies before evaluating. No native catalogue query uses these forms | BaseX 9.5 checks, 1 December 2026 | - | review |
| gpq_compare_mi() finds a group query's block by its "<title> Comments: " line (quoted when it holds a comma) | MultiTableModel.java:681-701 | `gpq_compare_mi()`, `gpq_batch()` | review |
| ModelInterface's batch CSV is held in memory until the end: a run whose CSV exceeds roughly 0.5 GB fails with OutOfMemoryError at 4 GB of heap and writes no file; reference runs are therefore split into parts of about 80 MB | BatchWindow.java:571-617 | - | full GCAM 9 run, 1 December 2026 |

## rgcam mode

| Rule | Source | R | Check |
|---|---|---|---|
| Query text normalised (newlines removed, then whitespace runs collapsed) | rgcam runQuery.localDBConn | `.rgcam_run()` | - |
| QueryRow labelling: node level rewritten, year row before node row for a node matching both, the `attr != ""` reference test, collapsed nodes give no column | QueryGenerator.java:893-999 | `.rgcam_label()` | - |
| RunMIQuery records: header from the first record (Units first), one reused row array, a record with an empty label is skipped | RunMIQuery.java:120-197 | `.rgcam_records()` | test-rgcam.R |
| When MI throws (no scenario, NullPointerException, ArrayIndexOutOfBounds), rgcam reads an empty file and returns its empty table with a warning | rgcam runQuery.localDBConn, miquery_post | `.rgcam_run()` | - |
| miquery_post (group sum) and table.cleanup (lower-case names, scenario split into scenario and rundate) | rgcam | `.rgcam_post()` | test-rgcam.R |
| Not reproduced: the ListIterator early return when axis1 and axis2 keys are equal and one node has results at two depths | QueryGenerator.java:895-903 | - | known limitation |
