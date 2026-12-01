# gcamparquetMI

R package `gcamparquetMI`, version 0.2.0.

It runs the GCAM-native queries of a ModelInterface query file (`Main_queries.xml`) on GCAM output stored as
Parquet and returns the same tables as ModelInterface, and it converts GCAM BaseX databases to Parquet and back. No
Java is needed. It works from R, from rgcam scripts, from gcamreport, from a desktop window with the ModelInterface
layout, and from Claude Code.

Queries that compute new quantities from several model outputs (for example primary energy with CCS) are not run by
the engine. Three of them, the ones gcamreport needs, have R recipes; the others follow in release 3.

## Status

- **0.2.0** (second release) adds:
  - the converter: `gpq_convert()` (BaseX to Parquet) and `gpq_to_basex()` (Parquet to BaseX), checked byte for
    byte; `gpq_open(convert = "ask")` offers to convert a BaseX folder that has no store yet;
  - the desktop window `gpq_gui()`, shown in Microsoft Edge: scenario and region lists, the query tree, Run Query,
    the result grid, Batch File, "Compare with MI CSV", Import and Export of BaseX databases, and Manage DB (remove a
    run to the Recycle Bin, rename a run), also as `gpq_remove_scenario()` and `gpq_rename_scenario()`;
  - the gcamreport bridge `gpq_gcamreport()`, with recipes for gcamreport's 3 calculated queries (`gpq_recipes()`);
  - the command-line commands `convert`, `export-basex` and `gcamreport` for Claude Code.
- **0.1.1** fixed `gpq_compare_mi()` for a batch that holds fewer queries than ModelInterface's CSV.
- **0.1.0** (first release): the R API, the rgcam drop-in, the Claude Code skill and the equivalence check against
  ModelInterface.

Stores are `<database>_pqt` folders in the `gcam-compact-nodes-v1` layout, written by `gpq_convert()` or directly
by a GCAM build with the Parquet writer. Tested on Windows with R 4.4.2.

## Install

Needs R 4.4 or later with arrow, data.table, DBI, duckdb, jsonlite, Rcpp and xml2. Optional: rgcam (rgcam scripts),
gcamreport and callr (the gcamreport bridge), shiny and callr (the window).

From a clone of this repository (compiles C++, so Rtools 4.4 is needed):

```
git clone https://github.com/GCAM-KAIST/gcamparquetMI.git
R CMD INSTALL gcamparquetMI
```

The installed package is about 2.1 MB.

## Equivalence with ModelInterface and rgcam

`gpq_equivalence_report()` runs a ModelInterface batch file on a store and compares the engine's CSV with
ModelInterface's own CSV, block by block and line by line. On a GCAM 9 test run (33.2 million rows; reference
CSVs from GCAM's ModelInterface jar on Java 8, run on a BaseX copy rebuilt from the store):

| Batch | Native queries | Identical | Calculated (not run) | Not checked |
|---|---|---|---|---|
| GCAM 9 `Main_queries.xml`, all regions | 370 | 369 | 11 | 1: ModelInterface ran out of memory |
| GCAM 9, global region | 370 | 369 | 11 | 1: ModelInterface ran out of memory |
| GCAM 9, USA | 370 | 370 | 11 | |
| GCAM 9, USA, China and EU-15 together | 370 | 370 | 11 | |
| 50-query pilot | 50 | 50 | | |

Identical means the same CSV block, byte for byte. The block not checked is "outputs by tech" in both runs:
ModelInterface stopped on it with OutOfMemoryError at its 4 GB heap, so there is no reference to compare with.
A custom query ("inputs by sector" restricted to one sector, by sector and by input) is also identical to
ModelInterface's output.

In rgcam mode, `gpq_conn()` with `runQuery()` gives the same tables as rgcam 1.2.0 for 49 of the 50 pilot queries
and the same error for the 50th, with the same warnings. Through the gcamreport bridge, every table gcamreport
requested was `identical()` to rgcam 1.2.0's: 87 of 87 on the test run and 59 of 59 checked on a GCAM 9.1
Reference run to 2100, including the 3 recipes.

**Converter.** Each conversion, in either direction, rebuilds the serialization of every scenario document and
checks its SHA-256 against the source; a difference stops it. A store written directly by GCAM (a 2035 Reference
run, 78.3 million rows) went to BaseX and back with the same SHA-256 and document id, and query results identical
byte for byte; an 8-scenario store went to BaseX and back with identical row groups and SHA-256.

## Limits of this release

- Calculated queries run only through the rgcam route (`runQuery`, used by gcamreport) and only for the 3 with a
  recipe. In `gpq_query()`, `gpq_batch()`, the command line and the window they are reported as not run; release 3
  adds the remaining recipes and runs them everywhere.
- Queries marked `group="true"` (ModelInterface's multi-table layout) are refused; in GCAM 9's catalogue all such
  queries are calculated queries.
- XPath forms beyond those the GCAM catalogues use are refused where BaseX raises an error or the engine does not
  reproduce BaseX's answer; [docs/MI-BEHAVIOUR.md](docs/MI-BEHAVIOUR.md) lists them. Cost-curve results are reported
  as unsupported.
- Memory and time: a query needs up to about 3.4 GB on the test run. The converter holds one scenario document
  at a time (about 0.7 GB plus 38 MB per million rows) and took 3-10 min per document of 33-49 million rows on the
  test laptop. The gcamreport bridge took 4.0 min and 5.3 GB for 3 regions of a 2100 run. Release 3 caps the
  converter's memory and speeds up its write.
- Tested on Windows with R 4.4.2 only.

## Use from R

```r
library(gcamparquetMI)
db  <- gpq_open("C:/gcam/output/database_basexdb_pqt")            # or the BaseX folder path
cat <- gpq_catalog("C:/gcam/output/queries/Main_queries.xml")
gpq_find("co2 emissions by region")

x  <- gpq_query(db, "CO2 emissions by region")                     # long table: one row per value
mi <- gpq_query(db, "CO2 emissions by region", output = "mi")      # ModelInterface's table
gpq_write_mi_csv(mi, "co2.csv")                                     # ModelInterface's batch CSV

# a ModelInterface batch file, and the comparison with ModelInterface's own CSV
res <- gpq_batch("batch.xml", db = db)
gpq_compare_mi(res, "mi.csv")

# conversion, both ways
st <- gpq_convert("C:/gcam/my-run/output/database_basexdb")        # writes database_basexdb_pqt next to it
gpq_to_basex(st, "C:/gcam/my-run/output/database_restored")         # a new BaseX database, named by you

# the window, and gcamreport
gpq_gui(st)
gpq_gcamreport(st, "C:/projects/my-report", GCAM_version = "v9.1")
```

rgcam scripts change one line: `conn <- gpq_conn(dbPath, dbFile)` instead of `localDBConn(dbPath, dbFile)`; then
`addScenario(conn, ...)` and `runQuery(conn, ...)` work as before, without Java.

## Use from Claude Code

`gpq_install_skill()` installs the `gcam-parquet-query` skill; the skill calls
`Rscript --no-init-file -e "gcamparquetMI::gpq_cli()" <command> ...`, which prints one JSON summary and writes the
numbers to files. Commands: `doctor`, `info`, `search`, `show`, `query`, `batch`, `convert`, `export-basex` and
`gcamreport`. The skill converts or exports only when you ask, and shows the target first.

## Documentation

- [docs/FORMAT.md](docs/FORMAT.md): the store format.
- [docs/MI-BEHAVIOUR.md](docs/MI-BEHAVIOUR.md): the ModelInterface rules the engine reproduces, with their source
  lines and checks.

## Repository layout

- `R/`: package code; `src/`: the C++ BaseX reader and writer; `inst/app/`: the window; `inst/claude/skills/`: the
  Claude Code skill; `tests/`: tests; `docs/`: format and behaviour notes. Tests that need a GCAM database use the
  v1 store named by the environment variable `GPQ_TEST_STORE` (a GCAM 9 run to 2100 with the core regions) and
  are skipped when it is not set.

## License

Educational Community License 2.0 (ECL-2.0). Copyright KAIST IAM Group. See [LICENSE](LICENSE).
