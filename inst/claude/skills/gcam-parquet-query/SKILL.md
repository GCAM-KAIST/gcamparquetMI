---
name: gcam-parquet-query
description: Query GCAM output stored as Parquet (gcam-compact-nodes-v1 stores, folders ending in _pqt) with the gcamparquetMI R package, giving the same tables as ModelInterface. Use when the user asks for GCAM results (emissions, energy, land, prices, population, GDP, climate) from a GCAM database or its Parquet store.
---

# GCAM results from Parquet stores

The R package gcamparquetMI runs the GCAM-native queries of a ModelInterface query file (Main_queries.xml)
on a Parquet store and returns the same numbers as ModelInterface. Never write SQL; never start Java.

## Calling it

Rscript recorded at install: `{{RSCRIPT}}`

Locating Rscript, in this order: the environment variable `GPMI_RSCRIPT`; the path recorded above (the R that has
the package); `Rscript` on PATH; the newest standard install that has gcamparquetMI (Windows:
`C:/Program Files/R/R-*/bin/Rscript.exe`, then `%LOCALAPPDATA%/Programs/R/R-*/bin/Rscript.exe`); otherwise ask
the user.

```
"<Rscript>" --no-init-file -e "gcamparquetMI::gpq_cli()" <command> [--flag value ...]
```

stdout holds exactly one JSON object (the summary). Numbers are never in the JSON: read them from the files it
lists (`*_tidy.parquet` is the exact copy; `*_tidy.csv` keeps shortest round-trip digits; `*_mi.csv` is
ModelInterface's batch CSV). Read files as UTF-8.

| Command | Use |
|---|---|
| `doctor` | Check R, packages, free RAM. Run it first in a new session. |
| `info --db <store>` | Scenarios (name, date), regions, model periods, catalogue. |
| `search --text "<words>" --db <store>` | Ranked candidate queries. |
| `show --pos <n> --db <store>` | One query's definition, builder, axes and kind. |
| `query --db <store> --pos <n> --out <folder>` | Run one query. Optional: `--scenario <name>`, `--region <name>` (repeat the flag), `--mode tidy|mi|both`, `--expect-title "<title>"`, `--dry-run`. |
| `batch --db <store> --out <folder> --request <file.json>` | Several queries in one call (`{"queries": [...]}`). |
| `convert --db <BaseX database folder> [--out <folder>] --dry-run` | Shows the store a conversion would write (`target`) and the scenario documents. Then, only after the user confirms that target: the same command without `--dry-run`. Optional `--scenario <name>` (repeat the flag). Each scenario is checked byte for byte (SHA-256). |
| `export-basex --db <store> --out <new database folder>` | Writes a store back to a new BaseX database, for ModelInterface. Only when the user asks; the user names the database (the folder name). Use `--dry-run` first. |
| `gcamreport --db <store> --out <folder> --gcam-version <v>` | gcamreport's project file and standardized report. Ask the user for the GCAM version (e.g. `v9.1`); it cannot be read from the store. Use `--dry-run` first: it checks scenarios, regions and years and estimates time and memory. |

Exit codes: 0 ok, 1 internal, 2 usage, 3 not found, 4 ambiguous, 5 refused, 6 calculated query without a recipe,
7 ModelInterface itself would report an error, 8 verification failed. Errors carry `code`, `message`, `next` and
`candidates`.

## Workflow

1. `info` on the store: resolve the scenario (name and date), the regions and the model periods. Model periods
   come from the store (in GCAM 9.1, 2020 is not a period; 2021 is) - say so when the user asked for another year.
2. `search`, then pick: run the query when there is one clear candidate; when there are two or more plausible
   candidates, ask the user, recommending the native one. Never take the first candidate of an ambiguous list.
3. `query` with `--expect-title` set to the title you chose, into a results folder of the user's project.
4. Answer with the title, catalogue position, scenario and run date, regions, model periods, units, the files
   written, and the query's comments. Draw charts from the tidy file only.

## Guardrails

- Never write into a GCAM output folder, a BaseX database folder or a store; results go to a folder of the
  user's own (not Temp). The one exception is `convert`, which writes a new store folder (`<database>_pqt`) next
  to the BaseX database, or into `--out`, after the user confirmed that target.
- Never install or update packages; `doctor` reports what is missing.
- Run queries one at a time (each may need up to about 3 GB of RAM); prefer `batch` for several queries, and run
  long batches in the background.
- Calculated queries (exit 6) are not approximated: report them as not available.
- On exit 4 (ambiguous), ask the user; never take the first candidate. On exit 5 (refused), stop; never retry
  with other flags.
- Never clear caches, and never delete results or stores, unless asked.
- Follow the user's own CLAUDE.md rules for heavy jobs where they exist.
- Never edit Main_queries.xml. Never start the desktop interface unless asked.
- Never convert a database implicitly: `query` and `batch` never convert; run `convert` only after the user has
  confirmed the target shown by `convert --dry-run`. Run `export-basex` only when the user asks for it.
- `convert`, `export-basex` and `gcamreport` are long jobs (minutes, several GB of RAM): run them one at a time,
  in the background, after `doctor` shows enough free RAM.
