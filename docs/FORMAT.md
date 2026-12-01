# Store format: gcam-compact-nodes-v1

A store holds one GCAM BaseX database as Parquet: one folder per scenario document plus a collection file.
This is the format of the Parquet stores that gcamparquetMI reads and writes.

## Folders and JSON files

```
<database>_pqt/
  collection.json                 format "gcam-compact-collection-v1", ready, name, scenarios[]
  .gse-conversion-owner.json      optional; "published": false means the conversion is unfinished
  <scenario>_<4 hex>/
    dataset.json                  format "gcam-compact-nodes-v1", status "ready", data_path, structure_path, ...
    <database>.parquet            node file (data_path)
    <database>_lookup.parquet     lookup file (structure_path)
```

- `collection.json` `scenarios[]`: `folder` (relative), `name`, `date` (GCAM's year-day-month form, e.g.
  `2026-23-9T22:39:04+09:00`), `document`, `document_id` (SHA-256). The order is the database's document order.
- Files are found only through the relative fields `folder`, `data_path` and `structure_path`. Absolute paths
  recorded in these files describe the machine that wrote them and are ignored.
- `dataset.json` `row_count` is the node file's row count; `publication.files.<file>.bytes` the file sizes.
- `dataset.json` `years` lists every year that appears as an attribute (annual from 1700); model periods come
  from the `model-year` nodes instead.

## Node file: one row per element, 22 columns

| Column | Type | Meaning |
|---|---|---|
| `id` | int32 | Element-only preorder number; the scenario element is 0 |
| `parent` | int32 | Parent id; -1 for the scenario element |
| `depth` | int16 | 0 for the scenario element |
| `end_id` | int32 | Exclusive end of the subtree (ids `id+1 .. end_id-1` are descendants); NULL for leaves |
| `d2_id` .. `d5_id` | int32 | Id of the ancestor at depth 2..5; -1 when the element is not below that depth |
| `tag` | string | Element name |
| `name`, `type`, `unit` | string | Attributes; NULL = absent, `''` = present and empty |
| `year`, `vintage` | int16 | Attributes, only when canonical integers; otherwise kept in `other_attrs` |
| `other_attrs` | string | JSON object of the remaining attributes |
| `attr_order` | string | Original attribute order |
| `value` | float64 | The text parsed as a double (correctly rounded) |
| `text` | string | The text, kept only when it differs from Python `repr(value)` or is not a number (e.g. `-nan(ind)`) |
| `region`, `level3`, `level4`, `level5` | string | Position-based labels; never used as sector or subsector labels |

The file is sorted by (`tag`, `region`, `id`) in 65,536-row groups with zstd compression, so a tag filter reads
only the row groups of that tag. Integer columns use DELTA_BINARY_PACKED.

## Lookup file: internal elements in id order

Columns `id`, `parent`, `tag`, `type`, `name`, `year`, `vintage`, `unit`, `other_attrs`, `value`, `text`; one row
per element that has children (9,073,849 rows for a 33.2-million-row test run), 16,384-row groups.

## Text of an element

The text of a leaf is `text` when present, else Python `repr(value)`. ModelInterface parses that text with Java
`Double.parseDouble`; texts it rejects (such as `-nan(ind)`, `nan`, `inf`) give its NumberFormatException line.

## Files written by gcamparquetMI (`gpq_convert()`)

The logical format is the same; the files differ only in physical encoding and in footer metadata, which v1 readers
ignore.

- Written by the duckdb R package (one internal `COPY` per file): zstd level 6, Parquet version 2 pages (integers in
  DELTA_BINARY_PACKED or dictionary encoding), 65,536-row groups for the node file and 16,384 for the lookup file,
  in the order described above.
- Footer key-value metadata, prefix `gcam_compact.`: `format`, `text_rule` (`python-repr`), `scenario`, `date`,
  `document` (BaseX document name), `document_index` (position in the database, from 1), `model_version`,
  `elements`, `basex_time` and `basex_fname` (inf.basex `TIME` and `FNAME`, for the stale-store warning), `sha256`
  and `bytes` (the document's serialization, checked against the written node file), `writer`.
- Folder names: the scenario name with characters other than letters, digits, `_`, `.`, `-` and space replaced by
  `_`, then `_` and the first 8 hex digits of the SHA-256 of the BaseX document name. `document_id` is the SHA-256 of
  the JSON list `["<document>", "<name>", "<date>"]` (as Python's `json.dumps` writes it).
- The serialization hashed is BaseX's "indent no" output: no declaration, attributes in stored order, text escaped
  for `&`, `<`, `>` and carriage return, attribute values also for `"`, tab and newline, `<x/>` for an element with
  neither text nor children.
