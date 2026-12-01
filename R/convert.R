# Conversion between GCAM BaseX databases and gcam-compact-nodes-v1 Parquet stores, without Java.
# BaseX -> Parquet: the C++ reader (src/basex_read.cpp) reads one scenario document in order into compact
# id-ordered arrays (about 26 bytes per element) while streaming the document's serialization into SHA-256, then
# emits the v1 rows in batches already in the node file's (tag, region, id) order, and the lookup rows in id order.
# The batches go to one intermediate file each, which the duckdb R package copies into the final file (one internal
# COPY per file; users never see SQL). The SHA-256 is then recomputed from the written node file and must equal the
# reader's.

.convert_format <- "gcam-compact-nodes-v1"
.convert_text_rule <- "python-repr"
.convert_meta_prefix <- "gcam_compact."

.convert_types <- function() {
  s <- arrow::utf8()
  i <- arrow::int32()
  h <- arrow::int16()
  list(parent = i, depth = h, tag = s, name = s, type = s, year = h, vintage = h, unit = s, other_attrs = s,
       attr_order = s, value = arrow::float64(), text = s, region = s, level3 = s, level4 = s, level5 = s, id = i,
       end_id = i, d2_id = i, d3_id = i, d4_id = i, d5_id = i)
}

.convert_fields <- function(columns) do.call(arrow::schema, .convert_types()[columns])

# The intermediate files keep the reader's dictionaries (no string materialisation) and int32 integers; the duckdb
# copy casts depth, year and vintage to int16.
.convert_small_ints <- c("depth", "year", "vintage")
.convert_fields_tmp <- function(columns) {
  ty <- .convert_types()[columns]
  for (k in names(ty)) {
    if (ty[[k]]$Equals(arrow::utf8())) ty[[k]] <- arrow::dictionary(arrow::int32(), arrow::utf8())
    if (k %in% .convert_small_ints) ty[[k]] <- arrow::int32()
  }
  do.call(arrow::schema, ty)
}

#' Convert a GCAM BaseX database to a Parquet store
#'
#' Reads a GCAM BaseX output database in place, read-only and without Java, and writes a standard
#' `gcam-compact-nodes-v1` store (`<database>_pqt/<scenario>_<8 hex>/`), one folder per scenario document. Each
#' scenario's serialization SHA-256 is computed while reading and again from the written Parquet file; the store is
#' published only when the two agree and the BaseX files are unchanged.
#'
#' The store is built in `<database>_pqt.partial` and renamed at the end; `<database>_pqt.lock` stops a second
#' process from converting the same database at the same time. An existing store is never overwritten.
#'
#' Progress is reported with messages of class `gpq_message_progress` (hidden by [suppressMessages()]) carrying the
#' fields `step` (`"read"`, `"write"`, `"check"`, `"done"`), `share` (0 to 1 of the whole job) and `scenario`.
#'
#' @param basex_dir The BaseX database folder (holding `inf.basex` and `tbl.basex`).
#' @param store_dir Folder in which `<database>_pqt` is written; by default the folder holding `basex_dir`.
#' @param scenarios Scenario names to convert; `NULL` converts every scenario document.
#' @return The new store, opened with [gpq_open()]. Its attribute `conversion` is a data frame with one row per
#'   scenario: `scenario`, `document` (BaseX document name), `rows`, `bytes` and `sha256` (the document's
#'   serialization), `verified` (the SHA-256 rebuilt from the written node file equals `sha256`; a difference stops
#'   the conversion, so a returned row is always `TRUE`), `read_seconds`, `write_seconds`, `check_seconds`, `seconds`
#'   and `path` (the scenario folder).
#' @export
gpq_convert <- function(basex_dir, store_dir = NULL, scenarios = NULL) {
  stopifnot(is.character(basex_dir), length(basex_dir) == 1L, !is.na(basex_dir))
  t0 <- proc.time()[["elapsed"]]
  src <- sub("/+$", "", normalizePath(basex_dir, winslash = "/", mustWork = FALSE))
  if (!.store_is_basex(src)) {
    .gpq_abort("gpq_error_not_a_database", sprintf("%s is not a BaseX database folder.", src), path = src,
               candidates = character())
  }
  parent <- if (is.null(store_dir)) dirname(src) else normalizePath(store_dir, winslash = "/", mustWork = TRUE)
  store <- file.path(parent, paste0(basename(src), "_pqt"))
  if (file.exists(store)) {
    .gpq_abort(NULL, sprintf("A folder already exists at %s; the converter never overwrites it.", store), path = store,
               next_step = "Open it with gpq_open(), or remove or rename it, or choose another store_dir.")
  }
  release <- .convert_lock(paste0(store, ".lock"), src)
  on.exit(release(), add = TRUE)
  pre <- .convert_preflight(src)
  docs <- pre$docs[pre$docs$root %in% "scenario", , drop = FALSE]
  skipped <- setdiff(pre$docs$document, docs$document)
  if (length(skipped)) .gpq_inform(sprintf("Skipping %d document(s) that are not scenarios: %s.", length(skipped),
                                           paste(skipped, collapse = ", ")))
  if (!is.null(scenarios)) {
    bad <- setdiff(scenarios, docs$name)
    if (length(bad)) {
      .gpq_abort("gpq_error_unknown_scenario", sprintf("The scenario '%s' is not in the database %s.", bad[1], src),
                 scenario = bad[1], candidates = .gpq_suggest(bad[1], unique(docs$name)))
    }
    docs <- docs[docs$name %in% scenarios, , drop = FALSE]
  }
  if (!nrow(docs)) .gpq_abort(NULL, sprintf("The database %s holds no scenario document.", src), path = src)
  partial <- paste0(store, ".partial")
  if (file.exists(partial)) unlink(partial, recursive = TRUE)   # left by an interrupted conversion; we hold the lock
  work <- file.path(partial, "_parts")
  dir.create(work, recursive = TRUE)
  done <- FALSE
  on.exit(if (!done) { gc(verbose = FALSE); unlink(partial, recursive = TRUE) }, add = TRUE, after = FALSE)
  results <- vector("list", nrow(docs))
  n <- nrow(docs)
  for (i in seq_len(n)) {
    prog <- function(text, step, frac) {
      .convert_progress(sprintf("%s (%d of %d) from %s: %s", docs$name[i], i, n, basename(src), text), step,
                        (i - 1 + frac) / n, docs$name[i])
    }
    results[[i]] <- .convert_document(src, pre$info, docs[i, ], partial, work, basename(src), store, prog)
  }
  gc(verbose = FALSE)   # arrow readers keep their files open until they are collected
  unlink(work, recursive = TRUE)
  if (!identical(.convert_snapshot(src), pre$snapshot)) {
    .gpq_abort("gpq_error_db_in_use", sprintf("The BaseX database %s changed during the conversion.", src), path = src,
               next_step = "Convert again when no GCAM run or BaseX process writes to it.")
  }
  col <- list(format = "gcam-compact-collection-v1", ready = TRUE, source = normalizePath(src, mustWork = TRUE),
              name = basename(src),
              scenarios = lapply(results, function(r) r$entry),
              selected_document_ids = I(vapply(results, function(r) r$entry$document_id, "")),
              published_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  .convert_write_json(col, file.path(partial, "collection.json"))
  gc(verbose = FALSE)
  if (!file.rename(partial, store)) .gpq_abort(NULL, sprintf("Could not rename %s to %s.", partial, store))
  done <- TRUE
  db <- gpq_open(store, convert = "never")
  attr(db, "conversion") <- .convert_result(results)
  .convert_progress(sprintf("Converted %d scenario(s) into %s in %.1f s; each SHA-256 verified.", nrow(docs), store,
                            proc.time()[["elapsed"]] - t0), "done", 1)
  db
}

# A progress message for callers that show progress (the GUI): class gpq_message_progress, with the step, the share
# of the whole job done (0 to 1) and the scenario.
.convert_progress <- function(text, step, share, scenario = NA_character_) {
  cond <- structure(class = c("gpq_message_progress", "message", "condition"),
                    list(message = paste0(text, "\n"), call = NULL, step = step, share = min(max(share, 0), 1),
                         scenario = scenario))
  message(cond)
}

# One row per scenario: the result columns of gpq_convert() and gpq_to_basex().
.convert_result <- function(res) {
  col <- function(k, type) vapply(res, function(r) r[[k]], type)
  data.frame(scenario = col("scenario", ""), document = col("document", ""), rows = col("rows", 0),
             bytes = col("bytes", 0), sha256 = col("sha256", ""), verified = col("verified", TRUE),
             read_seconds = col("read_seconds", 0), write_seconds = col("write_seconds", 0),
             check_seconds = col("check_seconds", 0), seconds = col("seconds", 0), path = col("path", ""),
             stringsAsFactors = FALSE)
}

# ---- Preflight, snapshot and lock ----------------------------------------------------------------------------------

.convert_snapshot <- function(src) {
  f <- sort(list.files(src, full.names = TRUE, all.files = TRUE, no.. = TRUE))
  i <- file.info(f)
  data.frame(file = basename(f), size = i$size, mtime = as.numeric(i$mtime), stringsAsFactors = FALSE)
}

# Refuse a database that BaseX is writing, that is open in another program, or that this reader cannot read.
.convert_preflight <- function(src) {
  busy <- function(what) {
    .gpq_abort("gpq_error_db_in_use", sprintf("The BaseX database %s is in use: %s.", src, what), path = src,
               next_step = "Close the program that has it open (a GCAM run, ModelInterface or BaseX) and try again.")
  }
  if (file.exists(file.path(src, "upd.basex"))) busy("BaseX is updating it (upd.basex exists)")
  files <- list.files(src, pattern = "\\.basex$", full.names = TRUE)
  open <- files[vapply(files, .basex_read_in_use, logical(1))]
  if (length(open)) busy(sprintf("%s is open in another program", basename(open[1])))
  snapshot <- .convert_snapshot(src)
  info <- tryCatch(.basex_read_info(src), error = function(e) {
    .gpq_abort(NULL, sprintf("The BaseX database %s cannot be read: %s", src, conditionMessage(e)), path = src)
  })
  storage <- unname(info$meta["STORAGE"])
  if (!identical(storage, "9.0.1")) {
    .gpq_abort(NULL, sprintf("The BaseX database %s has storage version %s; only 9.0.1 (BaseX 9.0 to 12) is read.",
                             src, storage), path = src)
  }
  size <- as.numeric(info$meta["SIZE"])
  if (is.na(size) || size * 16 > file.size(file.path(src, "tbl.basex"))) {
    .gpq_abort(NULL, sprintf("The BaseX database %s is incomplete: tbl.basex is shorter than its node count.", src),
               path = src)
  }
  if (!isTRUE(info$tbli_regular)) {
    .gpq_abort(NULL, sprintf("The BaseX database %s was updated in place (irregular page map), which is not read.",
                             src), path = src)
  }
  docs <- if (length(info$docs)) .basex_read_docs(src) else
    data.frame(pre = numeric(), size = numeric(), document = character(), root = character(), name = character(),
               date = character(), stringsAsFactors = FALSE)
  docs$position <- seq_len(nrow(docs))
  list(info = info, docs = docs, snapshot = snapshot)
}

# Take the conversion lock (a file created exclusively); returns the function that releases it. A lock left by a
# process that no longer runs on this machine is taken over.
.convert_lock <- function(lock, src) {
  me <- list(pid = Sys.getpid(), host = Sys.info()[["nodename"]],
             started_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"), source = src)
  for (attempt in 1:2) {
    con <- tryCatch(suppressWarnings(file(lock, open = "wx")), error = function(e) NULL)
    if (!is.null(con)) {
      writeLines(as.character(jsonlite::toJSON(me, auto_unbox = TRUE)), con, useBytes = TRUE)
      close(con)
      return(function() {
        held <- tryCatch(jsonlite::fromJSON(lock), error = function(e) list())
        if (identical(as.integer(held$pid), me$pid) && identical(held$host, me$host)) unlink(lock)
      })
    }
    held <- tryCatch(jsonlite::fromJSON(lock), error = function(e) list())
    if (attempt == 1L && .convert_lock_stale(held)) {
      unlink(lock)
      next
    }
    .gpq_abort("gpq_error_conversion_locked",
               sprintf("Another process (pid %s on %s, since %s) is converting this database; lock file %s.",
                       held$pid %||% "?", held$host %||% "?", held$started_utc %||% "?", lock),
               path = lock, next_step = "Wait for that conversion to finish. If none runs, delete the lock file.")
  }
}

.convert_lock_stale <- function(held) {
  if (is.null(held$pid) || !identical(held$host, Sys.info()[["nodename"]])) return(FALSE)
  if (!requireNamespace("ps", quietly = TRUE)) return(FALSE)
  pid <- as.integer(held$pid)
  if (!pid %in% ps::ps_pids()) return(TRUE)
  started <- as.POSIXct(held$started_utc %||% "", format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  created <- tryCatch(ps::ps_create_time(ps::ps_handle(pid)), error = function(e) NULL)
  !is.null(created) && !is.na(started) && as.numeric(created) > as.numeric(started) + 1
}

# ---- One scenario document -----------------------------------------------------------------------------------------

# Folder name of a scenario in a store: the name with unsafe characters replaced, plus the first 8 hex digits of the
# SHA-256 of the BaseX document name (as the original BaseX-to-Parquet converter names them).
.convert_folder_name <- function(name, document) {
  safe <- gsub("(*UCP)[^\\w. -]", "_", if (is.na(name)) "" else name, perl = TRUE)
  safe <- gsub("^[. ]+|[. ]+$", "", safe)
  safe <- substr(safe, 1L, 72L)
  if (!nzchar(safe)) safe <- "scenario"
  paste0(safe, "_", substr(.basex_read_sha256(if (is.na(document)) "" else document), 1L, 8L))
}

# JSON string as Python's json.dumps(ensure_ascii=False) writes it.
.convert_json_str <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  x <- gsub("\r", "\\r", x, fixed = TRUE)
  x <- gsub("\t", "\\t", x, fixed = TRUE)
  x <- gsub("\b", "\\b", x, fixed = TRUE)
  x <- gsub("\f", "\\f", x, fixed = TRUE)
  ctl <- gregexpr("[\001-\037]", x, perl = TRUE)
  regmatches(x, ctl) <- lapply(regmatches(x, ctl), function(m) sprintf("\\u%04x", utf8ToInt(paste(m, collapse = ""))))
  paste0("\"", x, "\"")
}

# The store's document id: SHA-256 of the JSON list [document, name, date].
.convert_document_id <- function(document, name, date) {
  .basex_read_sha256(paste0("[", paste(vapply(c(document, name, date), .convert_json_str, ""), collapse = ", "), "]"))
}

.convert_document <- function(src, info, doc, partial, work, db_name, store, prog = function(...) NULL) {
  t0 <- proc.time()[["elapsed"]]
  folder <- .convert_folder_name(doc$name, doc$document)
  dir <- file.path(partial, folder)
  dir.create(dir)
  data_name <- paste0(db_name, ".parquet")
  lookup_name <- paste0(db_name, "_lookup.parquet")
  node_schema <- .convert_fields_tmp(.store_node_columns)
  lookup_schema <- .convert_fields_tmp(.store_lookup_columns)
  lookup_tmp <- file.path(work, "lookup.parquet")
  sorted_tmp <- file.path(work, "nodes.parquet")
  refused <- function(e) {
    .gpq_abort(NULL, sprintf("The BaseX document %s (%s) cannot be converted: %s", doc$document, doc$name,
                             conditionMessage(e)), path = src)
  }
  prog("reading the BaseX document", "read", 0)
  x <- tryCatch(.basex_read_open(src, doc$pre), error = refused)
  # a document small enough to keep whole is read once; a larger one again in bounded passes (see basex_read.cpp)
  per_pass <- .convert_rows_per_pass()
  fin <- tryCatch(.basex_read_scan(x, "first", if (doc$size / 3.5 <= per_pass) per_pass else 0), error = refused)
  t_read <- proc.time()[["elapsed"]] - t0
  prog(sprintf("%.0f elements read in %.1f s", fin$elements, t_read), "write", 0.15)
  emit <- function(part, w, schema, share) {
    repeat {   # batches of 2^19 rows (whole multiples of both files' row groups); each batch's R and arrow memory
               # is collected before the next, so that batches do not pile up
      b <- if (part == "lookup") .basex_read_lookup(x, 524288) else .basex_read_nodes(x, 524288)
      if (is.null(b)) break
      w$write(arrow::arrow_table(b)$cast(schema))
      if (part == "nodes") {
        written <<- written + nrow(b)
        prog(sprintf("rows %.0f of %.0f sorted", written, fin$elements), "write", share(written / fin$elements))
      }
      rm(b)
      gc(verbose = FALSE, full = FALSE)
    }
  }
  written <- 0
  lw <- .convert_aligned(.convert_writer(lookup_tmp, lookup_schema, level = 1L), 16384L)
  nw <- .convert_aligned(.convert_writer(sorted_tmp, node_schema, level = 1L), 65536L)
  if (isTRUE(fin$kept_all)) {
    emit("lookup", lw, lookup_schema)
    emit("nodes", nw, node_schema, function(f) 0.2 + 0.35 * f)
  } else {
    for (a in seq(0, fin$elements - 1, by = per_pass)) {
      prog(sprintf("reading elements %.0f to %.0f again for the lookup file", a, min(a + per_pass, fin$elements)),
           "write", 0.15)
      tryCatch(.basex_read_scan(x, "lookup", a, min(a + per_pass, fin$elements)), error = refused)
      emit("lookup", lw, lookup_schema)
    }
    groups <- .basex_read_groups(x, 0.85 * per_pass)
    for (g in seq_len(nrow(groups))) {
      prog(sprintf("reading the document again for rows %s to %s", groups$first[g], groups$last[g]), "write",
           0.2 + 0.35 * written / fin$elements)
      tryCatch(.basex_read_scan(x, "group", g - 1L), error = refused)
      emit("nodes", nw, node_schema, function(f) 0.2 + 0.35 * f)
    }
  }
  lw$close()
  nw$close()
  .basex_read_close(x)
  gc(verbose = FALSE)
  model_version <- if (is.na(fin$model_version)) "" else trimws(fin$model_version)
  meta <- c(format = .convert_format, text_rule = .convert_text_rule, scenario = doc$name %|NA|% "",
            date = doc$date %|NA|% "", document = fin$document, document_index = as.character(doc$position),
            model_version = model_version, elements = format(fin$elements, scientific = FALSE),
            basex_time = unname(info$meta["TIME"]) %|NA|% "", basex_fname = unname(info$meta["FNAME"]) %|NA|% "",
            sha256 = fin$sha256, bytes = format(fin$bytes, scientific = FALSE),
            writer = paste("gcamparquetMI", utils::packageVersion("gcamparquetMI")))
  names(meta) <- paste0(.convert_meta_prefix, names(meta))
  data_file <- file.path(dir, data_name)
  lookup_file <- file.path(dir, lookup_name)
  prog("writing the node file", "write", 0.55)
  .convert_copy(sorted_tmp, data_file, .store_node_columns, 65536L, meta, work)
  prog("writing the lookup file", "write", 0.72)
  .convert_copy(lookup_tmp, lookup_file, .store_lookup_columns, 16384L, meta, work)
  gc(verbose = FALSE)
  unlink(c(sorted_tmp, lookup_tmp))
  t_write <- proc.time()[["elapsed"]] - t0 - t_read
  # verification: the serialization rebuilt from the node file, the row count and the per-tag counts
  prog("rebuilding the SHA-256 from the node file", "check", 0.75)
  v <- .convert_verify(data_file, function(f) prog("rebuilding the SHA-256 from the node file", "check", 0.75 + 0.2 * f))
  if (!identical(v$sha256, fin$sha256) || v$bytes != fin$bytes || v$rows != fin$elements) {
    .gpq_abort(NULL, sprintf(paste("The Parquet file written for %s does not reproduce the BaseX document:",
                                   "SHA-256 %s (%.0f bytes, %.0f rows) against %s (%.0f bytes, %.0f elements)."),
                             doc$name, v$sha256, v$bytes, v$rows, fin$sha256, fin$bytes, fin$elements))
  }
  counts <- fin$tag_counts[fin$tag_counts > 0]
  if (!identical(sort(names(counts)), sort(names(v$tag_counts))) ||
      any(counts[names(v$tag_counts)] != v$tag_counts)) {
    .gpq_abort(NULL, sprintf("The Parquet file written for %s has different per-tag row counts.", doc$name))
  }
  seconds <- proc.time()[["elapsed"]] - t0
  doc_id <- .convert_document_id(fin$document, doc$name %|NA|% "", doc$date %|NA|% "")
  files <- list()
  for (f in c(data_file, lookup_file)) {
    files[[basename(f)]] <- list(bytes = file.size(f), sha256 = .basex_read_sha256_file(f))
  }
  ds <- list(
    id = "scen", name = doc$name, format = .convert_format, ready = TRUE, status = "ready",
    data_path = data_name, structure_path = lookup_name,
    scenarios = list(list(name = doc$name, date = doc$date)),
    regions = I(fin$regions), years = I(fin$years),
    model_version = model_version, source_kind = "basex", source_bytes = fin$bytes, source_sha256 = fin$sha256,
    row_count = fin$elements, conversion_seconds = seconds, data_bytes = file.size(data_file),
    structure_bytes = file.size(lookup_file), mandatory_data_bytes = file.size(data_file) + file.size(lookup_file),
    verification = list(sha256 = v$sha256, bytes = v$bytes, rows = v$rows, seconds = v$seconds,
                        export_sha256 = fin$sha256, exact_xml_recovery = TRUE),
    original_unchanged = TRUE, finished_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    publication = list(method = "written-in-place", files = files),
    original_database = normalizePath(src, mustWork = TRUE), original_document = fin$document,
    original_scenario_name = doc$name, original_scenario_date = doc$date)
  .convert_write_json(ds, file.path(dir, "dataset.json"))
  prog(sprintf("%.0f rows, SHA-256 %s verified; read %.1f s, write %.1f s, check %.1f s", fin$elements,
               substr(fin$sha256, 1, 12), t_read, t_write, v$seconds), "check", 1)
  path <- normalizePath(file.path(store, folder), winslash = "/", mustWork = FALSE)
  list(entry = list(folder = folder, path = normalizePath(file.path(store, folder), mustWork = FALSE),
                    name = doc$name, display_name = doc$name, date = doc$date, document = fin$document,
                    document_id = doc_id),
       scenario = doc$name %|NA|% "", document = fin$document, rows = fin$elements, bytes = fin$bytes,
       sha256 = fin$sha256, verified = TRUE, read_seconds = t_read, write_seconds = t_write,
       check_seconds = v$seconds, seconds = seconds, path = path)
}

`%|NA|%` <- function(a, b) if (length(a) == 0L || is.na(a)) b else a

.convert_write_json <- function(x, file) {
  txt <- jsonlite::toJSON(x, auto_unbox = TRUE, pretty = 2, digits = NA, null = "null", na = "null")
  writeLines(enc2utf8(as.character(txt)), file, useBytes = TRUE)
}

# A Parquet writer for intermediate files (zstd, dictionary encoding for strings only). Each write is one row group.
.convert_writer <- function(file, schema, level = 3L) {
  sink <- arrow::FileOutputStream$create(file)
  dict <- vapply(schema$fields, function(f) f$type$Equals(arrow::utf8()) || inherits(f$type, "DictionaryType"),
                 logical(1))
  names(dict) <- names(schema)
  props <- arrow::ParquetWriterProperties$create(column_names = names(schema), compression = "zstd",
                                                 compression_level = level, use_dictionary = dict)
  w <- arrow::ParquetFileWriter$create(schema, sink, properties = props)
  list(write = function(tb) if (tb$num_rows > 0) w$WriteTable(tb, chunk_size = tb$num_rows),
       close = function() { w$Close(); sink$close() })
}

# Writes row groups whose sizes are whole multiples of `unit` (the final file's row group size), carrying the rest
# into the next write; only the last row group may be shorter. duckdb's ordered copy starts a new row group at every
# intermediate row group that ends elsewhere, so the final files' row groups depend on this.
.convert_aligned <- function(w, unit) {
  pending <- NULL
  list(write = function(tb) {
    pending <<- if (is.null(pending)) tb else arrow::concat_tables(pending, tb)
    n <- pending$num_rows
    k <- (n %/% unit) * unit
    if (k > 0) {
      w$write(pending$Slice(0, k))
      pending <<- if (k < n) pending$Slice(k) else NULL
    }
  }, close = function() {
    if (!is.null(pending)) w$write(pending)
    pending <<- NULL
    w$close()
  })
}

.convert_sql_string <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")

# The final file: duckdb copies the sorted intermediate file in order, with compact integer encoding (Parquet
# version 2 pages), zstd level 6, fixed row groups and the footer metadata.
.convert_copy <- function(in_file, out_file, columns, rows_per_group, meta, work, level = 6L) {
  drv <- duckdb::duckdb()
  con <- DBI::dbConnect(drv)
  on.exit({ DBI::dbDisconnect(con); duckdb::duckdb_shutdown(drv) }, add = TRUE)
  spill <- file.path(work, "spill")
  dir.create(spill, showWarnings = FALSE)
  DBI::dbExecute(con, "SET memory_limit = '1GB'")
  DBI::dbExecute(con, "SET threads = 4")
  DBI::dbExecute(con, "SET preserve_insertion_order = true")
  DBI::dbExecute(con, "SET enable_external_file_cache = false")
  DBI::dbExecute(con, paste0("SET temp_directory = ", .convert_sql_string(spill)))
  kv <- paste0(.convert_sql_string(names(meta)), ": ", .convert_sql_string(unname(meta)), collapse = ", ")
  sel <- ifelse(columns %in% .convert_small_ints, sprintf("CAST(\"%s\" AS SMALLINT) AS \"%s\"", columns, columns),
                paste0("\"", columns, "\""))
  sql <- sprintf(paste("COPY (SELECT %s FROM read_parquet(%s)) TO %s (FORMAT parquet, COMPRESSION zstd,",
                       "COMPRESSION_LEVEL %d, ROW_GROUP_SIZE %d, PARQUET_VERSION V2, KV_METADATA {%s})"),
                 paste(sel, collapse = ", "), .convert_sql_string(in_file),
                 .convert_sql_string(out_file), as.integer(level), as.integer(rows_per_group), kv)
  DBI::dbExecute(con, sql)
  invisible(TRUE)
}

# ---- Reading a node file back in document order (src/basex_write.cpp) ----------------------------------------------

.convert_tree_columns <- c("id", "depth", "tag", "name", "type", "unit", "year", "vintage", "other_attrs",
                           "attr_order", "value", "text")

# Rows of a scenario document held in memory at once by the converter (about 46 bytes each when reading BaseX, 30
# when reading a node file), so that a conversion stays near 2.5 GB whatever the document's size. A document within
# this many rows is read once; the groups of a larger one hold 85% of it at most, because a group pass also keeps the
# whole document's contexts.
.convert_rows_per_pass <- function() .gpq_env$convert_rows_per_pass %||% 35e6

# Load the ids from .. to - 1 of a node file into the C++ id-ordered arrays, row group by row group (`ends` also keeps
# end_id). String columns are dictionary-encoded by arrow (in C++) before they reach R, so no R string is made per
# row; reading them directly as dictionaries is not used, because arrow 21 cannot do that for DELTA_LENGTH_BYTE_ARRAY
# pages, which duckdb writes for some columns.
.convert_load <- function(file, progress = NULL, from = 0, to = NULL, ends = FALSE) {
  fh <- arrow::ReadableFile$create(file)   # closed explicitly: reader objects can outlive this call
  on.exit(fh$close(), add = TRUE)
  rd <- arrow::ParquetFileReader$create(fh)
  nms <- names(rd$GetSchema())
  cols <- c(.convert_tree_columns, if (ends) "end_id")
  idx <- match(cols, nms) - 1L
  if (anyNA(idx)) .gpq_abort("gpq_error_store_invalid", sprintf("%s lacks v1 node columns.", file), path = file)
  str_cols <- c("tag", "name", "type", "unit", "other_attrs", "attr_order", "text")
  n <- rd$num_rows
  if (is.null(to)) to <- n
  whole <- from == 0 && to >= n
  tr <- .basex_write_tree_new(to - from, from, ends)
  ng <- rd$num_row_groups
  every <- max(1L, ng %/% 10L)
  for (g in seq_len(ng) - 1L) {
    if (!is.null(progress) && g %% every == 0L) progress(g / ng)
    tb <- rd$ReadRowGroup(g, idx)
    if (!whole) {
      tb <- tb$Filter((tb$id >= from) & (tb$id < to))
      if (tb$num_rows == 0) next
    }
    x <- lapply(stats::setNames(names(tb), names(tb)), function(k) {
      col <- tb[[k]]
      if (k %in% str_cols && !inherits(col$type, "DictionaryType")) col <- arrow::call_function("dictionary_encode", col)
      as.vector(col)
    })
    .basex_write_tree_add(tr, x)
  }
  tr
}

# The windows of ids a node file of n rows is read in.
.convert_windows <- function(n) {
  per <- .convert_rows_per_pass()
  from <- seq(0, max(n - 1, 0), by = per)
  data.frame(from = from, to = pmin(from + per, n))
}

# The serialization SHA-256 rebuilt from a node file, window by window, with its byte count, row count and rows per
# tag.
.convert_verify <- function(file, progress = NULL) {
  t0 <- proc.time()[["elapsed"]]
  n <- .convert_rows(file)
  win <- .convert_windows(n)
  h <- .basex_write_hash_new()
  on.exit(.basex_write_free(h, "hasher"), add = TRUE)
  for (j in seq_len(nrow(win))) {
    sub <- if (is.null(progress)) NULL else function(f) progress((j - 1 + f) / nrow(win))
    tr <- .convert_load(file, sub, win$from[j], win$to[j])
    .basex_write_hash_add(h, tr)
    .basex_write_free(tr, "tree")
  }
  r <- .basex_write_hash_finish(h)
  r$tag_counts <- r$tag_counts[r$tag_counts > 0]
  r$seconds <- proc.time()[["elapsed"]] - t0
  r
}

.convert_rows <- function(file) {
  fh <- arrow::ReadableFile$create(file)
  on.exit(fh$close(), add = TRUE)
  arrow::ParquetFileReader$create(fh)$num_rows
}

# Records per element (1 + attributes + text) of a node file, for the BaseX writer: a light read of id, attr_order,
# text and value.
.convert_counts <- function(file) {
  fh <- arrow::ReadableFile$create(file)
  on.exit(fh$close(), add = TRUE)
  rd <- arrow::ParquetFileReader$create(fh)
  nms <- names(rd$GetSchema())
  idx <- match(c("id", "attr_order", "text", "value"), nms) - 1L
  cnt <- .basex_write_counts_new(rd$num_rows)
  for (g in seq_len(rd$num_row_groups) - 1L) {
    tb <- rd$ReadRowGroup(g, idx)
    ord <- tb$attr_order
    if (!inherits(ord$type, "DictionaryType")) ord <- arrow::call_function("dictionary_encode", ord)
    ord <- as.vector(ord)
    lv <- levels(ord)
    nattr <- c(0L, lengths(strsplit(lv, ",", fixed = TRUE)))[ifelse(is.na(ord), 1L, as.integer(ord) + 1L)]
    has_text <- as.vector(arrow::call_function("is_valid", tb$text)) |   # is.na() would also count NaN as missing
      as.vector(arrow::call_function("is_valid", tb$value))
    .basex_write_counts_add(cnt, as.vector(tb$id), 1L + nattr + has_text)
  }
  cnt
}

# ---- Parquet -> BaseX ---------------------------------------------------------------------------

#' Write a Parquet store back to a BaseX database
#'
#' Writes the scenario documents of a `gcam-compact-nodes-v1` store into a new BaseX 9.x database folder, without
#' Java, in the layout GCAM's own databases have (BaseX storage 9.0.1, empty statistics), so that ModelInterface,
#' rgcam and BaseX can open it. The database is built in `<out_dir>.partial`, read back, and renamed to `out_dir`
#' only when every document's serialization SHA-256 equals the one recorded in the store.
#'
#' Progress is reported as in [gpq_convert()], with the steps `"load"`, `"write"`, `"check"` and `"done"`.
#'
#' @param db A store opened with [gpq_open()], or its path.
#' @param out_dir The new database folder; its folder name is the database name. It must not exist.
#' @param scenarios Scenario names to write; `NULL` writes every scenario document (at most 10 per database).
#' @return A data frame with one row per document written, with the columns of [gpq_convert()]'s result; `verified`
#'   means the document read back from the new database has the SHA-256 written (and recorded in the store, when
#'   the store records one), and `path` is the new database folder.
#' @export
gpq_to_basex <- function(db, out_dir, scenarios = NULL) {
  if (is.character(db)) db <- gpq_open(db, convert = "never")
  stopifnot(inherits(db, "gpq_db"), is.character(out_dir), length(out_dir) == 1L, !is.na(out_dir))
  t0 <- proc.time()[["elapsed"]]
  out <- sub("/+$", "", normalizePath(out_dir, winslash = "/", mustWork = FALSE))
  if (file.exists(out)) {
    .gpq_abort(NULL, sprintf("%s already exists; a BaseX database is only written to a new folder.", out), path = out)
  }
  if (!dir.exists(dirname(out))) .gpq_abort(NULL, sprintf("The folder %s does not exist.", dirname(out)), path = out)
  sc <- db$scenarios
  if (!is.null(scenarios)) {
    bad <- setdiff(scenarios, sc$name)
    if (length(bad)) {
      .gpq_abort("gpq_error_unknown_scenario", sprintf("The scenario '%s' is not in the store %s.", bad[1], db$path),
                 scenario = bad[1], candidates = .gpq_suggest(bad[1], unique(sc$name)))
    }
    sc <- sc[sc$name %in% scenarios]
  }
  if (nrow(sc) > 10L) {
    .gpq_abort(NULL, sprintf("The store holds %d scenario documents; a BaseX database is written with at most 10.",
                             nrow(sc)), next_step = "Choose up to 10 with `scenarios` and write the rest to another folder.")
  }
  partial <- paste0(out, ".partial")
  if (file.exists(partial)) {
    .gpq_abort(NULL, sprintf("%s exists, left by an earlier export; remove it first.", partial), path = partial)
  }
  need <- 70 * sum(sc$rows, na.rm = TRUE)   # 2.24 GB for a run of 33.2 M rows
  free <- tryCatch(ps::ps_disk_usage(dirname(out))$available, error = function(e) NA_real_)
  if (!is.na(free) && free < 1.1 * need) {
    .gpq_abort(NULL, sprintf("%s has %.1f GB free; about %.1f GB are needed.", dirname(out), free / 1e9, need / 1e9),
               path = out)
  }
  dir.create(partial)
  done <- FALSE
  on.exit(if (!done) { gc(verbose = FALSE); unlink(partial, recursive = TRUE) }, add = TRUE)
  expect <- character(nrow(sc))
  meta_time <- character(nrow(sc))
  meta_fname <- character(nrow(sc))
  for (i in seq_len(nrow(sc))) {
    ds <- tryCatch(.store_read_json(file.path(sc$folder[i], "dataset.json")), error = function(e) list())
    kv <- .convert_footer(sc$data_file[i])
    expect[i] <- kv[[paste0(.convert_meta_prefix, "sha256")]] %||% ds$source_sha256 %||% NA_character_
    meta_time[i] <- kv[[paste0(.convert_meta_prefix, "basex_time")]] %||% NA_character_
    meta_fname[i] <- kv[[paste0(.convert_meta_prefix, "basex_fname")]] %||% NA_character_
  }
  w <- .basex_write_open(partial)
  res <- vector("list", nrow(sc))
  n <- nrow(sc)
  prog <- function(i, text, step, frac) {
    .convert_progress(sprintf("%s (%d of %d) into %s: %s", sc$name[i], i, n, basename(out), text), step,
                      (i - 1 + frac) / n, sc$name[i])
  }
  for (i in seq_len(n)) {
    t1 <- proc.time()[["elapsed"]]
    prog(i, "counting the records of each element", "load", 0)
    docname <- if (is.na(sc$document[i])) sc$name[i] else sc$document[i]
    cnt <- .convert_counts(sc$data_file[i])
    .basex_write_doc_begin(w, cnt, docname)
    win <- .convert_windows(.convert_rows(sc$data_file[i]))
    t_load <- 0
    for (j in seq_len(nrow(win))) {
      t2 <- proc.time()[["elapsed"]]
      tr <- .convert_load(sc$data_file[i], function(f) prog(i, "loading the node file", "load", 0.5 * (j - 1 + f) / nrow(win)),
                          win$from[j], win$to[j], ends = TRUE)
      t_load <- t_load + proc.time()[["elapsed"]] - t2
      prog(i, "writing the BaseX records", "write", 0.5 * j / nrow(win))
      .basex_write_doc_add(w, tr)
      .basex_write_free(tr, "tree")
    }
    r <- .basex_write_doc_end(w)
    .basex_write_free(cnt, "counts")
    if (!is.na(expect[i]) && !identical(r$sha256, expect[i])) {
      .gpq_abort(NULL, sprintf("The document written for %s has SHA-256 %s; the store records %s.", sc$name[i],
                               r$sha256, expect[i]))
    }
    res[[i]] <- list(scenario = sc$name[i], document = docname, rows = sc$rows[i], bytes = r$bytes,
                     sha256 = r$sha256, verified = FALSE, read_seconds = t_load,
                     write_seconds = proc.time()[["elapsed"]] - t1 - t_load, check_seconds = 0, seconds = 0,
                     path = out, pre = r$pre, t_start = t1)
  }
  same <- function(x) if (all(!is.na(x)) && length(unique(x)) == 1L) x[1] else NA_character_
  time <- same(meta_time) %|NA|% format(floor(as.numeric(Sys.time()) * 1000), scientific = FALSE)
  fname <- same(meta_fname) %|NA|% ""
  .basex_write_close(w, .convert_basex_meta(time, fname))
  .basex_write_free(w, "writer")
  # read every document back with the reader
  for (i in seq_along(res)) {
    t1 <- proc.time()[["elapsed"]]
    prog(i, "reading the new database back", "check", 0.85)
    x <- .basex_read_open(partial, res[[i]]$pre)
    f <- .basex_read_scan(x, "hash")
    .basex_read_close(x)
    if (!identical(f$sha256, res[[i]]$sha256) || f$bytes != res[[i]]$bytes) {
      .gpq_abort(NULL, sprintf("Reading %s back from the new database gives SHA-256 %s, not %s.", res[[i]]$scenario,
                               f$sha256, res[[i]]$sha256))
    }
    res[[i]]$verified <- TRUE
    res[[i]]$check_seconds <- proc.time()[["elapsed"]] - t1
    res[[i]]$seconds <- res[[i]]$read_seconds + res[[i]]$write_seconds + res[[i]]$check_seconds
  }
  if (!file.rename(partial, out)) .gpq_abort(NULL, sprintf("Could not rename %s to %s.", partial, out))
  done <- TRUE
  out_df <- .convert_result(res)
  .convert_progress(sprintf("Wrote %d document(s) to %s in %.1f s; each read back with the same SHA-256.",
                            nrow(out_df), out, proc.time()[["elapsed"]] - t0), "done", 1)
  out_df
}

# inf.basex fields of a GCAM-written database (BaseX 9.x storage, no indexes, statistics not up to date).
.convert_basex_meta <- function(time, fname) {
  c(STORAGE = "9.0.1", FNAME = fname, TIME = time, ISTORAGE = "8.6", FSIZE = "0", NDOCS = "0", SIZE = "0",
    UPDINDEX = "0", AUTOOPT = "0", TXTINDEX = "0", ATVINDEX = "0", TOKINDEX = "0", FTXINDEX = "0", TXTINC = "",
    ATVINC = "", TOKINC = "", FTXINC = "", SPLITS = "0", CRTTXT = "1", CRTATV = "0", CRTTOK = "0", CRTFTX = "0",
    FTSTEM = "0", FTCS = "0", FTDC = "0", FTSTOP = "", MAXLEN = "96", MAXCATS = "100", UPTODATE = "0",
    LASTID = "0", FTLANG = "English")
}

# Opening a BaseX folder whose store was written by this converter: warn when the database changed afterwards (its
# inf.basex TIME differs from the one recorded in the store's footers). Stores without footer metadata are not checked.
.convert_check_stale <- function(store, basex) {
  col <- tryCatch(.store_read_json(file.path(store, "collection.json")), error = function(e) NULL)
  if (is.null(col)) return(invisible(FALSE))
  now <- tryCatch(unname(.basex_read_info(basex)$meta["TIME"]), error = function(e) NA_character_)
  if (is.na(now)) return(invisible(FALSE))
  key <- paste0(.convert_meta_prefix, "basex_time")
  for (s in col$scenarios) {
    folder <- file.path(store, s$folder %||% "")
    ds <- tryCatch(.store_read_json(file.path(folder, "dataset.json")), error = function(e) NULL)
    if (is.null(ds$data_path)) next
    kv <- .convert_footer(file.path(folder, ds$data_path))
    then <- kv[[key]]
    if (!is.null(then) && !identical(then, now)) {
      .gpq_warn("gpq_warning_stale_store",
                sprintf("The BaseX database %s changed after it was converted to %s.", basex, store),
                path = store, next_step = "Convert it again (remove or rename the store first).")
      return(invisible(TRUE))
    }
  }
  invisible(FALSE)
}

# Footer key-value metadata of a Parquet file (an empty list when it cannot be read).
.convert_footer <- function(file) {
  fh <- tryCatch(arrow::ReadableFile$create(file), error = function(e) NULL)
  if (is.null(fh)) return(list())
  on.exit(fh$close(), add = TRUE)
  tryCatch(arrow::ParquetFileReader$create(fh)$GetSchema()$metadata, error = function(e) list())
}
