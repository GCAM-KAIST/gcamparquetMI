# Store layer: open, validate and read gcam-compact-nodes-v1 stores (docs/FORMAT.md).
# Files are found only from the relative fields of collection.json (`folder`) and dataset.json (`data_path`,
# `structure_path`); every absolute path recorded in those files is ignored.

.store_formats <- list(collection = "gcam-compact-collection-v1", dataset = "gcam-compact-nodes-v1")

.store_node_columns <- c("parent", "depth", "tag", "name", "type", "year", "vintage", "unit", "other_attrs",
                         "attr_order", "value", "text", "region", "level3", "level4", "level5", "id", "end_id",
                         "d2_id", "d3_id", "d4_id", "d5_id")

.store_lookup_columns <- c("id", "parent", "tag", "type", "name", "year", "vintage", "unit", "other_attrs",
                           "value", "text")

#' Open a GCAM database stored as Parquet
#'
#' Opens a `gcam-compact-nodes-v1` store (a folder holding `collection.json`), validates it and returns a small
#' object holding only paths and metadata. Several processes may open the same store; it is never written.
#'
#' @param path A store folder (usually `<database>_pqt`), or the folder of the original BaseX database, in which
#'   case the store next to it (`<path>_pqt`) or under `store_dir` is opened.
#' @param convert What to do when `path` is a BaseX database without a store: `"auto"` converts it with
#'   [gpq_convert()], `"ask"` asks first (in an interactive session), `"never"` raises `gpq_error_not_converted`.
#'   The default is `"ask"` in an interactive session and `"never"` otherwise.
#' @param store_dir Optional folder searched for the store of a BaseX database, and where a conversion writes it.
#' @return An object of class `gpq_db`.
#' @export
gpq_open <- function(path, convert = getOption("gpq.convert", if (interactive()) "ask" else "never"),
                     store_dir = NULL) {
  convert <- match.arg(convert, c("ask", "never", "auto"))
  stopifnot(is.character(path), length(path) == 1L, !is.na(path))
  store <- .store_resolve(path, store_dir, convert)
  .store_read(store)
}

# Find the store folder for `path` (opening rules).
.store_resolve <- function(path, store_dir = NULL, convert = "never") {
  p <- normalizePath(path, winslash = "/", mustWork = FALSE)
  p <- sub("/+$", "", p)
  if (file.exists(file.path(p, "collection.json"))) return(p)
  if (file.exists(file.path(p, "dataset.json")) && file.exists(file.path(dirname(p), "collection.json"))) {
    return(dirname(p))
  }
  # opening rule 2: <path>_pqt, then store_dir, then the option gpq.store_root
  roots <- c(store_dir, getOption("gpq.store_root"))
  candidates <- c(paste0(p, "_pqt"),
                  unlist(lapply(roots, function(r) file.path(normalizePath(r, winslash = "/", mustWork = FALSE),
                                                             c(paste0(basename(p), "_pqt"), basename(p))))))
  found <- candidates[file.exists(file.path(candidates, "collection.json"))]
  if (.store_is_basex(p)) {
    if (length(found)) {
      .convert_check_stale(found[[1]], p)
      return(found[[1]])
    }
    if (convert == "ask" && interactive()) {
      ok <- utils::askYesNo(sprintf("No Parquet store exists for the BaseX database %s. Convert it now?", p))
      if (isTRUE(ok)) convert <- "auto"
    }
    if (convert == "auto") return(gpq_convert(p, store_dir = store_dir)$path)
    .gpq_abort("gpq_error_not_converted",
               sprintf("No Parquet store exists for the BaseX database %s.", p),
               path = p, candidates = candidates,
               next_step = "Convert it with gpq_convert(), or open it with convert = \"auto\".")
  }
  if (!dir.exists(p)) {
    if (length(found)) {
      .gpq_inform(sprintf("%s does not exist; opening its Parquet store %s.", p, found[[1]]))
      return(found[[1]])
    }
    .gpq_abort("gpq_error_not_a_database", sprintf("No GCAM database or Parquet store at %s.", p), path = p,
               candidates = character())
  }
  inside <- .store_scan(p, depth = 1L)
  .gpq_abort("gpq_error_not_a_database",
             sprintf("%s is not a GCAM database or Parquet store; it holds %d database(s).", p, nrow(inside)),
             path = p, candidates = inside$path,
             next_step = "Open one of the candidates.")
}

.store_is_basex <- function(p) {
  dir.exists(p) && (file.exists(file.path(p, "inf.basex")) || file.exists(file.path(p, "tbl.basex")))
}

.store_read_json <- function(file) {
  jsonlite::fromJSON(file, simplifyVector = FALSE)
}

# Read and validate a store; return the gpq_db object.
.store_read <- function(store) {
  invalid <- function(msg, ...) {
    .gpq_abort("gpq_error_store_invalid", sprintf("The Parquet store %s is not valid: %s", store, msg),
               path = store, ...)
  }
  col <- tryCatch(.store_read_json(file.path(store, "collection.json")),
                  error = function(e) invalid("collection.json cannot be read."))
  if (!identical(col$format, .store_formats$collection)) invalid(sprintf("unknown format '%s'.", col$format %||% ""))
  if (!isTRUE(col$ready)) invalid("collection.json is not marked ready.")
  owner <- file.path(store, ".gse-conversion-owner.json")
  if (file.exists(owner)) {
    own <- tryCatch(.store_read_json(owner), error = function(e) list())
    if (identical(own$published, FALSE)) invalid("the conversion has not been published.")
  }
  scen <- col$scenarios
  if (!length(scen)) invalid("it holds no scenario.")
  rows <- lapply(seq_along(scen), function(i) {
    s <- scen[[i]]
    folder <- file.path(store, s$folder %||% invalid("a scenario has no folder."))
    ds <- tryCatch(.store_read_json(file.path(folder, "dataset.json")),
                   error = function(e) invalid(sprintf("%s/dataset.json cannot be read.", s$folder)))
    if (!identical(ds$format, .store_formats$dataset)) {
      invalid(sprintf("%s has unknown format '%s'.", s$folder, ds$format %||% ""))
    }
    if (!identical(ds$status, "ready")) invalid(sprintf("%s is not ready (status '%s').", s$folder, ds$status %||% ""))
    data_file <- file.path(folder, ds$data_path %||% invalid(sprintf("%s has no data_path.", s$folder)))
    lookup_file <- file.path(folder, ds$structure_path %||% invalid(sprintf("%s has no structure_path.", s$folder)))
    for (f in c(data_file, lookup_file)) {
      if (!file.exists(f)) invalid(sprintf("%s is missing.", f))
      want <- ds$publication$files[[basename(f)]]$bytes
      if (!is.null(want) && file.size(f) != want) {
        invalid(sprintf("%s has %.0f bytes; the store records %.0f.", basename(f), file.size(f), want))
      }
    }
    data.table(
      position = i,
      name = s$name %||% ds$name,
      date = s$date %||% "",
      document = s$document %||% NA_character_,
      document_id = s$document_id %||% NA_character_,
      folder = folder,
      data_file = data_file,
      lookup_file = lookup_file,
      rows = as.numeric(ds$row_count %||% NA_real_),
      model_version = ds$model_version %||% NA_character_,
      regions = list(unlist(ds$regions))
    )
  })
  sc <- rbindlist(rows)
  db <- structure(list(path = store, name = col$name %||% basename(store), scenarios = sc,
                       published_utc = col$published_utc %||% NA_character_),
                  class = "gpq_db")
  .store_check_files(db)
  db
}

# Footer checks: the 22 v1 columns with int32 ids, the lookup columns, and the recorded row count.
.store_check_files <- function(db) {
  reader <- function(f) tryCatch(arrow::ParquetFileReader$create(f), error = function(e) {
    .gpq_abort("gpq_error_store_invalid",
               sprintf("The Parquet store %s is not valid: %s cannot be read as Parquet (%s).", db$path, basename(f),
                       conditionMessage(e)), path = db$path)
  })
  for (i in seq_len(nrow(db$scenarios))) {
    s <- db$scenarios[i]
    rd <- reader(s$data_file)
    sch <- rd$GetSchema()
    if (!setequal(names(sch), .store_node_columns) || !sch$GetFieldByName("id")$type$Equals(arrow::int32())) {
      .gpq_abort("gpq_error_store_invalid",
                 sprintf("The Parquet store %s is not valid: %s does not have the 22 v1 node columns.",
                         db$path, basename(s$data_file)), path = db$path)
    }
    if (!is.na(s$rows) && rd$num_rows != s$rows) {
      .gpq_abort("gpq_error_store_invalid",
                 sprintf("The Parquet store %s is not valid: %s has %.0f rows; dataset.json records %.0f.",
                         db$path, basename(s$data_file), rd$num_rows, s$rows), path = db$path)
    }
    lk <- names(reader(s$lookup_file)$GetSchema())
    if (!all(.store_lookup_columns %in% lk)) {
      .gpq_abort("gpq_error_store_invalid",
                 sprintf("The Parquet store %s is not valid: %s lacks lookup columns.", db$path,
                         basename(s$lookup_file)), path = db$path)
    }
  }
  invisible(TRUE)
}

#' @export
print.gpq_db <- function(x, ...) {
  cat(sprintf("<gpq_db> %s\n  %s\n  %d scenario document(s):\n", x$name, x$path, nrow(x$scenarios)))
  for (i in seq_len(nrow(x$scenarios))) {
    cat(sprintf("    %s  %s\n", x$scenarios$name[i], x$scenarios$date[i]))
  }
  invisible(x)
}

#' Scenarios, regions and model years of a store
#'
#' @param db A `gpq_db` from [gpq_open()].
#' @return `gpq_scenarios()`: a data frame with one row per scenario document, in document order (`name`, `date`,
#'   `document`, `document_id`). `gpq_regions()`: the region names. `gpq_years()`: the model periods, read from the
#'   `model-year` nodes.
#' @export
gpq_scenarios <- function(db) {
  stopifnot(inherits(db, "gpq_db"))
  as.data.frame(db$scenarios[, list(name, date, document, document_id)])
}

#' @rdname gpq_scenarios
#' @export
gpq_regions <- function(db) {
  stopifnot(inherits(db, "gpq_db"))
  unique(unlist(db$scenarios$regions))
}

#' @rdname gpq_scenarios
#' @export
gpq_years <- function(db) {
  stopifnot(inherits(db, "gpq_db"))
  yrs <- lapply(seq_len(nrow(db$scenarios)), function(i) {
    x <- .store_nodes(db, i, tags = "model-year", columns = c("id", "value"))
    as.integer(x$value)
  })
  sort(unique(unlist(yrs)))
}

#' Find GCAM databases and Parquet stores under a folder
#'
#' @param root Folder to search.
#' @param depth How many folder levels below `root` to search.
#' @return A data frame: `path`, `kind` (`"store"`; `"removed"`, a store whose BaseX database no longer exists;
#'   `"BaseX"`), `name`, `scenarios` (count, stores only), `size` (bytes), `valid` (stores: passes validation),
#'   `store` (for a BaseX database: its store, if one exists).
#' @export
gpq_databases <- function(root, depth = 3) {
  .store_scan(normalizePath(root, winslash = "/", mustWork = TRUE), depth = depth)
}

.store_scan <- function(root, depth = 3L) {
  dirs <- root
  frontier <- root
  for (k in seq_len(depth)) {
    nxt <- unlist(lapply(frontier, function(d) {
      if (file.exists(file.path(d, "collection.json")) || .store_is_basex(d)) return(character())
      list.dirs(d, recursive = FALSE, full.names = TRUE)
    }))
    nxt <- nxt[!grepl("/(_inc|_GSE_[^/]*|\\.git)$", nxt)]
    dirs <- c(dirs, nxt)
    frontier <- nxt
    if (!length(frontier)) break
  }
  out <- lapply(dirs, function(d) {
    if (file.exists(file.path(d, "collection.json"))) {
      col <- tryCatch(.store_read_json(file.path(d, "collection.json")), error = function(e) list())
      ok <- tryCatch({ .store_read(d); TRUE }, error = function(e) FALSE)
      src <- col$source
      base <- sub("_pqt$", "", d)
      removed <- !.store_is_basex(base) && (is.null(src) || !.store_is_basex(gsub("\\\\", "/", src)))
      f <- list.files(d, recursive = TRUE, full.names = TRUE, all.files = TRUE)
      data.frame(path = d, kind = if (removed) "removed" else "store", name = col$name %||% basename(d),
                 scenarios = length(col$scenarios), size = sum(file.size(f)), valid = ok, store = NA_character_)
    } else if (.store_is_basex(d)) {
      f <- list.files(d, full.names = TRUE, all.files = TRUE, no.. = TRUE)
      st <- paste0(d, "_pqt")
      data.frame(path = d, kind = "BaseX", name = basename(d), scenarios = NA_integer_, size = sum(file.size(f)),
                 valid = NA, store = if (file.exists(file.path(st, "collection.json"))) st else NA_character_)
    }
  })
  out <- do.call(rbind, out[!vapply(out, is.null, logical(1))])
  if (is.null(out)) {
    out <- data.frame(path = character(), kind = character(), name = character(), scenarios = integer(),
                      size = numeric(), valid = logical(), store = character())
  }
  rownames(out) <- NULL
  out
}

# ---- Reading ------------------------------------------------------------------------------------------------------

# Rows of the node file for the given tags (and optionally regions), in document (id) order. The file is sorted by
# (tag, region, id), so the tag filter prunes row groups; the scan returns batches out of order, hence the sort.
.store_nodes <- function(db, i, tags, columns = NULL, regions = NULL) {
  s <- db$scenarios[i]
  old <- options(arrow.use_threads = TRUE)
  on.exit(options(old), add = TRUE)
  ds <- arrow::open_dataset(s$data_file)
  f <- .store_in("tag", unique(tags))
  if (!is.null(regions)) f <- f & .store_in("region", unique(regions))
  proj <- if (is.null(columns)) names(ds$schema) else unique(c("id", columns))
  x <- as.data.table(arrow::Scanner$create(ds, projection = proj, filter = f)$ToTable())
  setorderv(x, "id")
  x
}

# Arrow expression: `field` is one of `values`.
.store_in <- function(field, values) {
  if (length(values) == 1L) return(arrow::Expression$field_ref(field) == values)
  arrow::Expression$create("is_in", arrow::Expression$field_ref(field),
                           options = list(value_set = arrow::Array$create(values), skip_nulls = TRUE))
}

# The skeleton (lookup file: every internal node) of one scenario document, keyed by id.
# Kept in a small LRU cache keyed by store path + document_id, so several connections share it.
.store_lookup <- function(db, i) {
  s <- db$scenarios[i]
  doc <- if (is.na(s$document_id)) s$folder else s$document_id    # never one key for several documents
  key <- paste(db$path, doc, sep = "#")
  cache <- .gpq_env$lookup_cache %||% list()
  if (!is.null(cache[[key]])) {
    .gpq_env$lookup_cache <- c(cache[key], cache[names(cache) != key])
    return(cache[[key]])
  }
  old <- options(arrow.use_threads = TRUE)
  on.exit(options(old), add = TRUE)
  x <- as.data.table(arrow::read_parquet(s$lookup_file))
  # depth and subtree end (exclusive) of every internal node, from the node file
  de <- as.data.table(arrow::Scanner$create(arrow::open_dataset(s$data_file), projection = c("id", "depth", "end_id"),
                                            filter = arrow::Expression$create("is_valid", arrow::Expression$field_ref("end_id")))$ToTable())
  setkeyv(x, "id"); setkeyv(de, "id")
  x[de, `:=`(depth = i.depth, end_id = i.end_id)]
  data.table::setindexv(x, "parent")
  cache <- c(stats::setNames(list(x), key), cache)
  budget <- .gpq_env$lookup_budget %||% 2e9
  size <- cumsum(vapply(cache, function(t) 80 * as.numeric(nrow(t)), numeric(1)))  # ~77 B/row measured
  keep <- size <= budget
  keep[1] <- TRUE
  .gpq_env$lookup_cache <- cache[keep]
  x
}

# ---- Changing a store: removing and renaming runs ---------------------------------------------------------------

#' Remove runs from a store
#'
#' Moves the folder of each run (scenario document) to the Windows Recycle Bin and removes the run from the store's
#' `collection.json`. When every run of the store is removed, the whole store folder goes to the Recycle Bin. Nothing
#' is ever deleted permanently: a run that cannot go to the Recycle Bin (another drive type, a Recycle Bin set to
#' delete immediately, a folder larger than the Recycle Bin) is refused, and so is a store in use by another process
#' or locked by a conversion.
#'
#' @param db A store (`gpq_db` or a path passed to [gpq_open()]).
#' @param scenario Run names, or `"name,date=<date>"` as in [gpq_query()]; every document of a run is removed.
#' @return The store reopened (a `gpq_db`), or `NULL` when the whole store was removed; invisibly.
#' @export
gpq_remove_scenario <- function(db, scenario) {
  if (!inherits(db, "gpq_db")) db <- gpq_open(db, convert = "never")
  stopifnot(is.character(scenario), length(scenario) >= 1L)
  docs <- .evaluate_docs(db, scenario)
  .store_need_recycle_bin()
  store <- db$path
  release <- .store_lock(store)
  on.exit(release(), add = TRUE)
  sc <- db$scenarios
  if (length(docs) == nrow(sc)) {
    bin <- .store_recycle(store)
    .gpq_inform(sprintf("Moved the store %s (all %d run(s)) to the Recycle Bin (%s).", store, nrow(sc), bin))
    return(invisible(NULL))
  }
  moved <- character()
  failure <- NULL
  for (d in docs) {
    bin <- tryCatch(.store_recycle(sc$folder[d]), error = function(e) e)
    if (inherits(bin, "error")) { failure <- bin; break }
    moved <- c(moved, basename(sc$folder[d]))
    .gpq_inform(sprintf("Moved %s to the Recycle Bin (%s).", sc$folder[d], bin))
  }
  if (length(moved)) .store_drop_runs(store, moved)
  if (!is.null(failure)) stop(failure)
  invisible(gpq_open(store, convert = "never"))
}

#' Rename a run in a store
#'
#' Renames a run the way ModelInterface's Rename does: the scenario's name inside the run's document changes, so query
#' results, batch CSVs and an export to BaseX carry the new name. The run's node file and lookup file are rewritten
#' with the new name, the run's recorded SHA-256 is recomputed for the renamed document, and `collection.json` and
#' `dataset.json` follow; `dataset.json` keeps the first name in `original_scenario_name`. The run's folder keeps its
#' name. The previous files go to the Windows Recycle Bin. A store in use by another process or locked by a
#' conversion is refused, with nothing changed.
#'
#' @param db A store (`gpq_db` or a path passed to [gpq_open()]).
#' @param scenario A run name, or `"name,date=<date>"` as in [gpq_query()]; every document of that run is renamed.
#' @param new_name The new name.
#' @return The store reopened (a `gpq_db`), invisibly.
#' @export
gpq_rename_scenario <- function(db, scenario, new_name) {
  if (!inherits(db, "gpq_db")) db <- gpq_open(db, convert = "never")
  stopifnot(is.character(scenario), length(scenario) == 1L, is.character(new_name), length(new_name) == 1L)
  if (is.na(new_name) || !nzchar(trimws(new_name))) .gpq_abort(NULL, "The new name is empty; nothing was renamed.")
  docs <- .evaluate_docs(db, scenario)
  docs <- docs[db$scenarios$name[docs] != new_name]          # ModelInterface renames only when the name differs
  if (!length(docs)) return(invisible(db))
  conv <- .store_rehash_fun()
  if (!requireNamespace("digest", quietly = TRUE)) .gpq_abort(NULL, "Renaming needs the package 'digest'; nothing was renamed.")
  .store_need_recycle_bin()
  release <- .store_lock(db$path)
  on.exit(release(), add = TRUE)
  for (d in docs) .store_rename_run(db, d, new_name, conv)
  .gpq_env$lookup_cache <- NULL                              # cached skeletons are keyed by document_id
  invisible(gpq_open(db$path, convert = "never"))
}

# The converter's functions a rename needs (R/convert.R): verify(file) gives the document's serialization SHA-256
# and byte count from a node file; document_id(document, name, date) the run's identity hash. A build without the
# converter refuses before anything changes.
.store_rehash_fun <- function() {
  ns <- asNamespace("gcamparquetMI")
  verify <- get0(".convert_verify", envir = ns, inherits = FALSE)
  document_id <- get0(".convert_document_id", envir = ns, inherits = FALSE)
  if (is.null(verify) || is.null(document_id)) {
    .gpq_abort(NULL, "This build cannot recompute a run's SHA-256 (the converter is missing); nothing was renamed.")
  }
  list(verify = function(file) verify(file), document_id = document_id)
}

# Rename one document: new node and lookup files next to the old ones (the node file hashed, and written again with
# its footer keys when the store has them), the old ones set aside (refused when another program has them open), the
# new ones put in place, the JSON files updated, the old files sent to the Recycle Bin.
.store_rename_run <- function(db, i, new_name, conv) {
  s <- db$scenarios[i]
  old <- s$name
  files <- c(s$data_file, s$lookup_file)
  partial <- paste0(files, ".partial")
  aside <- paste0(files, ".old")
  tmp <- paste0(partial[1], "2")
  on.exit(unlink(c(partial, tmp)[file.exists(c(partial, tmp))]), add = TRUE)
  .store_rewrite_name(files[1], partial[1], new_name)
  h <- conv$verify(partial[1])
  keys <- c(gcam_compact.scenario = new_name, gcam_compact.sha256 = h$sha256,
            gcam_compact.bytes = format(h$bytes, scientific = FALSE))
  if (any(names(keys) %in% .store_footer_keys(files[1]))) {
    # a store written by gpq_convert(): its footer names the run and records the SHA-256 export checks against
    .store_rewrite_name(files[1], tmp, new_name, keys)
    unlink(partial[1])
    file.rename(tmp, partial[1])
    if (!identical(conv$verify(partial[1])$sha256, h$sha256)) {
      .gpq_abort(NULL, sprintf("The renamed node file of %s does not reproduce its SHA-256; nothing was renamed.", old))
    }
  }
  .store_rewrite_name(files[2], partial[2], new_name, keys)
  gc(verbose = FALSE)
  if (!suppressWarnings(file.rename(files[1], aside[1]))) {
    .gpq_abort("gpq_error_db_in_use", sprintf("%s is in use (another program has it open); nothing was renamed.",
                                              files[1]), path = files[1])
  }
  if (!suppressWarnings(file.rename(files[2], aside[2]))) {
    file.rename(aside[1], files[1])
    .gpq_abort("gpq_error_db_in_use", sprintf("%s is in use (another program has it open); nothing was renamed.",
                                              files[2]), path = files[2])
  }
  file.rename(partial, files)
  .store_rename_json(db$path, s, new_name, files, h, conv)
  for (a in aside) {
    bin <- tryCatch(.store_recycle(a), error = function(e) NULL)
    if (is.null(bin)) .gpq_inform(sprintf("The previous file %s stays next to the run; it could not go to the Recycle Bin.", a))
    else .gpq_inform(sprintf("Moved %s to the Recycle Bin (%s).", a, bin))
  }
  .gpq_inform(sprintf("Renamed %s to %s in %s.", old, new_name, s$folder))
  invisible(TRUE)
}

# Footer (key-value metadata) keys of a Parquet file; the file is closed again (Windows keeps open files in place).
.store_footer_keys <- function(file) {
  fh <- arrow::ReadableFile$create(file)
  on.exit(fh$close(), add = TRUE)
  names(arrow::ParquetFileReader$create(fh)$GetSchema()$metadata)
}

# Copy a node or lookup file with the scenario element's (id 0) name set to `new_name`. duckdb writes it as the
# converter writes store files (zstd level 6, Parquet version 2 pages, the source's row-group size and footer
# metadata) and keeps the row order; the rest of every row is copied unchanged. `keys`: new values for footer keys
# the file already has (no key is added).
.store_rewrite_name <- function(src, dst, new_name, keys = NULL) {
  for (p in c("DBI", "duckdb")) {
    if (!requireNamespace(p, quietly = TRUE)) .gpq_abort(NULL, sprintf("Renaming needs the package '%s'; nothing was renamed.", p))
  }
  q <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
  drv <- duckdb::duckdb()
  con <- DBI::dbConnect(drv)
  on.exit({ DBI::dbDisconnect(con); duckdb::duckdb_shutdown(drv) }, add = TRUE)
  DBI::dbExecute(con, "SET memory_limit = '1GB'")
  DBI::dbExecute(con, "SET threads = 4")
  DBI::dbExecute(con, "SET preserve_insertion_order = true")
  hits <- DBI::dbGetQuery(con, sprintf("SELECT count(*) AS n FROM read_parquet(%s) WHERE id = 0", q(src)))$n
  if (hits != 1L) .gpq_abort(NULL, sprintf("%s has %d scenario elements (id 0); nothing was renamed.", src, hits))
  rows <- DBI::dbGetQuery(con, sprintf("SELECT max(row_group_num_rows) AS n FROM parquet_metadata(%s)", q(src)))$n
  kv <- DBI::dbGetQuery(con, sprintf("SELECT decode(key) AS k, decode(value) AS v FROM parquet_kv_metadata(%s)", q(src)))
  kv <- kv[kv$k != "ARROW:schema", , drop = FALSE]                 # arrow's own schema copy is not kept
  hit <- kv$k %in% names(keys)
  kv$v[hit] <- unname(keys[kv$k[hit]])
  meta <- if (nrow(kv)) sprintf(", KV_METADATA {%s}", paste0(q(kv$k), ": ", q(kv$v), collapse = ", ")) else ""
  DBI::dbExecute(con, sprintf(paste("COPY (SELECT * REPLACE (CASE WHEN id = 0 THEN %s ELSE name END AS name)",
                                    "FROM read_parquet(%s)) TO %s (FORMAT parquet, COMPRESSION zstd, COMPRESSION_LEVEL 6,",
                                    "ROW_GROUP_SIZE %d, PARQUET_VERSION V2%s)"),
                              q(new_name), q(src), q(dst), as.integer(max(1, rows)), meta))
  invisible(dst)
}

# The store's JSON files after a rename (fields as the converter writes them): names, the recomputed SHA-256 and
# byte count, file sizes and hashes, and the run's document_id (an identity hash of document, name and date).
.store_rename_json <- function(store, s, new_name, files, h, conv) {
  old <- s$name
  set <- function(x, value) if (is.null(x)) NULL else value          # only fields the store already has
  fd <- file.path(s$folder, "dataset.json")
  ds <- .store_read_json(fd)
  if (is.null(ds$original_scenario_name)) ds$original_scenario_name <- old
  ds$name <- set(ds$name, new_name)
  if (is.list(ds$scenarios)) ds$scenarios <- lapply(ds$scenarios, function(x) { if (identical(x$name, old)) x$name <- new_name; x })
  ds$source_sha256 <- set(ds$source_sha256, h$sha256)
  ds$source_bytes <- set(ds$source_bytes, h$bytes)
  if (is.list(ds$verification)) {
    for (k in c("sha256", "export_sha256")) ds$verification[[k]] <- set(ds$verification[[k]], h$sha256)
    ds$verification$bytes <- set(ds$verification$bytes, h$bytes)
  }
  for (f in files) {
    p <- ds$publication$files[[basename(f)]]
    if (is.list(p)) {
      p$bytes <- set(p$bytes, file.size(f))
      p$sha256 <- set(p$sha256, digest::digest(file = f, algo = "sha256"))
      ds$publication$files[[basename(f)]] <- p
    }
  }
  ds$data_bytes <- set(ds$data_bytes, file.size(files[1]))
  ds$structure_bytes <- set(ds$structure_bytes, file.size(files[2]))
  ds$mandatory_data_bytes <- set(ds$mandatory_data_bytes, sum(file.size(files)))
  .store_write_json(ds, fd)
  fc <- file.path(store, "collection.json")
  col <- .store_read_json(fc)
  old_id <- s$document_id
  new_id <- conv$document_id(s$document, new_name, s$date)
  col$scenarios <- lapply(col$scenarios, function(x) {
    if (!identical(x$folder, basename(s$folder))) return(x)
    x$name <- new_name
    x$display_name <- set(x$display_name, new_name)
    x$document_id <- set(x$document_id, new_id)
    x
  })
  if (!is.null(col$selected_document_ids)) {
    col$selected_document_ids <- lapply(col$selected_document_ids, function(i) if (identical(i, old_id)) new_id else i)
  }
  .store_write_json(col, fc)
}

# collection.json without the runs in the folders `folders` (and their document ids in selected_document_ids).
.store_drop_runs <- function(store, folders) {
  f <- file.path(store, "collection.json")
  col <- .store_read_json(f)
  gone <- vapply(col$scenarios, function(s) (s$folder %||% "") %in% folders, logical(1))
  ids <- unlist(lapply(col$scenarios[gone], function(s) s$document_id))
  col$scenarios <- col$scenarios[!gone]
  if (!is.null(col$selected_document_ids)) {
    col$selected_document_ids <- Filter(function(i) !(i %in% ids), col$selected_document_ids)
  }
  .store_write_json(col, f)
}

# Write a JSON file read with .store_read_json (lists stay arrays, scalars stay scalars), through a temporary file.
.store_write_json <- function(x, file) {
  tmp <- paste0(file, ".tmp")
  writeLines(enc2utf8(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA,
                                                     pretty = TRUE))), tmp, useBytes = TRUE)
  if (!file.rename(tmp, file)) {
    unlink(tmp)
    .gpq_abort(NULL, sprintf("Could not write %s.", file), path = file)
  }
  invisible(file)
}

# The store lock: <store>.lock, created exclusively, holding pid, host and start time (the converter's lock file for
# the same store, so a conversion and a change to the store exclude each other). Returns the function that releases
# it. A lock left by a process that no longer runs on this machine is taken over (needs the ps package).
.store_lock <- function(store) {
  lock <- paste0(store, ".lock")
  me <- list(pid = Sys.getpid(), host = Sys.info()[["nodename"]],
             started_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  for (attempt in 1:2) {
    con <- tryCatch(suppressWarnings(file(lock, open = "wx")), error = function(e) NULL)
    if (!is.null(con)) {
      writeLines(as.character(jsonlite::toJSON(me, auto_unbox = TRUE)), con)
      close(con)
      done <- FALSE
      return(function() {
        if (done) return(invisible())
        held <- tryCatch(jsonlite::fromJSON(lock), error = function(e) list())
        if (identical(as.integer(held$pid), me$pid) && identical(held$host, me$host)) unlink(lock)
        done <<- TRUE
        invisible()
      })
    }
    held <- tryCatch(jsonlite::fromJSON(lock), error = function(e) list())
    stale <- attempt == 1L && identical(held$host, me$host) && !is.null(held$pid) &&
      requireNamespace("ps", quietly = TRUE) && !(as.integer(held$pid) %in% ps::ps_pids())
    if (stale) {
      unlink(lock)
      next
    }
    .gpq_abort("gpq_error_conversion_locked",
               sprintf("Another process (pid %s on %s, since %s) is converting or changing this store; lock file %s.",
                       held$pid %||% "?", held$host %||% "?", held$started_utc %||% "?", lock),
               path = lock, next_step = "Wait for it to finish. If none runs, delete the lock file.")
  }
}

.store_need_recycle_bin <- function() {
  if (.Platform$OS.type != "windows") {
    .gpq_abort(NULL, "Removing runs needs the Windows Recycle Bin; nothing was removed.")
  }
}

# Move a file or folder to the Windows Recycle Bin (SHFileOperation with undo, no dialogs), never deleting it: refused
# when its drive has no Recycle Bin, the Recycle Bin deletes immediately, or it is larger than the Recycle Bin. Checks
# afterwards that it is in the Recycle Bin, and returns that item's path inside $Recycle.Bin.
.store_recycle <- function(path) {
  .store_need_recycle_bin()
  gc(verbose = FALSE)                                       # arrow readers keep their files open until collected
  ps1 <- tempfile(fileext = ".ps1")
  on.exit(unlink(ps1), add = TRUE)
  writeLines(.store_recycle_ps, ps1, useBytes = TRUE)
  target <- normalizePath(path, winslash = "\\", mustWork = TRUE)
  out <- suppressWarnings(system2("powershell", c("-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass",
                                                  "-File", shQuote(ps1), "-Path", shQuote(target)),
                                  stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status") %||% 0L
  line <- function(tag) sub(paste0("^", tag, " "), "", grep(paste0("^", tag, " "), out, value = TRUE))
  if (status == 0L && length(line("BIN"))) return(invisible(line("BIN")[1]))
  why <- c(line("REFUSE"), line("INUSE"), line("LOST"))
  if (status == 4L) {
    .gpq_abort("gpq_error_db_in_use", sprintf("%s is in use (another program has its files open); nothing was moved.",
                                              target), path = target)
  }
  if (status == 5L) {
    .gpq_abort(NULL, sprintf("%s is gone but was not found in the Recycle Bin.", target), path = target)
  }
  .gpq_abort(NULL, sprintf("%s was not moved to the Recycle Bin: %s", target,
                           if (length(why)) why[1] else paste(out, collapse = " ")), path = target)
}

.store_recycle_ps <- r"---(
param([string]$Path)
$ErrorActionPreference = 'Stop'
$full = (Get-Item -LiteralPath $Path -Force).FullName.TrimEnd('\')
$root = [System.IO.Path]::GetPathRoot($full)
$drive = New-Object System.IO.DriveInfo($root)
if ($drive.DriveType -ne 'Fixed') { Write-Output "REFUSE the drive $root has no Recycle Bin ($($drive.DriveType))"; exit 3 }
$size = (Get-ChildItem -LiteralPath $full -Recurse -Force -File -ErrorAction SilentlyContinue | Measure-Object -Property Length -Sum).Sum
if (-not $size) { $size = (Get-Item -LiteralPath $full -Force).Length }
if (-not $size) { $size = 0 }
$vol = Get-CimInstance Win32_Volume | Where-Object { $_.DriveLetter -and (($_.DriveLetter + '\') -ieq $root) } | Select-Object -First 1
$guid = ''
if ($vol) { $guid = ([regex]::Match($vol.DeviceID, '\{[0-9a-fA-F-]+\}')).Value }
$key = 'HKCU:\Software\Microsoft\Windows\CurrentVersion\Explorer\BitBucket\Volume\' + $guid
$nuke = 0
$max = $null
if ($guid -and (Test-Path -LiteralPath $key)) {
  $p = Get-ItemProperty -LiteralPath $key
  if ($p.PSObject.Properties['NukeOnDelete']) { $nuke = [int]$p.NukeOnDelete }
  if ($p.PSObject.Properties['MaxCapacity']) { $max = [int64]$p.MaxCapacity * 1MB }
}
if (-not $max) { $max = [int64]($drive.TotalSize * 0.05) }
if ($nuke -eq 1) { Write-Output "REFUSE the Recycle Bin of $root deletes immediately"; exit 3 }
if ($size -ge $max) { Write-Output "REFUSE $size bytes is more than the Recycle Bin of $root holds ($max bytes)"; exit 3 }
Add-Type -TypeDefinition @'
using System;
using System.Runtime.InteropServices;
public static class GpqRecycleBin {
  [StructLayout(LayoutKind.Sequential, CharSet = CharSet.Unicode)]
  struct SHFILEOPSTRUCT { public IntPtr hwnd; public uint wFunc; public string pFrom; public string pTo; public ushort fFlags;
    public bool fAnyOperationsAborted; public IntPtr hNameMappings; public string lpszProgressTitle; }
  [DllImport("shell32.dll", CharSet = CharSet.Unicode)] static extern int SHFileOperation(ref SHFILEOPSTRUCT op);
  public static int Send(string path) {
    SHFILEOPSTRUCT op = new SHFILEOPSTRUCT();
    op.wFunc = 3;
    op.pFrom = path + new string((char) 0, 2);
    op.fFlags = (ushort) (0x0040 | 0x0010 | 0x0004 | 0x0400);
    int r = SHFileOperation(ref op);
    return op.fAnyOperationsAborted ? -1 : r;
  }
}
'@
$t0 = Get-Date
$r = [GpqRecycleBin]::Send($full)
if (Test-Path -LiteralPath $full) { Write-Output "INUSE code $r"; exit 4 }
$parent = Split-Path -Path $full -Parent
$name = Split-Path -Path $full -Leaf
$bin = (New-Object -ComObject Shell.Application).Namespace(10)
$best = $null
$bestDate = [datetime]::MinValue
foreach ($it in $bin.Items()) {
  if ($it.Name -ne $name) { continue }
  if (($it.ExtendedProperty('System.Recycle.DeletedFrom')) -ne $parent) { continue }
  $d = $it.ExtendedProperty('System.Recycle.DateDeleted')
  if ($d -is [datetime] -and $d -gt $bestDate) { $bestDate = $d; $best = $it }
  elseif ($best -eq $null) { $best = $it }
}
if ($best -eq $null) { Write-Output "LOST not found in the Recycle Bin"; exit 5 }
Write-Output ("BIN " + $best.Path)
exit 0
)---"
