# Command-line entry for scripts and Claude Code:
#   Rscript --no-init-file -e "gcamparquetMI::gpq_cli()" <command> [--flag value ...] [--request request.json]
# stdout carries exactly one JSON object (the summary); progress goes to stderr; numbers go to files only.

.cli_exit <- c(ok = 0L, internal = 1L, usage = 2L, not_found = 3L, ambiguous = 4L, refused = 5L,
               calculated_no_recipe = 6L, mi_error = 7L, verify_failed = 8L)

.cli_commands <- list(
  doctor = "R, package and tool versions, Rscript path, free RAM and disk",
  info = "scenarios, regions, model periods and catalogue of a store (--db)",
  search = "ranked candidate queries (--text, optional --n, --catalogue)",
  show = "one query's definition (--query or --pos, optional --catalogue)",
  query = "run one query (--db, --query/--pos, --out; optional --scenario, --region, --mode tidy|mi, --dry-run)",
  batch = "run several queries in one call (--db, --out, --request with a 'queries' list)",
  convert = paste("convert a GCAM BaseX database to a Parquet store (--db <BaseX database folder>; optional --out",
                  "<folder that receives <database>_pqt>, --scenario, --dry-run)"),
  `export-basex` = paste("write a store back to a new BaseX database (--db <store>, --out <new database folder>;",
                         "optional --scenario, --dry-run)"),
  gcamreport = paste("gcamreport's project file and report from a store (--db, --out, --gcam-version; optional",
                     "--scenario, --dry-run)")
)

#' Command-line entry point
#'
#' Runs one command and prints one JSON summary on stdout. Intended for
#' `Rscript --no-init-file -e "gcamparquetMI::gpq_cli()" <command> ...`; Claude Code calls it this way.
#'
#' @param args The command and its flags, as from `commandArgs(TRUE)`.
#' @param quit Call `quit()` with the exit code at the end (`TRUE` when run by Rscript).
#' @return The summary (a list), invisibly, when `quit = FALSE`.
#' @export
gpq_cli <- function(args = commandArgs(TRUE), quit = !interactive()) {
  t0 <- Sys.time()
  warns <- character()
  st <- new.env(parent = emptyenv())               # this run's state: results folder and finished results
  st$results <- list()
  sm <- withCallingHandlers(
    tryCatch(.cli_run(args, st), error = function(e) .cli_error_summary(e, args, st)),
    warning = function(w) { warns <<- c(warns, conditionMessage(w)); invokeRestart("muffleWarning") },
    message = function(m) { cat(conditionMessage(m), file = stderr()); invokeRestart("muffleMessage") })
  sm$warnings <- unique(c(sm$warnings, warns))
  sm$elapsed_s <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)
  js <- jsonlite::toJSON(sm, auto_unbox = TRUE, null = "null", na = "null", pretty = FALSE, digits = NA)
  # summary.json is authoritative: written on errors too, once the results folder has been accepted
  out <- sm$folder_out
  if (!is.null(out) && dir.exists(out)) writeLines(js, file.path(out, "summary.json"), useBytes = TRUE)
  cat(js, "\n", sep = "")
  if (quit) base::quit(save = "no", status = sm$exit)
  invisible(sm)
}

.cli_parse <- function(args) {
  if (!length(args)) return(list(command = "help", flags = list()))
  cmd <- args[1]; rest <- args[-1]
  flags <- list(); i <- 1L
  while (i <= length(rest)) {
    a <- rest[i]
    if (!startsWith(a, "--")) stop(.cli_cond("usage", sprintf("Unexpected argument '%s'.", a)))
    key <- substring(a, 3L)
    has_val <- i < length(rest) && !startsWith(rest[i + 1L], "--")
    if (key %in% .cli_boolean) {
      val <- TRUE; i <- i + 1L
    } else if (has_val) {
      val <- rest[i + 1L]; i <- i + 2L
    } else {
      stop(.cli_cond("usage", sprintf("The flag --%s needs a value.", key)))
    }
    flags[[key]] <- c(flags[[key]], val)
  }
  if (!is.null(flags$request)) {
    if (!file.exists(flags$request)) stop(.cli_cond("usage", sprintf("The request file %s does not exist.", flags$request)))
    req <- jsonlite::fromJSON(flags$request, simplifyVector = TRUE)
    for (k in names(req)) if (is.null(flags[[k]])) flags[[k]] <- req[[k]]
  }
  if (!is.null(flags$pos) && !all(grepl("^[1-9][0-9]*$", flags$pos))) {
    stop(.cli_cond("usage", "--pos must be a catalogue position (a whole number from 1)."))
  }
  if (!is.null(flags$mode) && !flags$mode %in% c("tidy", "mi", "both")) {
    stop(.cli_cond("usage", "--mode must be tidy, mi or both."))
  }
  if (!is.null(flags$catalogue) && !file.exists(flags$catalogue)) {
    stop(.cli_cond("usage", sprintf("The catalogue %s does not exist.", flags$catalogue)))
  }
  list(command = cmd, flags = flags)
}

.cli_boolean <- c("dry-run", "help")

.cli_cond <- function(code, message, next_step = NULL, candidates = NULL) {
  errorCondition(message, class = c("gpq_cli_error", "gpq_error"), code = code, next_step = next_step,
                 candidates = candidates)
}

# Condition -> exit code.
.cli_error_summary <- function(e, args, st = NULL) {
  code <- if (inherits(e, "gpq_cli_error")) e$code else
    if (inherits(e, c("gpq_error_query_not_found", "gpq_error_unknown_scenario", "gpq_error_unknown_region",
                      "gpq_error_not_converted", "gpq_error_not_a_database"))) "not_found" else
    if (inherits(e, c("gpq_error_ambiguous_title", "gpq_error_ambiguous_scenario"))) "ambiguous" else
    if (inherits(e, c("gpq_error_calculated_query"))) "calculated_no_recipe" else
    if (inherits(e, c("gpq_error_mi_query"))) "mi_error" else
    if (inherits(e, c("gpq_error_store_invalid", "gpq_error_db_in_use", "gpq_error_memory_budget",
                      "gpq_error_refused", "gpq_error_conversion_locked"))) "refused" else
    "internal"
  list(status = "error", exit = .cli_exit[[code]], command = if (length(args)) args[1] else "",
       error = list(code = code, message = conditionMessage(e), `next` = e$next_step,
                    candidates = if (is.null(e$candidates)) list() else as.list(e$candidates)),
       results = if (!is.null(st)) st$results else list(),          # queries finished before the error
       folder_out = if (!is.null(st)) st$out else NULL)
}

.cli_run <- function(args, st = new.env()) {
  p <- .cli_parse(args)
  f <- p$flags
  cmd <- p$command
  ok <- function(...) c(list(status = "ok", exit = 0L, command = cmd), list(...))
  if (cmd %in% c("help", "--help")) return(ok(commands = .cli_commands))
  if (!cmd %in% names(.cli_commands)) {
    stop(.cli_cond("usage", sprintf("Unknown command '%s'.", cmd), next_step = paste(names(.cli_commands), collapse = ", ")))
  }
  if (cmd == "doctor") return(ok(doctor = gpq_doctor(print = FALSE)))
  catalogue <- function(db = NULL) {
    if (!is.null(f$catalogue)) return(gpq_catalog(f$catalogue))
    if (!is.null(db)) return(.evaluate_catalog(db, NULL))
    stop(.cli_cond("usage", "Give --catalogue <Main_queries.xml> (or --db, to use the store's GCAM catalogue)."))
  }
  need <- function(k) if (is.null(f[[k]])) stop(.cli_cond("usage", sprintf("The command '%s' needs --%s.", cmd, k)))
  if (cmd == "info") {
    need("db")
    db <- gpq_open(f$db)
    cat <- tryCatch(catalogue(db), error = function(e) NULL)
    return(ok(store = db$path, scenarios = gpq_scenarios(db)[, c("name", "date")], regions = gpq_regions(db),
              model_periods = gpq_years(db),
              model_version = unique(db$scenarios$model_version),
              size_bytes = sum(file.size(c(db$scenarios$data_file, db$scenarios$lookup_file))),
              catalogue = if (is.null(cat)) NULL else attr(cat, "file"),
              catalogue_sha256 = if (is.null(cat)) NULL else attr(cat, "sha256")))
  }
  dp <- function(x) paste(deparse(x, width.cutoff = 500L), collapse = "")
  dry <- isTRUE(f[["dry-run"]])
  if (cmd == "convert") {
    # Never implicit: only this command converts, and the target is shown first by --dry-run.
    need("db")
    src <- .cli_basex_dir(f$db)
    store_dir <- .cli_store_dir(f$out, src)
    target <- file.path(store_dir, paste0(basename(src), "_pqt"))
    r_eq <- sprintf("gpq_convert(%s, store_dir = %s, scenarios = %s)", dp(src), dp(f$out %||% NULL), dp(f$scenario))
    if (dry) {
      .convert_preflight(src)                     # refuses a database that BaseX or another program has open
      docs <- .basex_read_docs(src)
      return(ok(dry_run = TRUE, source = src, target = target,
                target_exists = file.exists(file.path(target, "collection.json")),
                documents = data.frame(name = docs$name, document = docs$document),
                source_bytes = sum(file.size(list.files(src, full.names = TRUE))), r_equivalent = r_eq))
    }
    if (!is.null(f$out)) dir.create(store_dir, recursive = TRUE, showWarnings = FALSE)
    db <- gpq_convert(src, store_dir = if (is.null(f$out)) NULL else store_dir, scenarios = f$scenario)
    conv <- attr(db, "conversion")
    if (!is.null(conv$verified) && !all(conv$verified %in% TRUE)) {
      stop(.cli_cond("verify_failed", "The SHA-256 rebuilt from the written store differs from the BaseX document."))
    }
    return(ok(store = db$path, source = src, scenarios = gpq_scenarios(db)[, c("name", "date")], conversion = conv,
              r_equivalent = r_eq))
  }
  if (cmd == "export-basex") {
    need("db"); need("out")
    db <- gpq_open(f$db, convert = "never")
    dst <- .cli_new_db_dir(f$out)
    r_eq <- sprintf("gpq_to_basex(gpq_open(%s), %s, scenarios = %s)", dp(db$path), dp(dst), dp(f$scenario))
    if (dry) {
      sel <- if (is.null(f$scenario)) seq_len(nrow(db$scenarios)) else which(db$scenarios$name %in% f$scenario)
      return(ok(dry_run = TRUE, store = db$path, target = dst, database_name = basename(dst),
                scenarios = gpq_scenarios(db)[sel, c("name", "date")], r_equivalent = r_eq))
    }
    dir.create(dirname(dst), recursive = TRUE, showWarnings = FALSE)
    res <- gpq_to_basex(db, dst, scenarios = f$scenario)
    if (!all(res$verified %in% TRUE)) {
      stop(.cli_cond("verify_failed", "A document read back from the new BaseX database has a different SHA-256."))
    }
    return(ok(store = db$path, target = dst, database_name = basename(dst), documents = res, r_equivalent = r_eq))
  }
  if (cmd == "gcamreport") {
    need("db"); need("out"); need("gcam-version")
    out <- .cli_out_dir(f$out)
    st$out <- out
    r <- gpq_gcamreport(f$db, out, f[["gcam-version"]], scenarios = f$scenario, dry_run = dry)
    return(ok(dry_run = dry, store = normalizePath(f$db, winslash = "/", mustWork = FALSE), folder_out = out,
              files = r$files, seconds = as.list(r$seconds), preflight = r$preflight, peak_gb = r$peak_gb,
              r_equivalent = sprintf("gpq_gcamreport(%s, %s, %s, scenarios = %s, dry_run = %s)",
                                     dp(f$db), dp(out), dp(f[["gcam-version"]]), dp(f$scenario), dp(dry))))
  }
  db <- if (!is.null(f$db)) gpq_open(f$db) else NULL
  cat <- catalogue(db)
  if (cmd == "search") {
    need("text")
    n <- as.integer(f$n %||% 10L)
    hits <- gpq_find(f$text, catalog = cat, n = n)
    return(ok(catalogue = attr(cat, "file"), catalogue_sha256 = attr(cat, "sha256"), candidates = hits,
              ambiguous = nrow(hits) > 1L))
  }
  pick <- function(q, pos) {
    row <- if (!is.null(pos)) .catalogue_resolve(as.integer(pos), cat)[[1]] else .catalogue_resolve(q, cat)[[1]]
    if (!is.null(f[["expect-title"]]) && cat$title[row] != f[["expect-title"]]) {
      stop(.cli_cond("not_found", sprintf("Position %s holds '%s', not '%s'.", pos, cat$title[row], f[["expect-title"]])))
    }
    row
  }
  if (cmd == "show") {
    if (is.null(f$query) && is.null(f$pos)) stop(.cli_cond("usage", "The command 'show' needs --query or --pos."))
    row <- pick(f$query, f$pos)          # outside [ ]: data.table re-raises errors in i as plain errors
    r <- cat[row]
    return(ok(pos = r$position, title = r$title, folder = r$group, builder = r$builder, kind = r$kind,
              axis1 = r$axis1, axis2 = r$axis2, xpath = r$xpath, xml = r$xml,
              catalogue = attr(cat, "file"), catalogue_sha256 = attr(cat, "sha256")))
  }
  need("db"); need("out")
  out <- .cli_out_dir(f$out)
  st$out <- out                                   # the summary goes there even if a query fails
  queries <- if (cmd == "query") {
    if (is.null(f$query) && is.null(f$pos)) stop(.cli_cond("usage", "The command 'query' needs --query or --pos."))
    list(list(query = f$query, pos = f$pos))
  } else {
    q <- f$queries
    if (is.null(q)) stop(.cli_cond("usage", "The command 'batch' needs a request file with a 'queries' list."))
    q <- if (is.data.frame(q)) lapply(seq_len(nrow(q)), function(k) as.list(q[k, , drop = FALSE])) else
      lapply(q, function(x) if (is.list(x)) x else list(query = x))
    # a mixed request ({"query": ...} and {"pos": ...}) leaves NA fields: drop them per entry
    q <- lapply(q, function(x) x[!vapply(x, function(v) length(v) == 1L && is.na(v), logical(1))])
    for (x in q) if (!is.null(x$pos) && !grepl("^[1-9][0-9]*$", x$pos)) {
      stop(.cli_cond("usage", "Each 'pos' in the request must be a catalogue position (a whole number from 1)."))
    }
    q
  }
  mode <- f$mode %||% "tidy"
  results <- list()
  for (k in seq_along(queries)) {
    row <- pick(queries[[k]]$query, queries[[k]]$pos)
    r <- cat[row]
    if (isTRUE(f[["dry-run"]])) {
      results[[k]] <- list(pos = r$position, title = r$title, kind = r$kind, folder = r$group); next
    }
    cat(sprintf("query %d/%d: %s\n", k, length(queries), r$title), file = stderr())
    res <- .evaluate_query(db, .catalogue_resolve(r$position, cat), cat, f$scenario, f$region, "recipe", NULL,
                           tidy = mode %in% c("tidy", "both"))
    stem <- sprintf("q%03d_%s", r$position, substr(.cli_hash(r$xml), 1L, 8L))
    files <- character()
    bad <- Find(function(b) !is.null(b$error), res)
    if (!is.null(bad)) stop(.cli_cond("mi_error", paste0(bad$title, " had error: ", bad$error)))
    if (mode %in% c("mi", "both")) {
      fn <- file.path(out, paste0(stem, "_mi.csv")); gpq_write_mi_csv(res, fn); files <- c(files, fn)
    }
    if (mode %in% c("tidy", "both")) {
      td <- rbindlist(lapply(res, `[[`, "tidy"), use.names = TRUE, fill = TRUE)
      fp <- file.path(out, paste0(stem, "_tidy.parquet")); arrow::write_parquet(td, fp)
      fc <- file.path(out, paste0(stem, "_tidy.csv")); arrow::write_csv_arrow(td, fc)
      files <- c(files, fp, fc)
      units <- unique(td$Units); rows <- nrow(td)
    } else {
      # a group block (gpq_mi_multi) counts the rows of its sub-tables, Total rows included
      tabs <- unlist(lapply(res, function(b) if (inherits(b$table, "gpq_mi_multi")) b$table$tables else list(b$table)),
                     recursive = FALSE)
      units <- unique(unlist(lapply(tabs, `[[`, "units"))); rows <- sum(vapply(tabs, function(t) length(t$node), 1L))
    }
    results[[k]] <- list(pos = r$position, title = r$title, folder = r$group, builder = r$builder, kind = r$kind,
                         comments = .evaluate_spec(r$xml)$comments, units = units, rows = rows, files = files,
                         provenance = unique(unlist(lapply(res, `[[`, "provenance"))) %||% NA_character_,
                         regions = if (is.null(f$region)) "all" else f$region)
    st$results <- results                         # an error later still reports the files written so far
  }
  sc <- gpq_scenarios(db)[.evaluate_docs(db, f$scenario), c("name", "date")]
  ok(store = db$path, document_ids = db$scenarios$document_id[.evaluate_docs(db, f$scenario)],
     catalogue = attr(cat, "file"), catalogue_sha256 = attr(cat, "sha256"), scenarios = sc,
     model_periods = gpq_years(db), results = results, folder_out = out,
     r_equivalent = .cli_r_equivalent(db, cat, vapply(results, function(x) as.integer(x$pos), 1L), f, mode))
}

# One R call that reproduces the run: the queries are catalogue rows (title and folder; titles repeat), and the
# catalogue, scenarios and regions are passed explicitly.
.cli_r_equivalent <- function(db, cat, pos, f, mode) {
  dp <- function(x) paste(deparse(x, width.cutoff = 500L), collapse = "")
  r <- cat[match(pos, cat$position)]
  out <- if (mode == "mi") "mi" else "tidy"
  # (title, folder) pairs, in request order: a title alone can repeat across folders
  sprintf(paste0("ct <- gpq_catalog(%s); q <- data.table::data.table(title = %s, group = %s); ",
                 "gpq_query(gpq_open(%s), ct[q, on = c(\"title\", \"group\")], scenarios = %s, regions = %s, ",
                 "output = \"%s\", catalog = ct)  # catalogue sha256 %s"),
          dp(attr(cat, "file")), dp(r$title), dp(r$group), dp(db$path), dp(f$scenario), dp(f$region), out,
          attr(cat, "sha256"))
}

.cli_hash <- function(x) {
  if (requireNamespace("digest", quietly = TRUE)) return(digest::digest(x, algo = "sha256", serialize = FALSE))
  f <- tempfile(); on.exit(unlink(f)); writeLines(x, f, useBytes = TRUE); unname(tools::md5sum(f))
}

# A results folder must be durable and apart from model data: not under Temp, and neither it nor any folder
# above it may be a store, a BaseX database or a GCAM output folder. All checks run before anything is created.
.cli_out_dir <- function(out) {
  o <- sub("/+$", "", normalizePath(out, winslash = "/", mustWork = FALSE))
  low <- tolower(o)
  refuse <- function(why) {
    stop(.cli_cond("refused", sprintf("The results folder %s is %s.", o, why),
                   next_step = "Give --out a durable folder of your own, e.g. <project>/gcam-results."))
  }
  tmp <- normalizePath(c(tempdir(), dirname(tempdir()), Sys.getenv(c("TMPDIR", "TEMP", "TMP"))),
                       winslash = "/", mustWork = FALSE)
  tmp <- unique(tolower(sub("/+$", "", tmp[nzchar(tmp)])))
  if (any(low == tmp | startsWith(low, paste0(tmp, "/")))) refuse("under a temporary folder")
  d <- o
  repeat {
    if (file.exists(file.path(d, "collection.json")) || file.exists(file.path(d, "dataset.json"))) {
      refuse("inside a Parquet store")
    }
    if (file.exists(file.path(d, "inf.basex")) || file.exists(file.path(d, "tbl.basex"))) {
      refuse("inside a BaseX database")
    }
    if (tolower(basename(d)) == "output" &&
        (file.exists(file.path(d, "queries", "Main_queries.xml")) || dir.exists(file.path(dirname(d), "exe")))) {
      refuse("inside a GCAM output folder")
    }
    up <- dirname(d)
    if (up == d) break
    d <- up
  }
  dir.create(o, recursive = TRUE, showWarnings = FALSE)
  o
}

# Walks up from `d`: refuses when `d` or a folder above it is a store or a BaseX database (nothing is created).
.cli_refuse_inside_data <- function(d, what) {
  refuse <- function(why) stop(.cli_cond("refused", sprintf("The %s %s is %s.", what, d, why)))
  x <- d
  repeat {
    if (file.exists(file.path(x, "collection.json")) || file.exists(file.path(x, "dataset.json"))) {
      refuse("inside a Parquet store")
    }
    if (file.exists(file.path(x, "inf.basex")) || file.exists(file.path(x, "tbl.basex"))) refuse("inside a BaseX database")
    up <- dirname(x)
    if (up == x) break
    x <- up
  }
  invisible(d)
}

# `convert --db`: a BaseX database folder (inf.basex and tbl.basex), normalised.
.cli_basex_dir <- function(path) {
  p <- sub("/+$", "", normalizePath(path, winslash = "/", mustWork = FALSE))
  if (!.store_is_basex(p)) {
    stop(.cli_cond("not_found", sprintf("%s is not a BaseX database folder (no inf.basex and tbl.basex).", p),
                   next_step = "Give --db the database folder itself, e.g. <GCAM>/output/database_basexdb."))
  }
  p
}

# `convert --out`: the folder that receives <database>_pqt; by default the folder holding the BaseX database. It may
# be a GCAM output folder (stores usually sit next to their database), but never inside a store or a database.
.cli_store_dir <- function(out, src) {
  if (is.null(out)) return(dirname(src))
  o <- sub("/+$", "", normalizePath(out, winslash = "/", mustWork = FALSE))
  .cli_refuse_inside_data(o, "store folder")
}

# `export-basex --out`: the new database folder. It must not exist; its folder name is the database name, which the
# user always gives; it is never inside a store or another database.
.cli_new_db_dir <- function(out) {
  o <- sub("/+$", "", normalizePath(out, winslash = "/", mustWork = FALSE))
  if (file.exists(o)) {
    stop(.cli_cond("refused", sprintf("The folder %s already exists; a BaseX database is written only to a new folder.", o),
                   next_step = "Give --out a new folder; its name becomes the database name."))
  }
  .cli_refuse_inside_data(dirname(o), "parent folder of the new database")
  o
}

#' Check the R setup for this package
#'
#' Reports R and package versions, the Rscript path, arrow's zstd support, free RAM and disk, and whether
#' rgcam and gcamreport are installed. It never installs anything.
#'
#' @param print Print the report.
#' @return A list, invisibly.
#' @export
gpq_doctor <- function(print = TRUE) {
  pk <- c("gcamparquetMI", "arrow", "data.table", "xml2", "jsonlite", "duckdb", "rgcam", "readr", "dplyr",
          "lubridate", "stringr", "gcamreport")
  ver <- vapply(pk, function(p) tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_), "")
  rs <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  mem <- NA_real_; disk <- NA_real_
  if (requireNamespace("ps", quietly = TRUE)) {
    mem <- tryCatch(ps::ps_system_memory()$avail / 1024^3, error = function(e) NA_real_)
    disk <- tryCatch(ps::ps_disk_usage(getwd())$available / 1024^3, error = function(e) NA_real_)
  }
  if (is.na(mem) && .Platform$OS.type == "windows") {
    x <- tryCatch(system2("powershell", c("-NoProfile", "-Command",
                                          "(Get-CimInstance Win32_OperatingSystem).FreePhysicalMemory"),
                          stdout = TRUE, stderr = FALSE), error = function(e) character())
    v <- suppressWarnings(as.numeric(x[length(x)]))
    if (length(v) && !is.na(v)) mem <- v / 1024^2
  }
  rep <- list(r_version = R.version.string, rscript = rs, packages = as.list(ver),
              arrow_zstd = tryCatch(isTRUE(arrow::arrow_info()$capabilities[["zstd"]]), error = function(e) NA),
              free_ram_gb = round(mem, 2), free_disk_gb_working_folder = round(disk, 1),
              install_hint = if (is.na(ver[["rgcam"]])) "rgcam is needed only for the rgcam connection (gpq_conn)." else NULL)
  if (print) utils::str(rep)
  invisible(rep)
}

#' Install the Claude Code skill
#'
#' Copies the skill shipped with the package (`gcam-parquet-query`) to Claude Code's skill folder. It shows the
#' target first and never overwrites an existing copy unless `overwrite = TRUE`. It also records this R's Rscript
#' path in the installed skill.
#'
#' @param scope `"user"` (`~/.claude/skills`) or `"project"` (`.claude/skills` under the working directory).
#' @param path A different skills folder.
#' @param overwrite Replace an existing copy.
#' @return The installed folder, invisibly.
#' @export
gpq_install_skill <- function(scope = c("user", "project"), path = NULL, overwrite = FALSE) {
  scope <- match.arg(scope)
  src <- system.file("claude", "skills", "gcam-parquet-query", package = "gcamparquetMI")
  if (!nzchar(src)) stop("The skill files are missing from this installation of gcamparquetMI.")
  # Claude Code's user folder is %USERPROFILE%\.claude on Windows (R's "~" is the Documents folder there)
  home <- if (.Platform$OS.type == "windows" && nzchar(Sys.getenv("USERPROFILE"))) Sys.getenv("USERPROFILE") else path.expand("~")
  root <- path %||% if (scope == "user") file.path(home, ".claude", "skills") else file.path(getwd(), ".claude", "skills")
  dst <- file.path(root, "gcam-parquet-query")
  message("Skill target: ", normalizePath(dst, winslash = "/", mustWork = FALSE))
  if (dir.exists(dst) && !overwrite) stop("A copy already exists at ", dst, "; use overwrite = TRUE to replace it.")
  dir.create(dst, recursive = TRUE, showWarnings = FALSE)
  for (f in list.files(src, full.names = TRUE)) file.copy(f, dst, overwrite = TRUE)
  rs <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  sk <- file.path(dst, "SKILL.md")
  txt <- readLines(sk, encoding = "UTF-8", warn = FALSE)
  txt <- gsub("{{RSCRIPT}}", normalizePath(rs, winslash = "/", mustWork = FALSE), txt, fixed = TRUE)
  writeLines(enc2utf8(txt), sk, useBytes = TRUE)
  invisible(dst)
}
