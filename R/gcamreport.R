# gcamreport bridge, route H: gcamreport runs unchanged in a callr child process whose working
# directory is `out_dir`. In that child only, rgcam::localDBConn is replaced: for the store's token it returns this
# package's rgcam connection (gpq_conn), so gcamreport's runQuery calls are answered from the Parquet store, and for
# anything else it calls rgcam's own function.

#' Run gcamreport on a Parquet store
#'
#' Builds gcamreport's project file from a Parquet store and, by default, its standardized report, without Java
#' or BaseX. gcamreport runs unchanged in a separate R process whose working directory is `out_dir`; every file
#' of the run is written there. The preflight checks run before any long work and refuse with
#' `gpq_error_refused` when the run cannot succeed.
#'
#' Files in `out_dir`: the project `<store folder>_<prj_name>`, the report `<store folder>_<prj_name
#' without .dat>_standardized` (`.RData`, `.csv`, `.xlsx`, as `save_output` asks), gcamreport's vetting figure
#' `output/figure/vetting.tiff` (when all regions are reported) and an empty `.here` file, which keeps the vetting
#' figure in `out_dir`. An existing project file is reused, as gcamreport itself does; delete it to rebuild.
#' gcamreport's interface is not launched; see gcamreport's own instructions for `launch_gcamreport_ui()`.
#'
#' @param db A store: a `gpq_db` from [gpq_open()] or its path.
#' @param out_dir Folder for everything the run writes; created when missing.
#' @param GCAM_version gcamreport's GCAM version name, for example `"v9.1"`. Required: it cannot be read from
#'   the store.
#' @param scenarios Scenario names; `NULL` reports every scenario of the store.
#' @param prj_name gcamreport's project name (`.dat` is added when missing).
#' @param report `FALSE` stops after the project file.
#' @param dry_run `TRUE` runs only the preflight and the compatibility checks.
#' @param ... Further arguments of `gcamreport::generate_report()`, for example `final_year`, `desired_regions`,
#'   `desired_continents`, `desired_variables` or `save_output`. `db_path`, `db_name`, `prj_name`,
#'   `output_file` and `launch_ui` are set by the bridge.
#' @return Invisibly, a list: `files` (the files written), `seconds` (time of the preflight, the project and the
#'   report), `preflight` (what the checks found) and `peak_gb` (the peak memory of the gcamreport process).
#' @export
gpq_gcamreport <- function(db, out_dir, GCAM_version, scenarios = NULL, prj_name = "gcamreport.dat",
                           report = TRUE, dry_run = FALSE, ...) {
  .gcamreport_launch(db, out_dir, GCAM_version, scenarios, prj_name, report, dry_run, list(...))
}

# The parent side: argument checks that need no gcamreport, then the child process.
.gcamreport_launch <- function(db, out_dir, GCAM_version, scenarios, prj_name, report, dry_run, dots,
                               record = NULL) {
  if (missing(GCAM_version) || is.null(GCAM_version) || !is.character(GCAM_version) || length(GCAM_version) != 1L ||
      is.na(GCAM_version) || !nzchar(GCAM_version)) {
    .gpq_abort("gpq_error_refused",
               "GCAM_version is required: gcamreport's version name (for example \"v9.1\") cannot be read from the store.",
               next_step = "Give GCAM_version, one of gcamreport::available_GCAM_versions.")
  }
  need <- c("callr", "gcamreport", "rgcam")
  miss <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
  if (length(miss)) {
    .gpq_abort("gpq_error_refused", paste0("gpq_gcamreport() needs these packages: ", paste(miss, collapse = ", "), "."),
               next_step = "Install them, then run again.")
  }
  set <- c("db_path", "db_name", "prj_name", "output_file", "launch_ui")
  bad <- intersect(names(dots), set)
  if (length(bad)) {
    .gpq_abort("gpq_error_refused", sprintf("These arguments are set by gpq_gcamreport() and cannot be given: %s.",
                                            paste(bad, collapse = ", ")))
  }
  if (!inherits(db, "gpq_db")) db <- gpq_open(db)
  if (!grepl("\\.(dat|prj)$", prj_name)) prj_name <- paste0(prj_name, ".dat")
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE)
  out_dir <- normalizePath(out_dir, winslash = "/", mustWork = TRUE)
  args <- list(store = db$path, out_dir = out_dir, GCAM_version = GCAM_version, scenarios = scenarios,
               prj_name = prj_name, report = report, dry_run = dry_run, dots = dots, record = record,
               pkg = .gcamreport_pkg_source())
  # The child's temporary folder lies inside out_dir, so the child writes nothing elsewhere. R removes it when the
  # child ends, except files Windows still holds (a DLL that pkgload copied there when loading from source): every
  # temporary folder that appeared during the run is removed here, after the child has exited.
  rtmp_before <- list.files(out_dir, pattern = "^Rtmp", full.names = TRUE, all.files = TRUE)
  on.exit(.gcamreport_rm_tmp(out_dir, rtmp_before), add = TRUE)
  env <- c(callr::rcmd_safe_env(), TMPDIR = out_dir, TMP = out_dir, TEMP = out_dir)
  res <- callr::r(function(a) {
    file.create(file.path(a$out_dir, ".here"))      # before here (via gcamreport) fixes its root
    if (!is.null(a$pkg$source)) {
      pkgload::load_all(a$pkg$source, quiet = TRUE, export_all = FALSE, helpers = FALSE, attach_testthat = FALSE)
    } else {
      loadNamespace("gcamparquetMI", lib.loc = a$pkg$lib)
    }
    get(".gcamreport_child", envir = asNamespace("gcamparquetMI"))(a)
  }, args = list(args), wd = out_dir, env = env, show = TRUE, spinner = FALSE)
  if (!is.null(res$error)) {
    # a refusal keeps its gpq_error class; an error of gcamreport itself keeps gcamreport's classes. Both carry
    # the phase times and the peak memory reached.
    er <- res$error
    cls <- if (isTRUE(er$gpq)) unique(c(er$class, "gpq_error")) else er$class
    stop(errorCondition(er$message, class = cls, next_step = er$next_step, candidates = er$candidates,
                        seconds = er$seconds, peak_gb = er$peak_gb))
  }
  invisible(res)
}

# Remove the temporary folders a child left in out_dir. callr returns while the child process is still exiting, so a
# DLL in its temporary folder can stay locked for a moment: retry for up to 10 seconds.
.gcamreport_rm_tmp <- function(out_dir, before) {
  for (k in 1:50) {
    rtmp <- setdiff(list.files(out_dir, pattern = "^Rtmp", full.names = TRUE, all.files = TRUE), before)
    if (!length(rtmp)) return(invisible(TRUE))
    unlink(rtmp, recursive = TRUE, force = TRUE)
    if (!any(dir.exists(rtmp))) return(invisible(TRUE))
    Sys.sleep(0.2)
  }
  invisible(FALSE)
}

# Where the child loads this package from: the source folder under pkgload, else the installed library.
.gcamreport_pkg_source <- function() {
  path <- getNamespaceInfo("gcamparquetMI", "path")
  if (file.exists(file.path(path, "DESCRIPTION")) && dir.exists(file.path(path, "R")) &&
      !file.exists(file.path(path, "R", "gcamparquetMI.rdb"))) {
    return(list(source = path, lib = NULL))
  }
  list(source = NULL, lib = dirname(path))
}

# ---- In the child -------------------------------------------------------------------------------------------------

# Runs in the callr child (working directory out_dir). Errors come back as list(error = list(message, class, ...)),
# with the phase times and peak memory reached so far.
.gcamreport_child <- function(a) {
  st <- new.env(parent = emptyenv())
  st$secs <- c(preflight = NA_real_, project = NA_real_, report = NA_real_)
  tryCatch(.gcamreport_child_run(a, st), error = function(e) {
    list(error = list(message = conditionMessage(e), class = setdiff(class(e), c("error", "condition")),
                      gpq = inherits(e, "gpq_error"), next_step = e$next_step, candidates = e$candidates,
                      seconds = st$secs, peak_gb = .gcamreport_peak_gb()))
  })
}

.gcamreport_child_run <- function(a, st = new.env(parent = emptyenv())) {
  t0 <- Sys.time()
  # gcamreport reads its data sets with get(..., envir = asNamespace("gcamreport")), which finds them only when the
  # package is attached (its lazy data is on the search path then)
  if (!"package:gcamreport" %in% search()) suppressPackageStartupMessages(attachNamespace("gcamreport"))
  db <- gpq_open(a$store)
  token <- basename(db$path)
  compat <- .gcamreport_compat()
  pre <- .gcamreport_preflight(db, a$GCAM_version, a$scenarios, a$dots, memory = !isTRUE(a$dry_run))
  pre$compatibility <- compat
  dat <- file.path(a$out_dir, paste(token, a$prj_name, sep = "_"))
  pre$project_file <- dat
  pre$project_exists <- file.exists(dat)
  secs <- c(preflight = as.numeric(difftime(Sys.time(), t0, units = "secs")), project = NA_real_, report = NA_real_)
  st$secs <- secs
  if (isTRUE(a$dry_run)) return(list(files = character(), seconds = secs, preflight = pre))

  .gcamreport_hook(db, a$out_dir, token, a$record)
  dots <- a$dots
  if (!pre$project_exists) {
    t1 <- Sys.time()
    # create_project as generate_report calls it (main.R:733-738), with gcamreport's own variable and region
    # arguments; a "*" pattern or an inverse selection is expanded by generate_report, so the project is then
    # built for every variable.
    dv <- dots$desired_variables %||% "All"
    if (any(grepl("*", dv, fixed = TRUE)) || isTRUE(dots$inverse_desired_variables)) dv <- "All"
    gcamreport::create_project(db_path = a$out_dir, db_name = token, prj_name = a$prj_name, scenarios = a$scenarios,
                               desired_regions = pre$desired_regions, desired_variables = dv,
                               GCAM_version = a$GCAM_version, queries_general_file = dots$queries_general_file,
                               queries_nonCO2_file = dots$queries_nonCO2_file)
    secs[["project"]] <- as.numeric(difftime(Sys.time(), t1, units = "secs"))
    st$secs <- secs
  }
  files <- dat
  if (isTRUE(a$report)) {
    t2 <- Sys.time()
    base <- file.path(a$out_dir, paste0(sub("\\.(dat|prj)$", "", basename(dat)), "_standardized"))
    gargs <- c(list(prj_name = dat, scenarios = a$scenarios, launch_ui = FALSE, output_file = base,
                    GCAM_version = a$GCAM_version), dots)
    do.call(gcamreport::generate_report, gargs)
    secs[["report"]] <- as.numeric(difftime(Sys.time(), t2, units = "secs"))
    files <- c(files, paste0(base, c(".RData", ".csv", ".xlsx")),
               file.path(a$out_dir, "output", "figure", "vetting.tiff"))
  }
  list(files = files[file.exists(files)], seconds = secs, preflight = pre, peak_gb = .gcamreport_peak_gb())
}

# Peak working set of this process (Windows), in GB.
.gcamreport_peak_gb <- function() {
  m <- tryCatch(ps::ps_memory_info(), error = function(e) NULL)
  if (is.null(m) || is.na(m["peak_wset"])) return(NA_real_)
  unname(m["peak_wset"]) / 1024^3
}

# rgcam::localDBConn replaced in this process only: the store token (db_path = out_dir, db_name = token) gets the
# Parquet connection; every other call goes to rgcam's own function. `record`: a folder where every runQuery call
# and its table are saved (conformance checks).
.gcamreport_hook <- function(db, out_dir, token, record = NULL) {
  orig <- rgcam::localDBConn
  base <- gpq_conn(dirname(db$path), basename(db$path), validatedb = FALSE)
  hook <- function(dbPath, dbFile, miclasspath = NULL, migabble = TRUE, validatedb = TRUE, maxMemory = "4g") {
    if (identical(dbFile, token) &&
        identical(normalizePath(dbPath, winslash = "/", mustWork = FALSE), out_dir)) {
      conn <- base
      conn$migabble <- migabble
      conn$maxMemory <- maxMemory
      return(conn)
    }
    orig(dbPath, dbFile, miclasspath, migabble, validatedb, maxMemory)
  }
  utils::assignInNamespace("localDBConn", hook, ns = "rgcam")
  if (!is.null(record)) {
    dir.create(record, recursive = TRUE, showWarnings = FALSE)
    n <- 0L
    rq <- function(dbConn, query, scenarios = NULL, regions = NULL, warn.empty = TRUE) {
      n <<- n + 1L
      t0 <- Sys.time()
      res <- runQuery.parquetDBConn(dbConn, query, scenarios, regions, warn.empty)
      saveRDS(list(query = query, scenarios = scenarios, regions = regions, warn.empty = warn.empty,
                   migabble = dbConn$migabble, result = res,
                   seconds = as.numeric(difftime(Sys.time(), t0, units = "secs"))),
              file.path(record, sprintf("e%03d.rds", n)))
      res
    }
    registerS3method("runQuery", "parquetDBConn", rq, envir = asNamespace("rgcam"))
  }
  invisible(TRUE)
}

# Compatibility of the installed rgcam and gcamreport with route H.
.gcamreport_compat <- function() {
  f <- names(formals(rgcam::localDBConn))
  want <- c("dbPath", "dbFile", "miclasspath", "migabble", "validatedb", "maxMemory")
  if (!identical(f, want)) {
    .gpq_abort("gpq_error_refused",
               sprintf("rgcam::localDBConn has the arguments (%s); the bridge was written for (%s).",
                       paste(f, collapse = ", "), paste(want, collapse = ", ")))
  }
  for (g in c("runQuery", "listScenariosInDB")) {
    if (!any(grepl("UseMethod", deparse(body(getExportedValue("rgcam", g))), fixed = TRUE))) {
      .gpq_abort("gpq_error_refused", sprintf("rgcam::%s is no longer an S3 generic; the bridge cannot serve it.", g))
    }
  }
  uses <- .gcamreport_rgcam_uses()
  db_fns <- .gcamreport_rgcam_db_functions()
  new <- setdiff(intersect(uses, db_fns), .gcamreport_known_db_uses)
  if (length(new)) {
    .gpq_abort("gpq_error_refused",
               sprintf("gcamreport calls rgcam database functions the bridge does not serve: %s.", paste(new, collapse = ", ")))
  }
  vers <- c(rgcam = as.character(utils::packageVersion("rgcam")),
            gcamreport = as.character(utils::packageVersion("gcamreport")))
  tested <- c(rgcam = "1.2.0", gcamreport = "1.0.3")
  if (!identical(vers, tested)) {
    .gpq_warn("gpq_warning", sprintf("The bridge was tested with rgcam %s and gcamreport %s; installed: rgcam %s, gcamreport %s.",
                                     tested[1], tested[2], vers[1], vers[2]))
  }
  list(versions = vers, rgcam_uses = uses)
}

# The rgcam database functions gcamreport is known to call (main.R:42-56, 164-170, 245-256).
.gcamreport_known_db_uses <- c("localDBConn", "listScenariosInDB", "runQuery", "addSingleQuery")

# Every rgcam::<name> in gcamreport's namespace functions.
.gcamreport_rgcam_uses <- function() {
  ns <- asNamespace("gcamreport")
  out <- character()
  walk <- function(e) {
    if (missing(e)) return(invisible())          # an empty argument, as in x[, 1]
    if (is.call(e)) {
      if (identical(e[[1]], as.name("::")) || identical(e[[1]], as.name(":::"))) {
        if (identical(as.character(e[[2]]), "rgcam")) out <<- c(out, as.character(e[[3]]))
      }
      lapply(as.list(e), function(x) walk(x))
    }
    invisible()
  }
  for (nm in ls(ns, all.names = TRUE)) {
    f <- get(nm, envir = ns)
    if (is.function(f) && !is.primitive(f)) walk(body(f))
  }
  sort(unique(out))
}

# rgcam functions that reach a database: the connection constructors and every function taking a connection.
.gcamreport_rgcam_db_functions <- function() {
  ex <- getNamespaceExports("rgcam")
  is_db <- vapply(ex, function(nm) {
    f <- getExportedValue("rgcam", nm)
    is.function(f) && (nm %in% c("localDBConn", "remoteDBConn") ||
                         any(c("conn", "dbConn") %in% names(formals(f))))
  }, logical(1))
  sort(ex[is_db])
}

# Preflight: everything gcamreport would otherwise find late. `memory = FALSE` (dry run) reports the
# memory estimate without refusing, since free memory changes before the real run.
.gcamreport_preflight <- function(db, ver, scenarios, dots, memory = TRUE) {
  avail <- gcamreport::available_GCAM_versions
  if (!ver %in% avail) {
    .gpq_abort("gpq_error_refused", sprintf("GCAM_version '%s' is not one of gcamreport's versions: %s.", ver,
                                            paste(avail, collapse = ", ")), candidates = avail)
  }
  sc <- db$scenarios
  if (is.null(scenarios)) scenarios <- unique(sc$name)
  unknown <- setdiff(scenarios, sc$name)
  if (length(unknown)) {
    .gpq_abort("gpq_error_unknown_scenario", sprintf("The scenario '%s' is not in the store %s.", unknown[1], db$path),
               scenario = unknown[1], candidates = .gpq_suggest(unknown[1], unique(sc$name)))
  }
  # rgcam merges the runs of a repeated name and gcamreport reads the name twice
  rep_names <- unique(sc$name[duplicated(sc$name)])
  rep_names <- intersect(rep_names, scenarios)
  if (length(rep_names)) {
    d <- sc[name %in% rep_names]
    .gpq_abort("gpq_error_refused",
               sprintf("The scenario name '%s' has %d runs in the store (dates %s); gcamreport cannot tell them apart.",
                       rep_names[1], sum(d$name == rep_names[1]), paste(d$date[d$name == rep_names[1]], collapse = ", ")),
               candidates = paste0(d$name, ",date=", d$date))
  }
  # regions: gcamreport maps the store's regions through reg_cont_<ver>
  rc <- get(paste0("reg_cont_", ver), envir = as.environment("package:gcamreport"))
  known <- unique(rc$region[rc$continent != "World"])
  store_regions <- .evaluate_all_regions(db)
  dr <- dots$desired_regions %||% "All"
  dc <- dots$desired_continents %||% "All"
  # generate_report refuses these too (main.R:614-642), but only after the project has been built
  bad_r <- if (identical(dr, "All")) character() else setdiff(dr, c(known, "World"))
  bad_c <- if (identical(dc, "All")) character() else setdiff(dc, unique(rc$continent))
  if (length(bad_r) || length(bad_c)) {
    .gpq_abort("gpq_error_refused",
               sprintf("gcamreport's %s region map has no %s '%s'.", ver, if (length(bad_r)) "region" else "continent",
                       c(bad_r, bad_c)[1]),
               candidates = if (length(bad_r)) known else unique(rc$continent))
  }
  if (!identical(dc, "All")) dr <- rc$region[rc$continent %in% dc]
  extra <- setdiff(store_regions, known)
  if (length(extra)) {
    .gpq_abort("gpq_error_refused",
               sprintf("The store has regions that gcamreport's %s region map does not know: %s.", ver,
                       paste(extra, collapse = ", ")), candidates = known)
  }
  want <- if (identical(dr, "All")) known else intersect(dr, known)
  missing_r <- setdiff(want, store_regions)
  if (length(missing_r)) {
    .gpq_abort("gpq_error_refused",
               sprintf("gcamreport's %s region map expects %d region(s) that the store lacks: %s.", ver,
                       length(missing_r), paste(utils::head(missing_r, 8), collapse = ", ")),
               candidates = store_regions,
               next_step = "Give desired_regions with regions of the store.")
  }
  # model periods and final_year (main.R:742-776)
  yrs <- gpq_years(db)
  fy <- min(dots$final_year %||% 2100, max(yrs))
  if (fy < 2025 || !fy %in% yrs) {
    .gpq_abort("gpq_error_refused",
               sprintf("final_year %s does not fit the store's model periods (%s): it must be a period of at least 2025.",
                       fy, paste(yrs[yrs >= 2025], collapse = ", ")), candidates = yrs[yrs >= 2025])
  }
  est <- .gcamreport_estimate(db, length(scenarios), all = identical(dots$desired_variables %||% "All", "All"))
  free <- .gcamreport_free_gb()
  if (memory && !is.na(free) && est$gb > free) {
    .gpq_abort(c("gpq_error_memory_budget", "gpq_error_refused"),
               sprintf("The run needs about %.1f GB of memory and %.1f GB is free.", est$gb, free),
               next_step = "Free memory, or run fewer scenarios at a time.")
  }
  list(scenarios = scenarios, store_regions = store_regions, desired_regions = dr, final_year = fy, years = yrs,
       estimate = est, free_gb = free)
}

# Estimated peak memory (GB) and time (seconds) of a run, from a one-variable test run of 33.2 M rows, scaled by the node
# rows per scenario document. `all = FALSE` (a variable subset): the base only, since the subset's queries are not
# known before gcamreport selects them.
.gcamreport_estimate <- function(db, n_scen, all = TRUE) {
  rows <- sum(vapply(db$scenarios$data_file, function(f) arrow::open_dataset(f)$num_rows, numeric(1)))
  per <- rows / max(nrow(db$scenarios), 1)
  scale <- per / .gcamreport_spike$rows_per_scenario
  sp <- .gcamreport_spike
  list(gb = sp$gb_base + if (all) sp$gb_per_scenario * scale else 0,
       seconds = sp$sec_base + if (all) sp$sec_per_scenario * scale * n_scen else 0)
}

# Measured on 2026-12-02. Full run: gcamreport v9.1, all variables, on
# a GCAM 9.1 Reference run to 2100 (1 scenario, 48,527,288 node rows): 5,536 s to the finished report, peak 11.73 GB in the
# gcamreport process. Base: a one-variable run on a 33.2 M-row run, 37 s and 2.24 GB.
.gcamreport_spike <- list(rows_per_scenario = 48527288, gb_base = 2.24, gb_per_scenario = 11.73 - 2.24,
                          sec_base = 37, sec_per_scenario = 5536 - 37)

.gcamreport_free_gb <- function() {
  tryCatch(ps::ps_system_memory()$avail / 1024^3, error = function(e) NA_real_)
}
