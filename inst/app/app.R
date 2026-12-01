# GCAM Parquet Interface: ModelInterface's DbViewer layout, started by gpq_gui().
# The server logic lives in R/gui.R (tested there); this file wires it to the page (www/gui.js, www/gui.css).
library(shiny)

G <- function(name) get(name, envir = asNamespace("gcamparquetMI"))
`%||%` <- function(a, b) if (is.null(a)) b else a
args <- G(".gpq_env")$gui_args %||% list()
app_title <- G(".gui_title")

menu_item <- function(label, cmd = NULL) {
  if (is.null(cmd)) div(class = "gpq-item gpq-disabled", label) else div(class = "gpq-item", `data-cmd` = cmd, label)
}
menubar <- div(id = "gpq-menubar",
  div(class = "gpq-menu", span(class = "gpq-mlabel", "File"),
      div(class = "gpq-dropdown",
          div(class = "gpq-item gpq-sub", "Open",
              div(class = "gpq-dropdown gpq-submenu", menu_item("DB Open", "dbopen"), menu_item("Batch File", "batch"))),
          menu_item("Import BASEX/XMLDB", "import"),
          menu_item("Export to BASEX/XMLDB", "export"),
          menu_item("Open Recent Files"),
          menu_item("Compare with MI CSV", "compare"),
          div(class = "gpq-sep"),
          div(id = "gpq-msave", class = "gpq-item gpq-disabled", `data-cmd` = "save", "Save"),
          div(id = "gpq-msaveas", class = "gpq-item gpq-disabled", `data-cmd` = "saveas", "Save As"),
          menu_item("Manage DB", "managedb"),
          div(class = "gpq-sep"),
          menu_item("Quit", "quit"))),
  div(class = "gpq-menu", span(class = "gpq-mlabel", "Edit"),
      div(class = "gpq-dropdown", menu_item("Undo"), menu_item("Redo"), div(class = "gpq-sep"),
          menu_item("Copy", "copy"), menu_item("Paste"))),
  div(class = "gpq-menu", span(class = "gpq-mlabel", "Help"),
      div(class = "gpq-dropdown", menu_item("About", "about"))))

ui <- bootstrapPage(
  title = app_title,
  tags$head(tags$link(rel = "stylesheet", href = "gui.css"), tags$script(src = "gui.js")),
  div(id = "gpq-app",
      menubar,
      div(id = "gpq-top",
          div(id = "gpq-lists",
              div(id = "gpq-scn-pane", class = "gpq-pane", div(class = "gpq-label", "Scenario"),
                  tags$select(id = "gpq-scn", multiple = NA)),
              div(class = "gpq-vsplit", `data-split` = "scenarioRegionSplit"),
              div(id = "gpq-reg-pane", class = "gpq-pane", div(class = "gpq-label", "Regions"),
                  tags$select(id = "gpq-reg", multiple = NA)),
              div(class = "gpq-vsplit", `data-split` = "queriesSplit"),
              div(id = "gpq-q-pane", class = "gpq-pane", div(class = "gpq-label", "Queries"),
                  div(id = "gpq-tree", tabindex = "0"),
                  div(class = "gpq-buttons",
                      tags$button(id = "gpq-run", class = "gpq-btn", disabled = NA, "Run Query"),
                      div(class = "gpq-glue"),
                      tags$button(class = "gpq-btn", disabled = NA, "Update Single Queries"),
                      tags$button(class = "gpq-btn", disabled = NA, "Create"),
                      tags$button(class = "gpq-btn", disabled = NA, "Remove"),
                      tags$button(id = "gpq-edit", class = "gpq-btn", disabled = NA, "Edit"))))),
      div(class = "gpq-hsplit", `data-split` = "tableCreatorSplit"),
      div(id = "gpq-results", div(id = "gpq-tabstrip"), div(id = "gpq-tabbodies"))),
  div(id = "gpq-tip")
)

server <- function(input, output, session) {
  settings <- G(".gui_settings_read")()
  save_setting <- function(key, value) {
    settings[[key]] <<- value
    try(G(".gui_settings_write")(settings), silent = TRUE)
  }
  st <- new.env(parent = emptyenv())
  st$db <- NULL; st$cat <- NULL; st$tree <- NULL; st$tabs <- list(); st$k <- 0L; st$active <- NULL
  st$scn <- character(); st$reg <- character(); st$sel <- character(); st$flow <- list()
  st$view <- NULL; st$pasted <- list(); st$stamp <- NULL; st$editing <- NULL
  cores <- suppressWarnings(as.integer(settings$coresToUse %||% "2"))
  pool <- G(".gui_pool_new")(if (is.na(cores) || cores < 1L) 2L else cores, args$pkg_path %||% "")
  session$onSessionEnded(function() {
    G(".gui_pool_close")(pool)
    if (isTRUE(args$launch)) stopApp()
  })
  send <- function(type, msg = list()) session$sendCustomMessage(type, msg)
  message_dialog <- function(title, text) {
    showModal(modalDialog(title = title, tags$p(style = "white-space: pre-wrap", text),
                          footer = modalButton("OK"), easyClose = TRUE))
  }
  last_dir <- function() settings$lastDirectory %||% (if (!is.null(st$db)) dirname(st$db$path) else getwd())
  properties <- function() G(".gui_properties")(settings, st$db$path)

  # ---- database and query file -----------------------------------------------------------------------------------
  open_db <- function(db) {
    if (!inherits(db, "gpq_db")) {
      path <- db
      db <- tryCatch(G("gpq_open")(path, convert = "never"), error = function(e) {
        if (inherits(e, "gpq_error_not_converted")) {
          st$offer <- path
          showModal(modalDialog(title = "Import BaseX Database",
            tags$p("No Parquet store exists for this BaseX database. Import it now?"),
            footer = tagList(actionButton("offer_import", "Import", class = "btn-sm btn-primary"), modalButton("Cancel"))))
        } else {
          message_dialog("DB Open Error", paste0("Could not open the xml database.\n", conditionMessage(e)))
        }
        NULL
      })
    }
    if (is.null(db)) return(invisible(FALSE))
    st$db <- db
    sc <- G(".gui_scenario_items")(db)
    rg <- G(".gui_region_items")(db)
    st$scn <- sc$selected; st$reg <- rg$selected
    send("gpq_lists", list(scn = sc, reg = rg))
    send("gpq_title", list(text = sprintf("[%s] - %s", normalizePath(db$path, winslash = "\\", mustWork = FALSE), app_title)))
    save_setting("lastDirectory", dirname(db$path))
    if (is.null(st$cat)) find_catalog()
    invisible(TRUE)
  }
  # The tree as shown: the query file's tree plus the "Pasted queries" group; `select` the ids to select.
  send_tree <- function(select = NULL) {
    st$view <- G(".gui_tree_with_pasted")(st$tree, st$pasted)
    send("gpq_tree", list(tree = st$view, select = as.list(select %||% character())))
    send("gpq_save_enabled", list(on = length(st$pasted) > 0L))
  }
  file_stamp <- function(f) { i <- file.info(f); paste(i$size, as.numeric(i$mtime)) }
  load_catalog <- function(file, keep = FALSE) {
    cat <- tryCatch(G("gpq_catalog")(file), error = function(e) NULL)
    if (is.null(cat)) return(FALSE)
    old <- st$view
    st$cat <- cat
    st$stamp <- file_stamp(attr(cat, "file"))
    st$tree <- G(".gui_tree")(cat)
    new <- G(".gui_tree_with_pasted")(st$tree, st$pasted)
    send_tree(if (keep && !is.null(old)) G(".gui_keep_selection")(old, new, st$sel))
    save_setting("queryFile", attr(cat, "file"))
    TRUE
  }
  # The query file is read again when it changes on disk, keeping the selection (and the pasted queries).
  observe({
    invalidateLater(2000)
    f <- if (!is.null(st$cat)) attr(st$cat, "file")
    if (!is.null(f) && file.exists(f) && !identical(file_stamp(f), st$stamp)) load_catalog(f, keep = TRUE)
  })
  # A tree node's query: its XML, title, catalogue position (NA when pasted) and tooltip.
  node_query <- function(id) {
    if (startsWith(id, "p")) {
      p <- st$pasted[[as.integer(sub("^p", "", id))]]
      return(list(xml = p$xml, title = p$title, position = NA_integer_, tooltip = G(".gui_tree_nodes")(st$view)[[id]]$tooltip))
    }
    pos <- as.integer(sub("^q", "", id))
    list(xml = st$cat$xml[pos], title = st$cat$title[pos], position = pos,
         tooltip = G(".gui_tree_nodes")(st$view)[[id]]$tooltip)
  }
  find_catalog <- function() {
    cand <- c(settings$queryFile, if (!is.null(st$db)) file.path(dirname(st$db$path), "queries", "Main_queries.xml"))
    for (f in cand) if (!is.null(f) && file.exists(f) && load_catalog(f)) return(invisible(TRUE))
    path_dialog("qfile", "Could not find query file.  Please select one.", last_dir(), "open")
  }

  # ---- path dialogs (a path field and the Windows file chooser) --------------------------------------------------
  path_dialog <- function(id, title, value, kind, extra = NULL) {
    st$flow[[id]] <- kind
    showModal(modalDialog(title = title, size = "m",
      div(class = "gpq-pathrow", textInput(paste0("p_", id), NULL, value, width = "100%"),
          if (.Platform$OS.type == "windows") actionButton(paste0("c_", id), "Choose...", class = "btn-sm")),
      extra,
      footer = tagList(actionButton(paste0("ok_", id), "Ok", class = "btn-sm btn-primary"), modalButton("Cancel"))))
  }
  choose_into <- function(id, kind, caption) {
    cur <- input[[paste0("p_", id)]] %||% ""
    start <- if (nzchar(cur)) cur else last_dir()
    p <- if (kind == "dir") utils::choose.dir(default = normalizePath(start, mustWork = FALSE), caption = caption) else
      utils::choose.files(default = file.path(normalizePath(if (dir.exists(start)) start else dirname(start), mustWork = FALSE), "*"),
                          caption = caption, multi = FALSE)
    if (length(p) && !is.na(p[1])) updateTextInput(session, paste0("p_", id), value = gsub("\\\\", "/", p[1]))
  }
  for (id in c("db", "qfile", "bq", "bout", "imp", "exs", "exo", "saveas")) local({
    id <- id
    observeEvent(input[[paste0("c_", id)]], {
      choose_into(id, if (id %in% c("db", "imp", "exs", "exo")) "dir" else "file", "Select")
      # the new BaseX folder does not exist yet: the chooser gives its parent, the user adds the name
      if (id == "exo") updateTextInput(session, "p_exo", value = sub("/*$", "/", input$p_exo %||% ""))
    })
  })

  observeEvent(input$ok_db, {
    p <- input$p_db
    removeModal()
    open_db(p)
  })
  observeEvent(input$ok_qfile, {
    p <- input$p_qfile
    if (!file.exists(p) || !load_catalog(p)) return(message_dialog("Error", paste0("Could not read the query file ", p)))
    removeModal()
  })

  # ---- menus -----------------------------------------------------------------------------------------------------
  observeEvent(input$gpq_menu, {
    cmd <- input$gpq_menu$cmd
    if (cmd == "dbopen") {
      path_dialog("db", "Choose XML Database", if (!is.null(st$db)) st$db$path else last_dir(), "dir")
    } else if (cmd == "batch") {
      if (is.null(st$db)) return(message_dialog("Batch Query Error", "Please open a database first."))
      path_dialog("bq", "Open batch Query File", last_dir(), "open")
    } else if (cmd == "import") {
      showModal(modalDialog(title = "Import BaseX Database", size = "l",
        div(class = "gpq-field", tags$label("BaseX database folder"),
            div(class = "gpq-pathrow", textInput("p_imp", NULL, "", width = "100%"),
                if (.Platform$OS.type == "windows") actionButton("c_imp", "Choose...", class = "btn-sm"))),
        uiOutput("imp_target"),
        footer = tagList(actionButton("ok_imp", "Ok", class = "btn-sm btn-primary"), modalButton("Cancel"))))
    } else if (cmd == "export") {
      showModal(modalDialog(title = "Export to BASEX/XMLDB", size = "l",
        div(class = "gpq-field", tags$label("Parquet store"),
            div(class = "gpq-pathrow", textInput("p_exs", NULL, if (!is.null(st$db)) st$db$path else "", width = "100%"),
                if (.Platform$OS.type == "windows") actionButton("c_exs", "Choose...", class = "btn-sm"))),
        div(class = "gpq-field", tags$label("New BaseX database folder"),
            div(class = "gpq-pathrow", textInput("p_exo", NULL, "", width = "100%"),
                if (.Platform$OS.type == "windows") actionButton("c_exo", "Choose...", class = "btn-sm"))),
        footer = tagList(actionButton("ok_exp", "Ok", class = "btn-sm btn-primary"), modalButton("Cancel"))))
    } else if (cmd == "managedb") {
      if (is.null(st$db)) return(message_dialog("Manage Database", "Please open a database first."))
      manage_dialog()
    } else if (cmd == "compare") {
      if (is.null(st$db)) return(message_dialog("Batch Query Error", "Please open a database first."))
      compare_dialog()
    } else if (cmd == "about") {
      showModal(modalDialog(title = "About", footer = modalButton("OK"), easyClose = TRUE,
        tags$p(tags$b(app_title)),
        tags$p(sprintf("gcamparquetMI %s", as.character(utils::packageVersion("gcamparquetMI")))),
        tags$p("ModelInterface's tables and batch CSV from GCAM output stored as Parquet, without Java."),
        tags$p("Copyright KAIST IAM Group. Licensed under the Educational Community License 2.0.")))
    } else if (cmd == "quit") {
      send("gpq_close_window")
      stopApp()
    }
  })

  # ---- lists and tree --------------------------------------------------------------------------------------------
  observeEvent(input$gpq_scn, st$scn <- as.character(unlist(input$gpq_scn)), ignoreNULL = FALSE)
  observeEvent(input$gpq_reg, st$reg <- as.character(unlist(input$gpq_reg)), ignoreNULL = FALSE)
  observeEvent(input$gpq_tree_sel, {
    st$sel <- as.character(unlist(input$gpq_tree_sel))
    queries <- st$sel[grepl("^[qp][0-9]+$", st$sel)]
    send("gpq_run_enabled", list(on = !is.null(st$view) && G(".gui_can_run")(st$sel, st$view),
                                 edit = length(queries) == 1L && length(st$sel) == 1L))
  }, ignoreNULL = FALSE)

  # ---- custom queries: Ctrl+V in the tree, Edit Query, File > Save and Save As -----------------------------------
  observeEvent(input$gpq_paste, {
    items <- G(".gui_paste_queries")(input$gpq_paste$text)
    if (!length(items) || is.null(st$tree)) return()
    n0 <- length(st$pasted)
    st$pasted <- c(st$pasted, items)
    send_tree(paste0("p", n0 + seq_along(items)))
  })
  observeEvent(input$gpq_edit, {
    if (length(st$sel) != 1L || !grepl("^[qp][0-9]+$", st$sel)) return()
    q <- node_query(st$sel)
    st$editing <- st$sel
    showModal(modalDialog(title = "Edit Query", size = "l",
      textAreaInput("edit_xml", NULL, q$xml, width = "100%", rows = 16, resize = "vertical"),
      div(id = "gpq-edit-check", class = "gpq-label", uiOutput("edit_check")),
      footer = tagList(actionButton("edit_run", "Run", class = "btn-sm btn-primary"),
                       actionButton("edit_save", "Save", class = "btn-sm"), modalButton("Cancel"))))
  })
  edit_xml <- debounce(reactive(input$edit_xml), 400)
  output$edit_check <- renderUI({
    x <- edit_xml()
    if (is.null(x)) return(NULL)
    G(".gui_check_line")(G("gpq_check_query")(x))
  })
  run_xml <- function(xml, title, position, tooltip, focus = TRUE) {
    msg <- G(".gui_run_check")(st$scn, st$reg, "x")
    if (is.null(st$db)) msg <- "Please select Scenarios to run the query against"
    if (!is.null(msg)) return(message_dialog("Run Query Error", msg))
    id <- new_tab(title, tooltip, focus)
    G(".gui_pool_submit")(pool, id, ".gui_run_query",
                          list(store = st$db$path, docs = as.integer(st$scn), xml = xml,
                               regions = st$reg, position = position, properties = properties()))
  }
  observeEvent(input$edit_run, {
    x <- input$edit_xml
    ck <- G("gpq_check_query")(x)
    if (ck$kind %in% c("calculated") || is.na(ck$title)) return(message_dialog("Run Query Error", G(".gui_check_line")(ck)))
    removeModal()
    run_xml(x, ck$title, NA_integer_, NULL)
  })
  observeEvent(input$edit_save, {
    items <- G(".gui_paste_queries")(input$edit_xml)
    if (length(items) != 1L) return(message_dialog("Edit Query", G(".gui_check_line")(G("gpq_check_query")(input$edit_xml))))
    k <- if (startsWith(st$editing, "p")) as.integer(sub("^p", "", st$editing)) else length(st$pasted) + 1L
    st$pasted[[k]] <- items[[1]]
    removeModal()
    send_tree(paste0("p", k))
  })
  observeEvent(input$gpq_menu, {
    cmd <- input$gpq_menu$cmd
    if (!cmd %in% c("save", "saveas") || !length(st$pasted)) return()
    if (cmd == "save") {
      f <- attr(st$cat, "file")
      showModal(modalDialog(title = "Save",
        tags$p(sprintf("Add %d pasted queries to %s? The current file goes to the Recycle Bin first.", length(st$pasted), f)),
        footer = tagList(actionButton("save_ok", "Save", class = "btn-sm btn-primary"), modalButton("Cancel"))))
    } else {
      path_dialog("saveas", "Save As", file.path(dirname(attr(st$cat, "file")), ""), "save")
    }
  })
  observeEvent(input$save_ok, {
    f <- attr(st$cat, "file")
    res <- tryCatch(G(".gui_save_query_file")(f, vapply(st$pasted, `[[`, "", "xml")), error = function(e) e)
    removeModal()
    if (inherits(res, "error")) return(message_dialog("Save", conditionMessage(res)))
    st$pasted <- list()
    load_catalog(f, keep = TRUE)
  })
  observeEvent(input$ok_saveas, {
    p <- input$p_saveas
    if (!nzchar(p) || dir.exists(p)) return()
    if (!grepl("[.]xml$", p, ignore.case = TRUE)) p <- paste0(p, ".xml")
    if (file.exists(p)) return(message_dialog("Save As", paste0(p, " exists; choose a new file name.")))
    writeLines(G(".gui_new_query_file")(vapply(st$pasted, `[[`, "", "xml")), p, useBytes = TRUE)
    removeModal()
  })

  # ---- Run Query -------------------------------------------------------------------------------------------------
  new_tab <- function(title, tooltip, focus) {
    st$k <- st$k + 1L
    id <- paste0("t", st$k)
    st$tabs[[id]] <- list(title = title, grid = NULL, ver = 0L, kind = "query")
    send("gpq_tab_add", list(id = id, title = title, tooltip = tooltip %||% "", focus = focus))
    id
  }
  observeEvent(input$gpq_run, {
    if (is.null(st$db)) return(message_dialog("Run Query Error", "Please select Scenarios to run the query against"))
    qs <- st$sel[grepl("^[qp][0-9]+$", st$sel)]
    msg <- G(".gui_run_check")(st$scn, st$reg, qs)
    if (!is.null(msg)) return(message_dialog("Run Query Error", msg))
    if (!G(".gui_can_run")(st$sel, st$view)) return()
    first <- TRUE
    for (q in qs) {
      nq <- node_query(q)
      run_xml(nq$xml, nq$title, nq$position, nq$tooltip, first)
      first <- FALSE
    }
  })

  # ---- jobs ------------------------------------------------------------------------------------------------------
  observe({
    invalidateLater(250)
    for (d in G(".gui_pool_poll")(pool)) finish(d)
    conv_progress()
  })
  finish <- function(d) {
    if (startsWith(d$id, "batch")) return(finish_batch(d))
    if (startsWith(d$id, "import") || startsWith(d$id, "export")) return(finish_conv(d))
    if (startsWith(d$id, "remove") || startsWith(d$id, "rename")) return(finish_manage(d))
    tab <- st$tabs[[d$id]]
    if (is.null(tab)) return()
    if (!is.null(d$error)) return(send("gpq_tab_error", list(id = d$id, text = d$error)))
    if (tab$kind == "compare") {
      g <- G(".gui_grid_source")(d$result, "Compare with MI CSV")
      summary <- G(".gui_compare_summary")(d$result)
    } else {
      b <- d$result
      if (!is.null(b$error)) return(send("gpq_tab_error", list(id = d$id, text = paste0(b$title, " had error: ", b$error))))
      if (inherits(b$table, "gpq_mi_multi")) {
        # ModelInterface's multi-table result: the title line, then one grid per sub-table under its label line
        gs <- lapply(G(".gui_grid_sources")(b$table), function(g) { g$ver <- 0L; g })
        st$tabs[[d$id]]$grids <- gs
        st$tabs[[d$id]]$multi <- b
        send("gpq_tab_grids", list(id = d$id, head = G(".gui_multi_head")(b$table),
          grids = lapply(seq_along(gs), function(k) list(id = paste0(d$id, ".", k), label = b$table$tables[[k]]$label,
                                                          header = gs[[k]]$header, double = gs[[k]]$double,
                                                          width = gs[[k]]$width, n = gs[[k]]$n, ver = 0L))))
        if (identical(st$active, d$id)) send_drag(d$id)
        return()
      }
      g <- G(".gui_grid_source")(b$table)
      summary <- NULL
    }
    g$ver <- 0L
    st$tabs[[d$id]]$grid <- g
    send("gpq_tab_grid", list(id = d$id, header = g$header, double = g$double, width = g$width, n = g$n,
                              summary = summary, ver = 0L))
    if (identical(st$active, d$id)) send_drag(d$id)
  }
  send_drag <- function(id) {
    tab <- st$tabs[[id]]
    if (!is.null(tab$multi)) {
      return(send("gpq_drag", list(id = id, text = G(".gui_drag_text_multi")(tab$multi$title, tab$multi$table, tab$grids))))
    }
    g <- tab$grid
    if (is.null(g)) return()
    if (as.numeric(g$n) * length(g$header) > 2e6) return(send("gpq_drag", list(id = id, text = NULL)))
    send("gpq_drag", list(id = id, text = G(".gui_drag_text")(g)))
  }
  # Grid ids: the tab id for a single grid, "<tab>.<k>" for the k-th sub-table of a multi-table result.
  grid_ref <- function(gid) { p <- strsplit(gid, ".", fixed = TRUE)[[1]]; list(tab = p[1], k = if (length(p) > 1L) as.integer(p[2]) else NA_integer_) }
  get_grid <- function(gid) {
    r <- grid_ref(gid); t <- st$tabs[[r$tab]]
    if (is.null(t)) NULL else if (is.na(r$k)) t$grid else t$grids[[r$k]]
  }
  set_grid <- function(gid, g) {
    r <- grid_ref(gid)
    if (is.na(r$k)) st$tabs[[r$tab]]$grid <- g else st$tabs[[r$tab]]$grids[[r$k]] <- g
  }

  # ---- tabs and grid ---------------------------------------------------------------------------------------------
  observeEvent(input$gpq_tab_selected, {
    st$active <- input$gpq_tab_selected$id
    send_drag(st$active)
  })
  observeEvent(input$gpq_tab_close, {
    id <- input$gpq_tab_close$id
    G(".gui_pool_cancel")(pool, id)
    st$tabs[[id]] <- NULL
  })
  observeEvent(input$gpq_rows, {
    r <- input$gpq_rows
    g <- get_grid(r$id)
    if (is.null(g)) return()
    cells <- G(".gui_grid_cells")(g, as.integer(r$from), as.integer(r$to))
    send("gpq_rows", list(id = r$id, ver = g$ver, from = r$from,
                          cells = unname(lapply(seq_len(nrow(cells)), function(i) cells[i, ]))))
  })
  observeEvent(input$gpq_sort, {
    r <- input$gpq_sort
    g <- get_grid(r$id)
    if (is.null(g)) return()
    g$sort <- G(".gui_sort_click")(g$sort, as.integer(r$col), isTRUE(r$shift), isTRUE(r$ctrl))
    g$order <- G(".gui_sort_order")(g, g$sort)
    g$ver <- g$ver + 1L
    set_grid(r$id, g)
    send("gpq_sorted", list(id = r$id, ver = g$ver, sort = unname(lapply(g$sort, as.list))))
    send_drag(grid_ref(r$id)$tab)
  })
  observeEvent(input$gpq_copy, {
    r <- input$gpq_copy
    g <- get_grid(r$id)
    if (is.null(g)) return()
    span <- function(x) unlist(lapply(x, function(p) seq.int(p[[1]], p[[2]])))
    res <- G(".gui_copy_text")(g, span(r$rows), span(r$cols))
    if (!is.null(res$error)) return(message_dialog(res$error, res$error))
    if (!is.null(res$text)) send("gpq_clip", list(text = res$text))
  })
  observeEvent(input$gpq_split, save_setting(input$gpq_split$name, as.character(round(input$gpq_split$px))))

  # ---- Batch File ------------------------------------------------------------------------------------------------
  observeEvent(input$ok_bq, {
    p <- input$p_bq
    if (!file.exists(p)) return(message_dialog("Batch Query Error", paste0("Could not find queries to run in batch file:\n", p)))
    st$batch_file <- p
    save_setting("lastDirectory", dirname(p))
    path_dialog("bout", "Select Where to Save Output", file.path(dirname(p), "output.csv"), "save")
  })
  observeEvent(input$ok_bout, {
    p <- input$p_bout
    if (grepl("[.]xls$", p, ignore.case = TRUE)) {
      return(message_dialog("Batch Query Error", "Excel output (.xls) is not available in this version; choose a .csv file."))
    }
    if (!grepl("[.]csv$", p, ignore.case = TRUE)) p <- paste0(p, ".csv")
    if (!dir.exists(dirname(p))) return(message_dialog("Batch Query Error", "There was an error while trying to write results"))
    st$batch_out <- p
    sc <- G(".gui_scenario_items")(st$db)
    flag <- function(key, default) tolower(settings[[key]] %||% default) == "true"
    showModal(modalDialog(title = "Select Scenarios to Run", size = "m",
      div(class = "gpq-label", "Select Scenarios:"),
      tags$select(id = "gpq-bscn", class = "gpq-dlglist", multiple = NA,
                  lapply(seq_along(sc$value), function(i) tags$option(value = sc$value[i], sc$label[i]))),
      checkboxInput("b_sheets", "Place all results in different sheets", flag("batchQueryResultsInDifferentSheets", "false")),
      checkboxInput("b_over", "Overwrite selected file if it exists", flag("batchQueryReplaceResults", "false")),
      checkboxInput("b_charts", "Include charts with results", flag("batchQueryIncludeCharts", "true")),
      checkboxInput("b_split", "Split runs into different sheets", flag("batchQuerySplitRunsInDifferentSheets", "false")),
      footer = tagList(tags$button(id = "gpq-bok", class = "btn btn-default btn-sm btn-primary", disabled = NA, "Ok"),
                       modalButton("Cancel"))))
  })
  observeEvent(input$gpq_bok, {
    docs <- as.character(unlist(input$gpq_bok$docs))
    if (!length(docs)) return()
    save_setting("batchQueryResultsInDifferentSheets", tolower(as.character(isTRUE(input$b_sheets))))
    save_setting("batchQueryReplaceResults", tolower(as.character(isTRUE(input$b_over))))
    save_setting("batchQueryIncludeCharts", tolower(as.character(isTRUE(input$b_charts))))
    save_setting("batchQuerySplitRunsInDifferentSheets", tolower(as.character(isTRUE(input$b_split))))
    st$k <- st$k + 1L
    st$batch_job <- paste0("batch", st$k)
    G(".gui_pool_submit")(pool, st$batch_job, ".gui_run_batch",
                          list(store = st$db$path, query_file = st$batch_file, docs = as.integer(docs),
                               split_runs = isTRUE(input$b_split), out = st$batch_out, properties = properties()))
    showModal(modalDialog(title = "Batch Query", div(class = "gpq-spinner gpq-big"),
                          footer = actionButton("batch_cancel", "Cancel", class = "btn-sm")))
  })
  observeEvent(input$batch_cancel, {
    if (!is.null(st$batch_job)) G(".gui_pool_cancel")(pool, st$batch_job)
    st$batch_job <- NULL
    removeModal()
  })
  finish_batch <- function(d) {
    if (!identical(d$id, st$batch_job)) return()
    st$batch_job <- NULL
    removeModal()
    if (!is.null(d$error)) return(message_dialog("Batch Query Error", d$error))
    m <- G(".gui_batch_message")(d$result$errors)
    message_dialog(m$title, m$text)
  }

  # ---- Import BASEX/XMLDB and Export to BASEX/XMLDB (the converter) ---------------------------------------------
  output$imp_target <- renderUI({
    p <- input$p_imp %||% ""
    if (!nzchar(p)) return(NULL)
    div(class = "gpq-label", paste("Parquet store to create:", G(".gui_import_store")(p)))
  })
  start_conv <- function(kind, title, fun, args) {
    st$k <- st$k + 1L
    progress <- tempfile(fileext = ".txt")
    st$conv <- list(id = paste0(kind, st$k), kind = kind, title = title, progress = progress, t0 = Sys.time(), shown = "")
    G(".gui_pool_submit")(pool, st$conv$id, fun, c(args, list(progress = progress)))
    showModal(modalDialog(title = title,
                          div(class = "gpq-bar", div(id = "gpq-bar-fill", class = "gpq-bar-fill")),
                          div(id = "gpq-progress", class = "gpq-progress"),
                          footer = actionButton("conv_cancel", "Cancel", class = "btn-sm")))
  }
  observeEvent(input$ok_imp, {
    p <- input$p_imp
    if (!nzchar(p %||% "")) return()
    save_setting("lastDirectory", dirname(p))
    start_conv("import", "Import BaseX Database", ".gui_run_import", list(basex_dir = p))
  })
  observeEvent(input$offer_import, {
    start_conv("import", "Import BaseX Database", ".gui_run_import", list(basex_dir = st$offer))
  })
  observeEvent(input$ok_exp, {
    s <- input$p_exs %||% ""; o <- sub("[/\\\\]+$", "", input$p_exo %||% "")
    if (!nzchar(s) || !nzchar(o)) return()
    save_setting("lastDirectory", dirname(o))
    start_conv("export", "Export to BASEX/XMLDB", ".gui_run_export", list(store = s, out_dir = o))
  })
  observeEvent(input$conv_cancel, {
    if (!is.null(st$conv)) G(".gui_pool_cancel")(pool, st$conv$id)
    st$conv <- NULL
    removeModal()
  })
  conv_progress <- function() {
    cv <- st$conv
    if (is.null(cv)) return()
    secs <- as.numeric(difftime(Sys.time(), cv$t0, units = "secs"))
    p <- G(".gui_progress_line")(cv$progress)
    text <- G(".gui_progress_text")(p, secs)
    if (!identical(text, cv$shown)) {
      st$conv$shown <- text
      send("gpq_progress", list(text = text, share = if (is.na(p$share)) NULL else p$share))
    }
  }
  finish_conv <- function(d) {
    cv <- st$conv
    if (is.null(cv) || !identical(d$id, cv$id)) return()
    st$conv <- NULL
    unlink(cv$progress)
    removeModal()
    if (!is.null(d$error)) return(message_dialog(cv$title, d$error))
    if (cv$kind == "import") open_db(d$result$store)
    ck <- d$result$check
    showModal(modalDialog(title = if (cv$kind == "import") "Conversion check" else "Export check", size = "l",
      tags$table(class = "gpq-check",
                 tags$thead(tags$tr(lapply(names(ck), tags$th))),
                 tags$tbody(lapply(seq_len(nrow(ck)), function(i) tags$tr(lapply(unname(unlist(ck[i, ])), tags$td))))),
      tags$p("Byte-for-byte check passed: every scenario has the same SHA-256 in the BaseX database and the Parquet store."),
      if (cv$kind == "import") tags$p("Import complete, you may delete the BASEX to save disk space."),
      footer = modalButton("OK"), easyClose = TRUE))
  }

  # ---- Manage DB (DbViewer.manageDB): Remove and Rename; Add and Export are greyed (File menu import/export) ------
  manage_dialog <- function() {
    sc <- G(".gui_scenario_items")(st$db)
    showModal(modalDialog(title = "Manage Database", size = "m",
      tags$select(id = "gpq-mscn", class = "gpq-dlglist", multiple = NA,
                  lapply(seq_along(sc$value), function(i) tags$option(value = sc$value[i], sc$label[i]))),
      div(class = "gpq-buttons",
          tags$button(class = "gpq-btn", disabled = NA, "Add"),
          tags$button(id = "gpq-mremove", class = "gpq-btn gpq-needsel", disabled = NA, "Remove"),
          tags$button(id = "gpq-mrename", class = "gpq-btn gpq-needsel", disabled = NA, "Rename"),
          tags$button(class = "gpq-btn", disabled = NA, "Export"),
          div(class = "gpq-glue"),
          tags$button(class = "gpq-btn", `data-dismiss` = "modal", "Done")),
      footer = NULL, easyClose = FALSE))
  }
  busy <- function() length(G(".gui_pool_running")(pool)) > 0L
  observeEvent(input$gpq_manage, {
    m <- input$gpq_manage
    items <- as.character(unlist(m$items))
    if (!length(items)) return()
    if (busy()) return(message_dialog("Manage Database", "The store is in use: a query, batch or conversion is running in this window."))
    st$manage <- items
    sc <- st$db$scenarios[as.integer(items)]
    keep <- !duplicated(paste(sc$name, sc$date))
    sc <- sc[keep]
    if (m$action == "remove") {
      showModal(modalDialog(title = "Remove Runs",
        tags$p("Move these runs to the Recycle Bin?"),
        tags$ul(lapply(paste(sc$name, sc$date), tags$li)),
        tags$p("You can restore them from the Recycle Bin."),
        footer = tagList(actionButton("remove_ok", "Remove", class = "btn-sm btn-danger"), modalButton("Cancel"))))
    } else {
      showModal(modalDialog(title = "Rename Scenarios",
        lapply(seq_len(nrow(sc)), function(k) div(class = "gpq-field",
          tags$label(HTML(sprintf("Rename <b>%s</b> on <b>%s</b> to:", htmltools::htmlEscape(sc$name[k]),
                                  htmltools::htmlEscape(sc$date[k])))),
          textInput(paste0("rn_", k), NULL, sc$name[k], width = "100%"))),
        footer = tagList(actionButton("rename_ok", "  OK  ", class = "btn-sm btn-primary"), modalButton("Cancel"))))
    }
  })
  start_manage <- function(kind, title, fun, args) {
    if (busy()) return(message_dialog(title, "The store is in use: a query, batch or conversion is running in this window."))
    G(".gui_pool_restart")(pool)                              # the workers let go of the store's files
    st$k <- st$k + 1L
    st$mjob <- list(id = paste0(kind, st$k), title = title)
    G(".gui_pool_submit")(pool, st$mjob$id, fun, args)
    showModal(modalDialog(title = title, div(class = "gpq-spinner gpq-big"), footer = NULL))
  }
  observeEvent(input$remove_ok, {
    start_manage("remove", "Remove Runs", ".gui_run_remove",
                 list(store = st$db$path, scenarios = G(".gui_run_ids")(st$db, st$manage)))
  })
  observeEvent(input$rename_ok, {
    ids <- G(".gui_run_ids")(st$db, st$manage)
    new <- vapply(seq_along(ids), function(k) input[[paste0("rn_", k)]] %||% "", "")
    start_manage("rename", "Rename Scenarios", ".gui_run_rename",
                 list(store = st$db$path, scenarios = ids, new_names = new))
  })
  finish_manage <- function(d) {
    mj <- st$mjob
    if (is.null(mj) || !identical(d$id, mj$id)) return()
    st$mjob <- NULL
    removeModal()
    path <- if (is.null(d$error)) d$result$store else st$db$path
    if (is.null(path)) {                                     # the whole store went to the Recycle Bin
      st$db <- NULL
      send("gpq_lists", list(scn = list(value = character(), label = character()),
                             reg = list(value = character(), label = character())))
      send("gpq_title", list(text = app_title))
    } else {
      open_db(path)
    }
    if (!is.null(d$error)) return(message_dialog(mj$title, d$error))
    if (!is.null(st$db)) manage_dialog()
  }

  # ---- Compare with MI CSV ---------------------------------------------------------------------------------------
  compare_dialog <- function() {
    field <- function(id, label) div(class = "gpq-field", tags$label(label),
      div(class = "gpq-pathrow", textInput(id, NULL, "", width = "100%"),
          if (.Platform$OS.type == "windows") actionButton(paste0(id, "_choose"), "Choose...", class = "btn-sm")))
    showModal(modalDialog(title = "Compare with MI CSV", size = "l",
      field("cmp_csv", "ModelInterface CSV"),
      field("cmp_batch", "ModelInterface batch command file"),
      field("cmp_props", "model_interface.properties"),
      footer = tagList(actionButton("cmp_ok", "Ok", class = "btn-sm btn-primary"), modalButton("Cancel"))))
  }
  for (id in c("cmp_csv", "cmp_batch", "cmp_props")) local({
    id <- id
    observeEvent(input[[paste0(id, "_choose")]], {
      start <- input[[id]] %||% ""
      start <- if (nzchar(start)) dirname(start) else last_dir()
      p <- utils::choose.files(default = file.path(normalizePath(start, mustWork = FALSE), "*"), caption = "Select", multi = FALSE)
      if (length(p) && !is.na(p[1])) updateTextInput(session, id, value = gsub("\\\\", "/", p[1]))
    })
  })
  observeEvent(input$cmp_csv, {
    p <- input$cmp_csv
    if (!nzchar(p) || !file.exists(p)) return()
    b <- G(".write_mi_find_batch")(p)
    if (!is.null(b) && !nzchar(input$cmp_batch %||% "")) updateTextInput(session, "cmp_batch", value = b)
    pr <- file.path(dirname(p), "model_interface.properties")
    if (file.exists(pr) && !nzchar(input$cmp_props %||% "")) updateTextInput(session, "cmp_props", value = pr)
  })
  observeEvent(input$cmp_ok, {
    csv <- input$cmp_csv; bf <- input$cmp_batch; pr <- input$cmp_props
    if (!file.exists(csv)) return(message_dialog("Compare with MI CSV", paste0("Not found: ", csv)))
    if (!file.exists(bf)) return(message_dialog("Compare with MI CSV", paste0("Not found: ", bf)))
    props <- if (nzchar(pr)) { if (!file.exists(pr)) return(message_dialog("Compare with MI CSV", paste0("Not found: ", pr))); pr }
    removeModal()
    id <- new_tab("Compare with MI CSV", sprintf("%s<br>%s", csv, bf), TRUE)
    st$tabs[[id]]$kind <- "compare"
    G(".gui_pool_submit")(pool, id, ".gui_run_compare", list(store = st$db$path, mi_csv = csv, batch_file = bf,
                                                              properties = props))
  })

  # ---- start -----------------------------------------------------------------------------------------------------
  send("gpq_splits", settings[c("scenarioRegionSplit", "queriesSplit", "tableCreatorSplit")])
  if (!is.null(args$catalog)) {
    st$cat <- args$catalog
    st$stamp <- file_stamp(attr(st$cat, "file"))
    st$tree <- G(".gui_tree")(st$cat)
    send_tree()
  }
  if (!is.null(args$db)) open_db(args$db) else if (!is.null(st$cat)) NULL else send("gpq_title", list(text = app_title))
}

shinyApp(ui, server)
