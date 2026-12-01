// GCAM Parquet Interface: page behaviour (menus, lists, query tree, result tabs, grid, clipboard, tab drag, splitters).
// The server (inst/app/app.R, R/gui.R) owns the data; this file only shows it and reports what the user does.
(function () {
  "use strict";
  var ROW = 16, BLOCK = 200;
  var tabs = {}, tabOrder = [], active = null, tree = null, treeSel = [], treeAnchor = null;

  function send(name, value) { Shiny.setInputValue(name, value, { priority: "event" }); }
  // R sends a length-1 vector as a scalar
  function arr(x) { return Array.isArray(x) ? x : (x === null || x === undefined ? [] : [x]); }
  function el(tag, cls, text) {
    var e = document.createElement(tag);
    if (cls) e.className = cls;
    if (text !== undefined && text !== null) e.textContent = text;
    return e;
  }
  function $(id) { return document.getElementById(id); }

  // ---- tooltip (HTML, like Swing's <html> tooltips) ----------------------------------------------------------------
  var tipTimer = null;
  function tipShow(html, x, y) {
    var t = $("gpq-tip");
    t.innerHTML = html;
    t.style.display = "block";
    var w = t.offsetWidth, h = t.offsetHeight;
    t.style.left = Math.min(x + 12, window.innerWidth - w - 4) + "px";
    t.style.top = Math.min(y + 16, window.innerHeight - h - 4) + "px";
  }
  function tipHide() { clearTimeout(tipTimer); $("gpq-tip").style.display = "none"; }
  function tipOn(node, html) {
    node.addEventListener("mouseenter", function (e) {
      clearTimeout(tipTimer);
      var x = e.clientX, y = e.clientY;
      tipTimer = setTimeout(function () { if (html()) tipShow(html(), x, y); }, 700);
    });
    node.addEventListener("mouseleave", tipHide);
    node.addEventListener("mousedown", tipHide);
  }

  // ---- menus -------------------------------------------------------------------------------------------------------
  function menus() {
    var bar = $("gpq-menubar");
    bar.addEventListener("click", function (e) {
      var label = e.target.closest(".gpq-mlabel");
      if (label) {
        var m = label.parentNode, open = m.classList.contains("gpq-open");
        closeMenus();
        if (!open) m.classList.add("gpq-open");
        e.stopPropagation();
        return;
      }
      var item = e.target.closest(".gpq-item");
      if (!item || item.classList.contains("gpq-disabled") || item.classList.contains("gpq-sub")) return;
      closeMenus();
      var cmd = item.getAttribute("data-cmd");
      if (cmd === "copy") copySelection(active);
      else if (cmd) send("gpq_menu", { cmd: cmd, n: Date.now() });
    });
    bar.addEventListener("mouseover", function (e) {
      var label = e.target.closest(".gpq-mlabel");
      if (label && bar.querySelector(".gpq-open") && !label.parentNode.classList.contains("gpq-open")) {
        closeMenus();
        label.parentNode.classList.add("gpq-open");
      }
    });
    document.addEventListener("click", closeMenus);
  }
  function closeMenus() {
    var open = document.querySelectorAll(".gpq-menu.gpq-open");
    for (var i = 0; i < open.length; i++) open[i].classList.remove("gpq-open");
  }

  // ---- scenario and region lists (native multi-select, like JList) -------------------------------------------------
  function fillList(id, input, items) {
    var s = $(id);
    s.innerHTML = "";
    var sel = {};
    arr(items.selected).forEach(function (v) { sel[v] = true; });
    var vals = arr(items.value), labs = arr(items.label);
    vals.forEach(function (v, i) {
      var o = el("option", null, labs[i]);
      o.value = v;
      if (sel[v]) o.selected = true;
      s.appendChild(o);
    });
    var last = s.querySelector("option:checked");
    if (last && id === "gpq-scn") { var opts = s.querySelectorAll("option:checked"); opts[opts.length - 1].scrollIntoView({ block: "nearest" }); }
    reportList(s, input);
  }
  function reportList(s, input) {
    var v = [];
    for (var i = 0; i < s.options.length; i++) if (s.options[i].selected) v.push(s.options[i].value);
    send(input, v);
  }

  // ---- query tree (QueryTreeModel; ids are catalogue positions) ----------------------------------------------------
  // m: {tree, select}; the selection is kept across a reload of the query file (ids from the server)
  function renderTree(m) {
    var t = m.tree || m, select = arr(m.select), top = $("gpq-tree").scrollTop;
    tree = t;
    var box = $("gpq-tree");
    box.innerHTML = "";
    var ul = el("ul", "gpq-tree-root");
    ul.appendChild(treeNode(t, true));
    box.appendChild(ul);
    if (select.length) {
      setTreeSel(select, select[0]);
      box.scrollTop = top;
      var first = box.querySelector('.gpq-node[data-id="' + select[select.length - 1] + '"]');
      if (first) first.scrollIntoView({ block: "nearest" });
    } else {
      setTreeSel(["root"], "root");
    }
  }
  function treeNode(n, isRoot) {
    var li = el("li");
    var row = el("div", "gpq-node");
    row.setAttribute("data-id", n.id);
    var kids = arr(n.children);
    var tw = el("span", "gpq-twisty" + (kids.length ? " gpq-expanded" : " gpq-leaf"));
    row.appendChild(tw);
    row.appendChild(el("span", "gpq-icon gpq-icon-" + n.type));
    row.appendChild(el("span", "gpq-ntext", n.text));
    li.appendChild(row);
    if (n.tooltip) tipOn(row, function () { return n.tooltip; });
    if (kids.length) {
      var ul = el("ul");
      kids.forEach(function (k) { ul.appendChild(treeNode(k, false)); });
      li.appendChild(ul);
      tw.addEventListener("click", function (e) {
        e.stopPropagation();
        tw.classList.toggle("gpq-expanded");
        ul.style.display = tw.classList.contains("gpq-expanded") ? "" : "none";
      });
    }
    row.addEventListener("mousedown", function (e) {
      if (e.button !== 0) return;
      var id = n.id;
      if (e.shiftKey && treeAnchor) {
        var vis = visibleNodes(), a = vis.indexOf(treeAnchor), b = vis.indexOf(id);
        if (a < 0) a = b;
        var lo = Math.min(a, b), hi = Math.max(a, b);
        setTreeSel(vis.slice(lo, hi + 1), treeAnchor);
      } else if (e.ctrlKey || e.metaKey) {
        var s = treeSel.slice(), i = s.indexOf(id);
        if (i >= 0) s.splice(i, 1); else s.push(id);
        setTreeSel(s, id);
      } else {
        setTreeSel([id], id);
      }
      $("gpq-tree").focus();
      e.preventDefault();
    });
    return li;
  }
  function visibleNodes() {
    var out = [], rows = $("gpq-tree").querySelectorAll(".gpq-node");
    for (var i = 0; i < rows.length; i++) if (rows[i].offsetParent !== null) out.push(rows[i].getAttribute("data-id"));
    return out;
  }
  function setTreeSel(ids, anchor) {
    treeSel = ids;
    treeAnchor = anchor;
    var rows = $("gpq-tree").querySelectorAll(".gpq-node");
    var on = {};
    ids.forEach(function (i) { on[i] = true; });
    for (var i = 0; i < rows.length; i++) rows[i].classList.toggle("gpq-selected", !!on[rows[i].getAttribute("data-id")]);
    // report in tree (row) order
    var order = [];
    for (var j = 0; j < rows.length; j++) { var id = rows[j].getAttribute("data-id"); if (on[id]) order.push(id); }
    send("gpq_tree_sel", order);
  }

  // ---- result tabs -------------------------------------------------------------------------------------------------
  function addTab(m) {
    var head = el("div", "gpq-tab");
    head.setAttribute("draggable", "true");
    var icon = el("span", "gpq-tabicon gpq-spinner");
    head.appendChild(icon);
    head.appendChild(el("span", "gpq-tabtitle", m.title));
    var body = el("div", "gpq-tabbody");
    body.appendChild(el("div", "gpq-wait", "Waiting for results. Close to terminate"));
    $("gpq-tabstrip").appendChild(head);
    $("gpq-tabbodies").appendChild(body);
    var t = { id: m.id, head: head, body: body, icon: icon, grid: null, drag: null, title: m.title };
    tabs[m.id] = t;
    tabOrder.push(m.id);
    head.addEventListener("mousedown", function (e) { if (!e.target.closest(".gpq-tabicon")) selectTab(m.id); });
    icon.addEventListener("click", function (e) { e.stopPropagation(); closeTab(m.id); });
    if (m.tooltip) tipOn(head, function () { return m.tooltip; });
    head.addEventListener("dragstart", function (e) {
      tipHide();
      if (active !== m.id || !t.drag) { e.preventDefault(); return; }
      e.dataTransfer.effectAllowed = "copy";
      e.dataTransfer.setData("text/plain", t.drag);
    });
    if (m.focus || !active) selectTab(m.id); else body.style.display = "none";
  }
  function selectTab(id) {
    if (!tabs[id]) return;
    active = id;
    tabOrder.forEach(function (k) {
      tabs[k].head.classList.toggle("gpq-active", k === id);
      tabs[k].body.style.display = k === id ? "" : "none";
    });
    drawTab(id);
    send("gpq_tab_selected", { id: id, n: Date.now() });
  }
  function closeTab(id) {
    var t = tabs[id];
    if (!t) return;
    t.head.remove();
    t.body.remove();
    arr(t.grids).forEach(function (gid) { delete grids[gid]; });
    delete tabs[id];
    var i = tabOrder.indexOf(id);
    tabOrder.splice(i, 1);
    send("gpq_tab_close", { id: id, n: Date.now() });
    if (active === id) {
      active = null;
      if (tabOrder.length) selectTab(tabOrder[Math.min(i, tabOrder.length - 1)]);
    }
  }
  function tabDone(t) {
    t.icon.classList.remove("gpq-spinner");
    t.icon.classList.add("gpq-close");
  }
  function tabError(m) {
    var t = tabs[m.id];
    if (!t) return;
    tabDone(t);
    t.body.innerHTML = "";
    t.body.appendChild(el("pre", "gpq-error", m.text));
  }

  // ---- grid (JTable over the engine's MI table; rows come from the server in blocks) -------------------------------
  // grids by id: a tab's id for its one grid, "<tab>.<k>" for the sub-tables of a multi-table result
  var grids = {}, lastGrid = null;
  function tabOfGrid(gid) { return String(gid).split(".")[0]; }
  function drawTab(id) { if (tabs[id]) arr(tabs[id].grids).forEach(function (gid) { if (grids[gid]) gridDraw(grids[gid]); }); }
  function tabGrid(m) {
    var t = tabs[m.id];
    if (!t) return;
    tabDone(t);
    t.body.innerHTML = "";
    if (m.summary) t.body.appendChild(el("div", "gpq-summary", m.summary));
    var g = makeGrid(t.body, m, null);
    t.grids = [g.id];
    if (active === m.id) gridDraw(g);
  }
  // ModelInterface's multi-table result: its title line, then each sub-table's label line and grid
  function tabGrids(m) {
    var t = tabs[m.id];
    if (!t) return;
    tabDone(t);
    t.body.innerHTML = "";
    t.body.classList.add("gpq-multi");
    t.body.appendChild(el("div", "gpq-summary", m.head));
    t.grids = [];
    arr(m.grids).forEach(function (s) {
      t.body.appendChild(el("div", "gpq-sublabel", s.label));
      var g = makeGrid(t.body, s, Math.min(Math.max(s.n, 1), 12) * ROW + 20);
      t.grids.push(g.id);
    });
    if (active === m.id) drawTab(m.id);
  }
  function makeGrid(parent, m, height) {
    var g = {
      id: m.id, header: arr(m.header), dbl: arr(m.double), width: arr(m.width), n: m.n, ver: m.ver,
      blocks: {}, pending: {}, sort: [], rows: [], cols: [], anchor: null, dragging: false
    };
    grids[g.id] = g;
    g.total = g.width.reduce(function (a, b) { return a + b; }, 0);
    var box = el("div", "gpq-grid");
    box.tabIndex = 0;
    var head = el("div", "gpq-ghead");
    head.style.width = g.total + "px";
    g.header.forEach(function (h, j) {
      var c = el("div", "gpq-hcell", h);
      c.style.width = g.width[j] + "px";
      c.addEventListener("click", function (e) {
        send("gpq_sort", { id: g.id, col: j + 1, shift: e.shiftKey, ctrl: e.ctrlKey || e.metaKey, n: Date.now() });
      });
      head.appendChild(c);
    });
    var canvas = el("div", "gpq-gbody");
    canvas.style.width = g.total + "px";
    canvas.style.height = Math.max(1, g.n) * ROW + "px";
    box.appendChild(head);
    box.appendChild(canvas);
    if (height) { box.style.flex = "0 0 auto"; box.style.height = height + "px"; }
    parent.appendChild(box);
    g.box = box; g.headEl = head; g.canvas = canvas;
    box.addEventListener("focus", function () { lastGrid = g.id; });
    box.addEventListener("scroll", function () { gridDraw(g); });
    box.addEventListener("mousedown", function (e) { gridMouse(g, e, "down"); });
    box.addEventListener("mousemove", function (e) { if (g.dragging) gridMouse(g, e, "move"); });
    document.addEventListener("mouseup", function () { g.dragging = false; });
    box.addEventListener("keydown", function (e) {
      if ((e.ctrlKey || e.metaKey) && (e.key === "c" || e.key === "C")) { copySelection(g.id); e.preventDefault(); }
      if ((e.ctrlKey || e.metaKey) && (e.key === "a" || e.key === "A")) {
        g.rows = g.n ? [[0, g.n - 1]] : []; g.cols = [[0, g.header.length - 1]]; gridDraw(g); e.preventDefault();
      }
    });
    return g;
  }
  function cellAt(g, e) {
    var r = g.canvas.getBoundingClientRect();
    var y = e.clientY - r.top, x = e.clientX - r.left;
    if (y < 0) return null;
    var row = Math.floor(y / ROW);
    if (row < 0 || row >= g.n) return null;
    var acc = 0, col = -1;
    for (var j = 0; j < g.width.length; j++) { acc += g.width[j]; if (x < acc) { col = j; break; } }
    if (col < 0) return null;
    return { r: row, c: col };
  }
  function range(a, b) { return [[Math.min(a, b), Math.max(a, b)]]; }
  function inRanges(rs, v) { for (var i = 0; i < rs.length; i++) if (v >= rs[i][0] && v <= rs[i][1]) return true; return false; }
  function toggleIn(rs, v) {
    // add v to the ranges, or remove it (JTable changeSelection with toggle)
    var set = [];
    rs.forEach(function (p) { for (var k = p[0]; k <= p[1]; k++) set.push(k); });
    var i = set.indexOf(v);
    if (i >= 0) set.splice(i, 1); else set.push(v);
    set.sort(function (a, b) { return a - b; });
    var out = [];
    set.forEach(function (k) {
      if (out.length && out[out.length - 1][1] === k - 1) out[out.length - 1][1] = k; else out.push([k, k]);
    });
    return out;
  }
  function gridMouse(g, e, kind) {
    var c = cellAt(g, e);
    if (!c) return;
    if (kind === "down") {
      if (e.button !== 0) return;
      g.box.focus();
      if (e.shiftKey && g.anchor) {
        g.rows = range(g.anchor.r, c.r); g.cols = range(g.anchor.c, c.c);
      } else if (e.ctrlKey || e.metaKey) {
        var both = inRanges(g.rows, c.r) && inRanges(g.cols, c.c);
        g.rows = both ? toggleIn(g.rows, c.r) : (inRanges(g.rows, c.r) ? g.rows : toggleIn(g.rows, c.r));
        g.cols = both ? toggleIn(g.cols, c.c) : (inRanges(g.cols, c.c) ? g.cols : toggleIn(g.cols, c.c));
        g.anchor = c;
      } else {
        g.rows = range(c.r, c.r); g.cols = range(c.c, c.c); g.anchor = c; g.dragging = true;
      }
      e.preventDefault();
    } else if (g.anchor) {
      g.rows = range(g.anchor.r, c.r); g.cols = range(g.anchor.c, c.c);
    }
    gridDraw(g);
  }
  function gridDraw(g) {
    if (!g || !g.box || g.box.offsetParent === null) return;
    var top = g.box.scrollTop, h = g.box.clientHeight;
    var first = Math.max(0, Math.floor(top / ROW) - 5), last = Math.min(g.n - 1, Math.ceil((top + h) / ROW) + 5);
    // ask for missing blocks
    for (var b = Math.floor(first / BLOCK); b <= Math.floor(Math.max(last, 0) / BLOCK); b++) {
      if (g.n && !g.blocks[b] && !g.pending[b]) {
        g.pending[b] = true;
        send("gpq_rows", { id: g.id, from: b * BLOCK + 1, to: Math.min(g.n, (b + 1) * BLOCK), n: Date.now() + Math.random() });
      }
    }
    var frag = document.createDocumentFragment();
    for (var i = first; i <= last; i++) {
      var blk = g.blocks[Math.floor(i / BLOCK)];
      var cells = blk ? blk[i % BLOCK] : null;
      var row = el("div", "gpq-row");
      row.style.top = i * ROW + "px";
      var selRow = inRanges(g.rows, i);
      for (var j = 0; j < g.header.length; j++) {
        var c = el("div", "gpq-cell" + (g.dbl[j] ? " gpq-num" : ""), cells ? cells[j] : "");
        c.style.width = g.width[j] + "px";
        if (selRow && inRanges(g.cols, j)) c.classList.add("gpq-csel");
        row.appendChild(c);
      }
      frag.appendChild(row);
    }
    g.canvas.innerHTML = "";
    g.canvas.appendChild(frag);
  }
  function gridRows(m) {
    var g = grids[m.id];
    if (!g || m.ver !== g.ver) return;
    var b = Math.floor((m.from - 1) / BLOCK);
    g.blocks[b] = arr(m.cells).map(arr);
    delete g.pending[b];
    if (active === tabOfGrid(m.id)) gridDraw(g);
  }
  function gridSorted(m) {
    var g = grids[m.id];
    if (!g) return;
    g.ver = m.ver; g.blocks = {}; g.pending = {}; g.sort = arr(m.sort).map(arr);
    var cells = g.headEl.children;
    for (var j = 0; j < cells.length; j++) { cells[j].classList.remove("gpq-asc", "gpq-desc"); cells[j].removeAttribute("data-rank"); }
    g.sort.forEach(function (d, k) {
      var c = cells[d[0] - 1];
      if (!c) return;
      c.classList.add(d[1] > 0 ? "gpq-asc" : "gpq-desc");
      if (g.sort.length > 1) c.setAttribute("data-rank", k + 1);
    });
    gridDraw(g);
  }

  // ---- clipboard (Ctrl+C, Edit > Copy) and the tab drag text -------------------------------------------------------
  // `id`: a grid id, or a tab id (Edit > Copy: the grid last focused in that tab, else its first grid)
  function copySelection(id) {
    if (tabs[id]) id = (lastGrid && tabOfGrid(lastGrid) === id && grids[lastGrid]) ? lastGrid : arr(tabs[id].grids)[0];
    var g = grids[id];
    if (!g) return;
    if (!g.rows.length || !g.cols.length) return;
    var plus1 = function (rs) { return rs.map(function (p) { return [p[0] + 1, p[1] + 1]; }); };
    send("gpq_copy", { id: id, rows: plus1(g.rows), cols: plus1(g.cols), n: Date.now() });
  }
  function writeClipboard(text) {
    function fallback() {
      var ta = el("textarea");
      ta.value = text;
      ta.style.position = "fixed"; ta.style.left = "-9999px";
      document.body.appendChild(ta);
      ta.select();
      try { document.execCommand("copy"); } catch (e) { /* nothing more to try */ }
      ta.remove();
    }
    if (navigator.clipboard && navigator.clipboard.writeText) navigator.clipboard.writeText(text).catch(fallback);
    else fallback();
  }

  // ---- splitters (divider positions are saved with ModelInterface's keys) ------------------------------------------
  function splitters() {
    var parts = document.querySelectorAll(".gpq-vsplit, .gpq-hsplit");
    for (var i = 0; i < parts.length; i++) (function (s) {
      s.addEventListener("mousedown", function (e) {
        var vertical = s.classList.contains("gpq-vsplit");
        var prev = s.previousElementSibling;
        var start = vertical ? e.clientX : e.clientY;
        var size0 = vertical ? prev.getBoundingClientRect().width : prev.getBoundingClientRect().height;
        function move(ev) {
          var d = (vertical ? ev.clientX : ev.clientY) - start;
          setSplit(s, Math.max(60, size0 + d));
        }
        function up() {
          document.removeEventListener("mousemove", move);
          document.removeEventListener("mouseup", up);
          var px = vertical ? prev.getBoundingClientRect().width : prev.getBoundingClientRect().height;
          send("gpq_split", { name: s.getAttribute("data-split"), px: px, n: Date.now() });
          if (active) drawTab(active);
        }
        document.addEventListener("mousemove", move);
        document.addEventListener("mouseup", up);
        e.preventDefault();
      });
    })(parts[i]);
  }
  function setSplit(s, px) {
    var prev = s.previousElementSibling;
    if (s.classList.contains("gpq-vsplit")) { prev.style.flex = "0 0 " + px + "px"; }
    else { prev.style.height = px + "px"; }
  }

  // ---- wiring ------------------------------------------------------------------------------------------------------
  document.addEventListener("DOMContentLoaded", function () {
    menus();
    splitters();
    $("gpq-scn").addEventListener("change", function () { reportList(this, "gpq_scn"); });
    $("gpq-reg").addEventListener("change", function () { reportList(this, "gpq_reg"); });
    $("gpq-run").addEventListener("click", function () { send("gpq_run", Date.now()); });
    $("gpq-edit").addEventListener("click", function () { send("gpq_edit", Date.now()); });
    // Ctrl+V in the query tree: query XML from the clipboard
    $("gpq-tree").addEventListener("paste", function (e) {
      var text = (e.clipboardData || window.clipboardData).getData("text");
      if (text) send("gpq_paste", { text: text, n: Date.now() });
      e.preventDefault();
    });
    $("gpq-tree").addEventListener("keydown", function (e) {
      if ((e.ctrlKey || e.metaKey) && (e.key === "a" || e.key === "A")) { setTreeSel(visibleNodes(), treeAnchor); e.preventDefault(); }
    });
    window.addEventListener("resize", function () { if (active) drawTab(active); });
    // the batch scenario dialog: Ok only with a selection (DbViewer.batchQuery)
    document.addEventListener("change", function (e) {
      if (e.target && e.target.id === "gpq-bscn") $("gpq-bok").disabled = e.target.selectedOptions.length === 0;
      // Manage Database: Remove and Rename need a selected run (DbViewer.manageDB)
      if (e.target && e.target.id === "gpq-mscn") {
        var none = e.target.selectedOptions.length === 0, b = document.querySelectorAll(".gpq-needsel");
        for (var i = 0; i < b.length; i++) b[i].disabled = none;
      }
    });
    document.addEventListener("click", function (e) {
      var id = e.target && e.target.id;
      if (id !== "gpq-mremove" && id !== "gpq-mrename") return;
      var s = $("gpq-mscn"), v = [];
      for (var i = 0; i < s.options.length; i++) if (s.options[i].selected) v.push(s.options[i].value);
      send("gpq_manage", { action: id === "gpq-mremove" ? "remove" : "rename", items: v, n: Date.now() });
    });
    document.addEventListener("click", function (e) {
      if (e.target && e.target.id === "gpq-bok") {
        var s = $("gpq-bscn"), v = [];
        for (var i = 0; i < s.options.length; i++) if (s.options[i].selected) v.push(s.options[i].value);
        send("gpq_bok", { docs: v, n: Date.now() });
      }
    });
    Shiny.addCustomMessageHandler("gpq_lists", function (m) { fillList("gpq-scn", "gpq_scn", m.scn); fillList("gpq-reg", "gpq_reg", m.reg); });
    Shiny.addCustomMessageHandler("gpq_tree", renderTree);
    Shiny.addCustomMessageHandler("gpq_run_enabled", function (m) { $("gpq-run").disabled = !m.on; $("gpq-edit").disabled = !m.edit; });
    Shiny.addCustomMessageHandler("gpq_save_enabled", function (m) {
      ["gpq-msave", "gpq-msaveas"].forEach(function (id) { $(id).classList.toggle("gpq-disabled", !m.on); });
    });
    Shiny.addCustomMessageHandler("gpq_title", function (m) { document.title = m.text; });
    Shiny.addCustomMessageHandler("gpq_tab_add", addTab);
    Shiny.addCustomMessageHandler("gpq_tab_error", tabError);
    Shiny.addCustomMessageHandler("gpq_tab_grid", tabGrid);
    Shiny.addCustomMessageHandler("gpq_tab_grids", tabGrids);
    Shiny.addCustomMessageHandler("gpq_rows", gridRows);
    Shiny.addCustomMessageHandler("gpq_sorted", gridSorted);
    Shiny.addCustomMessageHandler("gpq_clip", function (m) { writeClipboard(m.text); });
    Shiny.addCustomMessageHandler("gpq_drag", function (m) { if (tabs[m.id]) tabs[m.id].drag = m.text; });
    Shiny.addCustomMessageHandler("gpq_close_window", function (m) { window.close(); });
    Shiny.addCustomMessageHandler("gpq_progress", function (m) {
      var p = $("gpq-progress"), f = $("gpq-bar-fill");
      if (p) p.textContent = m.text;
      if (f) {
        f.classList.toggle("gpq-bar-busy", m.share === null || m.share === undefined);
        if (m.share !== null && m.share !== undefined) f.style.width = Math.max(0, Math.min(100, 100 * m.share)) + "%";
      }
    });
    Shiny.addCustomMessageHandler("gpq_splits", function (m) {
      ["scenarioRegionSplit", "queriesSplit", "tableCreatorSplit"].forEach(function (k) {
        var px = parseFloat(m[k]);
        var s = document.querySelector('[data-split="' + k + '"]');
        if (s && px > 0) setSplit(s, px);
      });
    });
  });
})();
