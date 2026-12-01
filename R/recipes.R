# Recipes: R versions of calculated (XQuery run-function) queries, so that they need no BaseX.
# A recipe reproduces what BaseX 9.5 returns to ModelInterface's RunMIQuery for the query: the constructed result
# documents and their text nodes, including every intermediate value that the XQuery writes as text and reads back.
# The labelling, the CSV, readr and rgcam's post-processing are then the same as for native queries (R/rgcam.R).
#
# Recipes are found by the SHA-256 of the query XML after rgcam's two substitutions, so a
# changed definition is reported as such and never runs an old recipe.

utils::globalVariables(c("num", "renew", "kid", "oid", "iid", "iname", "sec_id", "sec_name", "other_attrs", "text",
                         "vintage", "year", "child", "ccs", "kind", "task", "osum", "coef", "p", "upos", "ord",
                         "cname", "src", "v", "pchain", "i", "j", "share", "stay", "nown"))

# ---- Registry -----------------------------------------------------------------------------------------------------

# One entry per recipe. `sha256`: the accepted normalised query texts (gcamreport v7.1 to v9.1, Europe 7.2 and 8.7,
# ScenarioMIP-CMIP7 where identical; GCAM 9's catalogue for the land query). `positions`: catalogue
# positions of the same text in GCAM 9's Main_queries.xml. `max_rel_diff`: the largest relative
# difference found against rgcam 1.2.0 on a BaseX copy of a 33.2 M-row test run (all regions, 1 scenario; every cell
# identical). `tolerance`: the relative difference the tests accept.
.recipes_registry <- function() {
  list(
    primary_energy_ccs = list(
      id = "primary_energy_ccs", version = 1L,
      title = "primary energy consumption with CCS by region (direct equivalent)",
      sha256 = c("3a405c7cea79aaccddedf72d2e90f5daad8e64e46041d169864790c412ded9b8"),
      positions = integer(), fun = function(...) .recipes_pe_ccs(...),
      tolerance = 1e-9, max_rel_diff = 0),
    land_allocation_crop_water = list(
      id = "land_allocation_crop_water", version = 1L,
      title = "land allocation by crop and water source",
      sha256 = c("8d0da6be83bea7bc565c6331305d19b9b3804be5cd4902cbf33decee06f9123c"),
      positions = c(190L, 192L), fun = function(...) .recipes_land(...),
      tolerance = 1e-9, max_rel_diff = 0),
    co2_sector_nobio_exres = list(
      id = "co2_sector_nobio_exres", version = 1L,
      title = "CO2 emissions by sector (no bio) (excluding resource production)",
      sha256 = c("c09338f9461964561aa087d8f8dd4ea780cca7130af7c6d940a1c67f37798f8e"),
      positions = integer(), fun = function(...) .recipes_co2(...),
      tolerance = 1e-9, max_rel_diff = 0)
  )
}

#' List the registered recipes
#'
#' Recipes are R versions of calculated ModelInterface queries (XQuery run functions), which the engine does not
#' evaluate. A recipe runs only for the exact query text it was written for: it is found by the SHA-256 of the query
#' XML after rgcam's whitespace substitutions, so a changed definition is refused rather than computed by an old
#' recipe.
#'
#' @return A data.table with one row per recipe: `id`, `version`, `provenance` (the value results carry), `title`,
#'   `sha256` (accepted query hashes, comma-separated), `tolerance` and `max_rel_diff` (the largest relative
#'   difference found against rgcam 1.2.0 on a BaseX database).
#' @export
gpq_recipes <- function() {
  reg <- .recipes_registry()
  data.table(id = names(reg),
             version = vapply(reg, `[[`, integer(1), "version"),
             provenance = vapply(reg, .recipes_provenance, ""),
             title = vapply(reg, `[[`, "", "title"),
             sha256 = vapply(reg, function(r) paste(r$sha256, collapse = ","), ""),
             tolerance = vapply(reg, `[[`, numeric(1), "tolerance"),
             max_rel_diff = vapply(reg, `[[`, numeric(1), "max_rel_diff"))
}

.recipes_provenance <- function(r) paste0("recipe:", r$id, "@", r$version)

# rgcam's two substitutions (runQuery.localDBConn), then SHA-256.
.recipes_hash <- function(xml) {
  if (!requireNamespace("digest", quietly = TRUE)) stop("Recipes need the digest package.")
  q <- gsub("\\s+", " ", gsub("\n", "", xml))
  digest::digest(q, algo = "sha256", serialize = FALSE)
}

# The recipe for a query text, or NULL.
.recipes_find <- function(xml) {
  h <- .recipes_hash(xml)
  for (r in .recipes_registry()) if (h %in% r$sha256) return(r)
  NULL
}

# ---- Numbers as BaseX 9.5 writes and reads them -------------------------------------------------------------------

# xs:double -> string (BaseX Token.token(double)): NaN, INF, -INF, 0, -0; an integral value below 1e6 without a
# fraction; [1e-6, 1e6) in plain notation with at most 17 fraction digits (java.text.DecimalFormat, HALF_EVEN, on
# the shortest digits); otherwise d.dddE<n>. Probed with BaseX-9.5.0.jar (rgcam's bundled copy).
.recipes_text <- function(x) {
  n <- length(x)
  out <- character(n)
  if (!n) return(out)
  nan <- is.nan(x); inf <- is.infinite(x)
  out[nan] <- "NaN"
  out[inf] <- ifelse(x[inf] > 0, "INF", "-INF")
  ok <- which(!nan & !inf)
  zero <- ok[x[ok] == 0]
  out[zero] <- ifelse(1 / x[zero] < 0, "-0", "0")
  ok <- ok[x[ok] != 0]
  int <- abs(x[ok]) < 1e6 & x[ok] == trunc(x[ok])
  out[ok[int]] <- sprintf("%.0f", x[ok[int]])
  ok <- ok[!int]
  if (!length(ok)) return(out)
  xv <- x[ok]
  d <- .recipes_digits(xv)
  D <- d$D; P <- d$P
  ax <- abs(xv)
  res <- character(length(ok))
  sc <- which(!(ax >= 1e-6 & ax < 1e6))
  if (length(sc)) {
    Ds <- D[sc]; nd <- nchar(Ds)
    res[sc] <- paste0(substr(Ds, 1L, 1L), ".", ifelse(nd > 1L, substr(Ds, 2L, nd), "0"), "E", P[sc] - 1L)
  }
  fx <- which(ax >= 1e-6 & ax < 1e6)
  if (length(fx)) {
    Df <- D[fx]; Pf <- P[fx]
    cut <- which(nchar(Df) - Pf > 17L)
    if (length(cut)) {
      r <- .recipes_round(Df[cut], Pf[cut] + 17L, xv[fx][cut])
      Df[cut] <- r$D; Pf[cut] <- Pf[cut] + r$carry
    }
    nd <- nchar(Df)
    z <- function(m) strrep("0", pmax(m, 0L))
    res[fx] <- ifelse(Pf <= 0L, paste0("0.", z(-Pf), Df),
                      ifelse(Pf >= nd, paste0(Df, z(Pf - nd), ".0"),
                             paste0(substr(Df, 1L, Pf), ".", substr(Df, Pf + 1L, nd))))
  }
  out[ok] <- paste0(ifelse(xv < 0, "-", ""), res)
  out
}

# Shortest round-trip digits (arrow's float64 -> utf8 cast): x = 0.D * 10^P, D without leading or trailing zeros.
.recipes_digits <- function(x) {
  s <- arrow::Array$create(abs(x))$cast(arrow::utf8())$as_vector()
  has_e <- grepl("e", s, fixed = TRUE)
  mant <- sub("e.*$", "", s)
  ex <- integer(length(s))
  ex[has_e] <- as.integer(sub("^.*e", "", s[has_e]))
  has_p <- grepl(".", mant, fixed = TRUE)
  ip <- sub("[.].*$", "", mant)
  fp <- character(length(s))
  fp[has_p] <- sub("^[^.]*[.]", "", mant[has_p])
  all <- paste0(ip, fp)
  lead <- nchar(all) - nchar(sub("^0+", "", all))
  list(D = sub("0+$", "", sub("^0+", "", all)), P = nchar(ip) + ex - lead)
}

# Keep the first k digits of D, rounding as java.text.DigitList does for HALF_EVEN: by the next digit, and on an
# exact "5" tail by whether the digits were rounded up from the binary value (then down), truncated from it (then
# up) or are exact (then to even). Trailing zeros are removed; `carry` is 1 where 9s carried into a new digit.
.recipes_round <- function(D, k, x) {
  head <- substr(D, 1L, k)
  nxt <- as.integer(substr(D, k + 1L, k + 1L))
  rest <- substr(D, k + 2L, nchar(D))
  up <- nxt > 5L | (nxt == 5L & grepl("[1-9]", rest))
  tie <- which(nxt == 5L & rest == "")
  for (t in tie) {
    # exact decimal expansion of the binary value (40 significant digits) against the shortest digits
    e <- sprintf("%.39e", abs(x[t]))
    ed <- gsub("[.]", "", sub("e.*$", "", e))
    nd <- nchar(D[t])
    a <- substr(ed, 1L, nd); b <- substr(ed, nd + 1L, nchar(ed))
    up[t] <- if (a < D[t]) FALSE else if (a > D[t] || grepl("[1-9]", b)) TRUE else
      as.integer(substr(head[t], k[t], k[t])) %% 2L == 1L
  }
  carry <- integer(length(D))
  w <- which(up)
  if (length(w)) {
    h <- head[w]
    pos <- regexpr("[0-8]9*$", h)
    all9 <- pos < 0L
    p <- pos[!all9]; hh <- h[!all9]
    h[!all9] <- paste0(substr(hh, 1L, p - 1L), as.integer(substr(hh, p, p)) + 1L,
                       strrep("0", nchar(hh) - p))
    h[all9] <- paste0("1", strrep("0", nchar(h[all9])))
    carry[w[all9]] <- 1L
    head[w] <- h
  }
  list(D = sub("0+$", "", head), carry = carry)
}

# String -> xs:double as Java's Double.parseDouble reads BaseX's text (correctly rounded).
.recipes_num <- function(s) {
  out <- rep(NA_real_, length(s))
  sp <- s %in% c("NaN", "INF", "-INF")
  out[s == "NaN"] <- NaN; out[s == "INF"] <- Inf; out[s == "-INF"] <- -Inf
  if (any(!sp)) out[!sp] <- arrow::Array$create(s[!sp])$cast(arrow::float64())$as_vector()
  out
}

# Round trip through text: the value an XQuery reads back from `text { x }`.
.recipes_rt <- function(x) .recipes_num(.recipes_text(x))

# Left-to-right double addition (XQuery sum over a sequence); sum(()) is 0.
.recipes_sum <- function(v) {
  n <- length(v)
  if (!n) return(0)
  if (n == 1L) return(v[[1]])
  .table_ordered_sum(rep(1L, n), v)
}

# Grouped left-to-right sums; `g` integer group ids 1..G (groups without rows give 0).
.recipes_gsum <- function(g, v, G) {
  out <- numeric(G)
  if (!length(g)) return(out)
  s <- .table_ordered_sum(g, v)
  out[seq_along(s)] <- ifelse(is.na(s), 0, s)
  out
}

# Left-to-right sums of values per (column, vintage): a matrix with one row per vintage of `u` and `ncol` columns
# (cells without values are 0, as sum(()) is).
.recipes_sum_grid <- function(num, col, vintage, ncol, u) {
  r <- match(as.character(vintage), u)
  keep <- !is.na(r) & !is.na(col)
  nu <- length(u)
  matrix(.recipes_gsum((col[keep] - 1L) * nu + r[keep], num[keep], nu * ncol), nrow = nu, ncol = ncol)
}

# Coefficients `sum div total` read back from their text, per cell; with `positive_only`, only where the sum is
# above 0 (the XQuery's `where $inputSum > 0`), NA elsewhere.
.recipes_coef_grid <- function(S, total, positive_only) {
  out <- matrix(NA_real_, nrow(S), ncol(S))
  k <- if (positive_only) which(S > 0) else seq_along(S)
  if (length(k)) out[k] <- .recipes_rt(S[k] / total[(k - 1L) %% nrow(S) + 1L])
  out
}

# Number and text of stored value nodes (the text BaseX reads; the store keeps the double or the original text).
.recipes_node_num <- function(dt) {
  v <- dt$value
  miss <- is.na(v) & !is.nan(v)
  if (any(miss)) v[miss] <- .recipes_num(dt$text[miss])
  v
}

# ---- Binding: what RunFunctionQueryBinding passes to the run function ---------------------------------------------

# Scenario strings ("name date", one per chosen scenario item) and the region list ('Global' -> every region name in
# the collection, document order).
.recipes_binding <- function(db, scenarios, regions) {
  sc <- db$scenarios
  docs <- .rgcam_pick_docs(sc, scenarios)
  if (!length(docs)) .evaluate_mi_error("java.lang.Exception: Could not find scenarios to run.")
  regions <- if (is.null(regions)) character() else as.character(regions)
  regs <- if (!length(regions) || regions[1] == "Global") .evaluate_all_regions(db) else regions
  list(scen = paste(sc$name[docs], sc$date[docs]), regions = regs,
       is_global = length(regions) > 0L && regions[1] == "Global")
}

# Documents and region rows for one (scenario string, region): tokenize($scenario, ' '), then
# collection()/scenario[@name = s[1] and @date = s[2]]/world/*[@type='region' and @name=$region].
.recipes_trees <- function(db, scen, region) {
  p <- strsplit(scen, " ", fixed = TRUE)[[1]]
  if (length(p) < 2L) return(list())
  sc <- db$scenarios
  out <- list()
  for (i in which(sc$name == p[1] & sc$date == p[2])) {
    env <- .evaluate_env(db, i)
    sk <- .evaluate_skeleton(env)
    reg <- sk[depth == 2L & type == "region" & name == region]
    for (k in seq_len(nrow(reg))) out[[length(out) + 1L]] <- list(env = env, reg = reg[k])
  }
  out
}

# Internal nodes of a region subtree and the rows of the given leaf tags inside it.
.recipes_region <- function(tree, leaf_tags) {
  sk <- .evaluate_skeleton(tree$env)
  lo <- tree$reg$id; hi <- tree$reg$end_id
  a <- findInterval(lo, sk$id); b <- findInterval(hi - 1L, sk$id)
  nodes <- sk[a:b, .evaluate_cols, with = FALSE]
  leaves <- .store_nodes(tree$env$db, tree$env$i, leaf_tags, columns = .evaluate_cols, regions = tree$reg$name)
  leaves <- leaves[id > lo & id < hi]
  data.table::setcolorder(leaves, .evaluate_cols)
  leaves[, num := .recipes_node_num(leaves)]
  list(nodes = nodes, leaves = leaves)
}

# ---- Result documents ---------------------------------------------------------------------------------------------

# A constructed result document as node rows (columns of .evaluate_cols): scenario and region copied from the store
# (attributes as $scn/@* and $rgn/@*), then one element per group, optionally inside an outer element, holding the
# group's value elements.
#   elems: data.table(outer_tag, outer_name, tag, name, type), one row per group in document order;
#   rows:  value elements with the group number `g` (ascending) and the columns tag, year, vintage, unit,
#          other_attrs, value, text; text NA means "the stored value" (its text as the engine renders it).
.recipes_doc <- function(scen_row, reg_row, elems, rows) {
  cols <- .evaluate_cols
  base <- rbindlist(list(scen_row[, cols, with = FALSE], reg_row[, cols, with = FALSE]), use.names = TRUE)
  base[, `:=`(id = c(1L, 2L), parent = c(-1L, 1L), depth = c(0L, 1L), end_id = NA_integer_)]
  ng <- nrow(elems)
  nr <- tabulate(rows$g, ng)
  ho <- !is.na(elems$outer_tag)
  size <- ho + 1L + nr
  start <- 3L + c(0L, cumsum(size)[-ng])
  eid <- start + ho
  edepth <- 2L + ho
  blank <- function(n) list(year = rep(NA_integer_, n), vintage = rep(NA_integer_, n), unit = rep(NA_character_, n),
                            other_attrs = rep(NA_character_, n), value = rep(NA_real_, n),
                            text = rep(NA_character_, n))
  outer <- data.table(id = start[ho], parent = 2L, depth = 2L, tag = elems$outer_tag[ho],
                      name = elems$outer_name[ho], type = NA_character_)
  outer[, names(blank(0)) := blank(.N)][, end_id := id + 1L]
  el <- data.table(id = eid, parent = ifelse(ho, start, 2L), depth = edepth, tag = elems$tag, name = elems$name,
                   type = elems$type)
  el[, names(blank(0)) := blank(.N)][, end_id := id + 1L]
  r <- copy(rows)
  if (is.unsorted(r$g)) r <- r[order(g)]
  r[, `:=`(id = eid[g] + data.table::rowid(g), parent = eid[g], depth = edepth[g] + 1L, end_id = NA_integer_)]
  nodes <- rbindlist(list(base, outer[, cols, with = FALSE], el[, cols, with = FALSE]), use.names = TRUE)
  list(nodes = nodes[order(id)], res = r[, cols, with = FALSE])
}

# Groups (list of list(tag, name, type, rows)) as the elems and rows tables of .recipes_doc.
.recipes_flat <- function(groups) {
  elems <- data.table(outer_tag = NA_character_, outer_name = NA_character_,
                      tag = vapply(groups, `[[`, "", "tag"), name = vapply(groups, `[[`, "", "name"),
                      type = vapply(groups, function(x) x$type %||% NA_character_, ""))
  keep <- c("tag", "name", "type", "year", "vintage", "unit", "other_attrs", "value", "text")
  rows <- rbindlist(lapply(groups, function(x) x$rows[, keep, with = FALSE]), idcol = "g", use.names = TRUE)
  list(elems = elems, rows = rows)
}

# Value-element rows (copies of `first` rows' attributes with new numbers) in the layout .recipes_doc expects.
.recipes_rows <- function(src, num, text) {
  data.table(tag = src$tag, name = src$name, type = src$type, year = src$year, vintage = src$vintage,
             unit = src$unit, other_attrs = src$other_attrs, value = NA_real_, text = text, num = num)
}

# ---- Driver -------------------------------------------------------------------------------------------------------

# Records for rgcam mode: run the recipe, label its result chunks as RunMIQuery does, assemble the CSV records.
.recipes_rgcam_records <- function(db, recipe, spec, scenarios, regions) {
  # many small subsets of fresh tables: data.table's automatic indexes would cost more than they save
  old <- options(datatable.auto.index = FALSE)
  on.exit(options(old), add = TRUE)
  b <- .recipes_binding(db, scenarios, regions)
  collapse <- .evaluate_collapse_list(spec)
  chunks <- recipe$fun(db, b)
  labs <- lapply(chunks, function(ch) {
    if (!nrow(ch$res)) return(NULL)
    env <- ch$env
    if (is.null(env)) { env <- new.env(parent = emptyenv()); env$skel <- ch$nodes }
    res <- ch$res
    res[, elem := FALSE]
    .rgcam_label(env, res, spec, collapse, b$is_global)
  })
  labs <- labs[!vapply(labs, is.null, logical(1))]
  if (!length(labs)) return(list(names = character(), records = matrix(character(), 0, 0)))
  .rgcam_assemble(.rgcam_bind_labels(labs), spec)
}

# A result chunk of value nodes that are stored nodes (labelled by their own ancestors).
.recipes_db_chunk <- function(tree, rows) list(env = tree$env, res = rows[, .evaluate_cols, with = FALSE])

# A result chunk of a constructed document (`flat`: list(elems, rows) as .recipes_doc takes them).
.recipes_doc_chunk <- function(tree, flat) {
  sk <- .evaluate_skeleton(tree$env)
  d <- .recipes_doc(sk[1L], tree$reg, flat$elems, flat$rows)
  list(env = NULL, nodes = d$nodes, res = d$res)
}

# ---- Recipe: land allocation by crop and water source -------------------------------------------------------------

# local:run-nest-land-categories: per (scenario, region), the LandLeaf descendants of LandNode[@name='root' or
# @type='LandNode'] in document order, each as crop/water/land-allocation copies; "NA" for a missing attribute.
.recipes_land <- function(db, b) {
  chunks <- list()
  for (s in b$scen) for (r in b$regions) {
    trees <- .recipes_trees(db, s, r)
    if (!length(trees)) next
    elems <- list(); rows <- list(); ng <- 0L
    for (tr in trees) {
      rt <- .recipes_region(tr, "land-allocation")
      nodes <- rt$nodes
      roots <- nodes[tag == "LandNode" & (name %in% "root" | type %in% "LandNode")]
      leaf <- nodes[tag == "LandLeaf"]
      leaf <- leaf[.evaluate_inside(leaf$id, roots)][order(id)]
      if (!nrow(leaf)) next
      crop <- .evaluate_attr(leaf, "crop"); crop[is.na(crop)] <- "NA"
      water <- .evaluate_attr(leaf, "water"); water[is.na(water)] <- "NA"
      elems[[length(elems) + 1L]] <- data.table(outer_tag = "crop", outer_name = crop, tag = "water", name = water,
                                                type = NA_character_)
      la <- rt$leaves[tag == "land-allocation" & parent %in% leaf$id]
      la <- la[, list(g = ng + match(parent, leaf$id), id, tag, name, type, year, vintage, unit, other_attrs, value,
                      text)][order(g, id)]
      rows[[length(rows) + 1L]] <- la[, !"id"]
      ng <- ng + nrow(leaf)
    }
    if (!ng) next
    # the constructed scenario element carries the tokenized name and date; the store's row has the same values
    flat <- list(elems = rbindlist(elems), rows = rbindlist(rows))
    chunks[[length(chunks) + 1L]] <- .recipes_doc_chunk(trees[[1]], flat)
  }
  chunks
}

# ---- Shared pieces of the two tracing recipes ---------------------------------------------------------------------

# Rows of `x` lying inside the subtree of a row of `ctx`.
.recipes_in <- function(x, ctx) x[.evaluate_inside(x$id, ctx)]

# Inputs that the XQuery keeps: not(@name='oil-credits') and not(starts-with(@name, 'water_td')).
.recipes_ok_inputs <- function(inp) inp[!(name %in% "oil-credits") & !(!is.na(name) & startsWith(name, "water_td"))]

# Per-vintage sums of value rows in document order: list(u = vintages in order of first appearance, s = sums).
.recipes_by_vintage <- function(rows, key = "vintage") {
  v <- as.character(rows[[key]])
  u <- unique(v)
  list(u = u, s = .recipes_gsum(match(v, u), rows$num, length(u)))
}

# Sums of `rows` per vintage for the vintages `u` (0 where a vintage has no rows).
.recipes_sum_at <- function(rows, u) {
  v <- as.character(rows$vintage)
  k <- match(v, u)
  keep <- !is.na(k)
  .recipes_gsum(k[keep], rows$num[keep], length(u))
}

# Row numbers of a table by parent id, built once per region: rows of the parents `ids`, in document order.
.recipes_by_parent <- function(dt) {
  p <- dt$parent
  if (!length(p)) return(list(u = integer(), o = integer(), st = integer(), len = integer()))
  o <- order(p, method = "radix")                  # stable: a parent's rows stay in document order
  r <- rle(p[o])
  len <- r$lengths
  list(u = r$values, o = o, st = cumsum(c(1L, len[-length(len)])), len = len)
}

.recipes_rows <- function(bp, ids) {
  if (!length(ids) || !length(bp$u)) return(integer())
  ids <- unique(ids)
  k <- findInterval(ids, bp$u)                     # bp$u is sorted: binary search, no hash table per call
  k <- unique(k[k > 0L])
  k <- k[bp$u[k] %in% ids]
  if (!length(k)) return(integer())
  sort(bp$o[sequence(bp$len[k], bp$st[k])])
}

# A recipe that builds one document per (scenario, region) refuses repeated documents: BaseX raises XPTY0004 when
# $currTree holds two region nodes, and RunMIQuery reports that as an error.
.recipes_one_tree <- function(trees) {
  if (length(trees) > 1L) {
    .evaluate_mi_error("org.basex.query.QueryException: [XPTY0004] Item expected, sequence found.")
  }
  trees[[1]]
}

# ---- Recipe: primary energy consumption with CCS by region (direct equivalent) ------------------------------------

.recipes_pe_stop_inputs <- c("trn_pass_road", "limestone", "process heat cement", "industrial energy use",
                             "industrial feedstocks", "renewable", "trn_freight_road", "trn_pass_road_LDV",
                             "trn_pass_road_LDV_2W", "trn_pass_road_LDV_4W", "unconventional oil", "oil-credits",
                             "scrap", "alumina", "process heat paper", "waste biomass for paper",
                             "process heat food processing", "water_td_ind_W", "water_td_ind_C")
.recipes_pe_stop_sectors <- c("biomass", "traded oil", "traded coal", "traded natural gas",
                              "traded Afr_MidE pipeline gas", "traded LA pipeline gas", "traded PAC pipeline gas",
                              "traded N.Amer pipeline gas", "traded RUS pipeline gas", "traded EUR pipeline gas",
                              "traded LNG", "regional corn for ethanol", "regional biomassOil",
                              "regional sugar for ethanol", "regional sugarbeet for ethanol",
                              "regional woodpulp for energy")

# local:run-input-by-primary.
.recipes_pe_ccs <- function(db, b) {
  chunks <- list()
  for (s in b$scen) for (r in b$regions) {
    trees <- .recipes_trees(db, s, r)
    if (!length(trees)) next
    tr <- .recipes_one_tree(trees)
    rt <- .recipes_region(tr, c("keyword", "demand-physical", "physical-output"))
    flat <- .recipes_pe_region(rt, tr$reg)
    if (length(flat)) chunks[[length(chunks) + 1L]] <- .recipes_doc_chunk(tr, flat)
  }
  chunks
}

.recipes_pe_region <- function(rt, reg) {
  nodes <- rt$nodes; lv <- rt$leaves
  secs <- nodes[parent == reg$id & type %in% "sector"]
  kw <- lv[tag == "keyword"]
  fe <- !is.na(.evaluate_attr(kw, "final-energy"))
  pr <- .evaluate_attr(kw, "primary-renewable")
  kwr <- data.table(parent = kw$parent[!is.na(pr)], kid = kw$id[!is.na(pr)], val = pr[!is.na(pr)])
  dp <- lv[tag == "demand-physical"]
  po <- lv[tag == "physical-output"]
  inp <- nodes[type %in% "input"]
  okin <- .recipes_ok_inputs(inp)
  qual <- secs[name %in% "unconventional oil production" | id %in% kw$parent[fe]]
  cur <- .recipes_in(inp, qual)
  cur <- cur[!(name %in% .recipes_pe_stop_inputs)]
  if (!nrow(cur)) return(list())
  op <- nodes[tag == "output-primary"]
  # a following keyword sibling with @primary-renewable marks a renewable output (its value names the input)
  j <- kwr[op[, list(parent, oid = id)], on = "parent", allow.cartesian = TRUE, nomatch = NULL][kid > oid]
  op[, renew := j$val[match(id, j$oid)]]
  dp_bp <- .recipes_by_parent(dp); po_bp <- .recipes_by_parent(po); okin_bp <- .recipes_by_parent(okin)
  op_out <- op[type %in% "output"]
  op_by_name <- split(seq_len(nrow(op_out)), op_out$name)

  # local:generate-sector-input-coefs: a queue of names; each sector gets coefficients once
  coefs <- list()
  queue <- unique(cur$name)
  while (length(queue)) {
    nm <- queue[1]; queue <- queue[-1]
    if (!is.null(coefs[[nm]]) || nm %in% .recipes_pe_stop_sectors || !nm %in% secs$name) next
    uo <- op_out[if (is.null(op_by_name[[nm]])) integer() else op_by_name[[nm]]]
    nr <- uo[is.na(renew)]
    cand <- okin[.recipes_rows(okin_bp, nr$parent), list(parent, iid = id, iname = name)]
    ui <- cand[nr[, list(parent, oid = id)], on = "parent", allow.cartesian = TRUE, nomatch = NULL][iid > oid]
    ui <- ui[order(oid, iid)]
    tot <- .recipes_by_vintage(po[.recipes_rows(po_bp, uo$id)])
    osum <- .recipes_rt(tot$s)
    inames <- unique(ui$iname[order(ui$iid)])           # distinct-values($useInputs/@name): document order
    d <- dp[.recipes_rows(dp_bp, ui$iid)]
    S <- .recipes_sum_grid(d$num, match(ui$iname[match(d$parent, ui$iid)], inames), d$vintage, length(inames), tot$u)
    ren <- uo[!is.na(renew)]
    rnames <- unique(ren$renew)
    if (nrow(ren)) {
      rp <- po[.recipes_rows(po_bp, ren$id)]
      rp <- rp[order(match(parent, ren$id), id)]          # copies in the order the outputs were constructed
      R <- .recipes_sum_grid(rp$num, match(ren$renew[match(rp$parent, ren$id)], rnames), rp$vintage,
                             length(rnames), tot$u)
      S <- cbind(S, R)
    }
    cf <- .recipes_coef_grid(S, osum, positive_only = TRUE)
    ins <- lapply(seq_len(ncol(S)), function(c) {
      k <- which(!is.na(cf[, c]))
      ren_in <- c > length(inames)
      list(name = if (ren_in) paste(rnames[c - length(inames)], "renewable") else inames[c], renew = ren_in,
           coef = stats::setNames(cf[k, c], tot$u[k]))
    })
    coefs[[nm]] <- ins
    queue <- unique(c(queue, inames))
  }

  # local:generate-ccs-coefs: sectors with CCS technologies get coef and coef_ccs for every input
  techs_all <- nodes[type %in% "technology"]
  for (sec in names(coefs)) {
    cs <- secs[name %in% sec]
    techs <- .recipes_in(techs_all, cs)
    has_ccs <- !is.na(techs$name) & grepl("CCS", techs$name, fixed = TRUE)
    ren_tech <- techs$id %in% kwr$parent
    ui <- okin[.recipes_rows(okin_bp, techs$id[!has_ccs & !ren_tech])]
    uic <- okin[.recipes_rows(okin_bp, techs$id[has_ccs])]
    if (!nrow(uic)) next
    u <- unique(as.character(dp$vintage[.recipes_rows(dp_bp, c(ui$id, uic$id))]))
    ops <- .recipes_in(op, cs)
    osum <- .recipes_rt(.recipes_sum_at(po[.recipes_rows(po_bp, ops$id)], u))
    inames <- unique(c(ui$name, uic$name))
    d1 <- dp[.recipes_rows(dp_bp, ui$id)]; d2 <- dp[.recipes_rows(dp_bp, uic$id)]
    n <- length(inames)
    S <- cbind(.recipes_sum_grid(d1$num, match(ui$name[match(d1$parent, ui$id)], inames), d1$vintage, n, u),
               .recipes_sum_grid(d2$num, match(uic$name[match(d2$parent, uic$id)], inames), d2$vintage, n, u))
    cf <- .recipes_coef_grid(S, osum, positive_only = FALSE)
    ins <- c(Filter(function(x) x$renew, coefs[[sec]]),
             lapply(seq_len(n), function(c) list(name = inames[c], renew = FALSE,
                                                 coef = stats::setNames(cf[, c], u),
                                                 coef_ccs = stats::setNames(cf[, n + c], u))))
    coefs[[sec]] <- ins
  }

  # local:apply-coefs, breadth first: every pending call of one recursion depth is one row of `tk` (its values in
  # `vl`); `path` records the call's place in the depth-first order, which orders the leaves at the end.
  ct <- .recipes_pe_coef_table(coefs)
  top <- unique(cur$name)
  tk <- data.table(task = seq_along(top), name = top, ccs = FALSE, path = sprintf("%05d", seq_along(top)))
  cur_by_name <- split(cur$id, cur$name)
  vl <- rbindlist(lapply(seq_along(top), function(k) {
    r <- .recipes_rows(dp_bp, cur_by_name[[top[k]]])
    data.table(task = k, v = as.character(dp$vintage[r]), num = dp$num[r], text = NA_character_, src = r)
  }))
  leaves <- .recipes_trace(tk, vl, names(coefs), function(tk, tv) {
    J <- ct[tv, on = list(sector = name, vintage = v), allow.cartesian = TRUE, nomatch = NULL]
    J <- J[!is.na(coef) & coef > 0]
    # one child per (call, input, coef kind): input i's coef first (kind 1), then its coef_ccs (kind 2)
    J[, `:=`(child = (i - 1L) * 2L + kind, ccs = tk$ccs[match(task, tk$task)] | kind == 2L, p = osum * coef,
             stay = FALSE)]
    J
  })
  if (!nrow(leaves$tk)) return(list())
  lt <- leaves$tk; lv <- leaves$vl
  rows <- data.table(g = match(lv$task, lt$task), tag = dp$tag[lv$src], name = dp$name[lv$src],
                     type = dp$type[lv$src], year = dp$year[lv$src], vintage = dp$vintage[lv$src],
                     unit = dp$unit[lv$src], other_attrs = dp$other_attrs[lv$src],
                     value = ifelse(is.na(lv$text), dp$value[lv$src], NA_real_),
                     text = ifelse(is.na(lv$text), dp$text[lv$src], lv$text))
  list(elems = data.table(outer_tag = NA_character_, outer_name = NA_character_, tag = "input",
                          name = ifelse(lt$ccs, paste(lt$name, "CCS"), lt$name), type = "input"),
       rows = rows[order(g)])
}

# The coefficients as one table: sector, input position i, input name, kind (1 = coef, 2 = coef_ccs), vintage, coef.
.recipes_pe_coef_table <- function(coefs) {
  rbindlist(lapply(names(coefs), function(sec) {
    ins <- coefs[[sec]]
    rbindlist(lapply(seq_along(ins), function(i) {
      x <- ins[[i]]
      a <- data.table(sector = sec, i = i, cname = x$name, kind = 1L, vintage = names(x$coef), coef = unname(x$coef))
      if (!is.null(x$coef_ccs)) {
        a <- rbind(a, data.table(sector = sec, i = i, cname = x$name, kind = 2L, vintage = names(x$coef_ccs),
                                 coef = unname(x$coef_ccs)))
      }
      a
    }))
  }))
}

# Breadth-first run of a recursive XQuery trace (local:apply-coefs). tk: pending calls (task, name, ccs, path); vl:
# their values in order (task, v, num, text, src). A call whose name has coefficients and whose values sum above
# 0.001 (in absolute value when `use_abs`) is expanded: per vintage (order of first appearance) the values are
# summed (`osum`), and `expand(tk, tv)` returns the products `p` with each child's number `child`, name `cname`,
# `ccs` flag and `stay` flag (a child that is a result element at once). Products are written and read back as
# text. A call without coefficients and a large enough sum is a leaf; the rest end without output. Returns the
# leaves (tk, vl) in depth-first order.
.recipes_trace <- function(tk, vl, with_coefs, expand, use_abs = FALSE) {
  out_tk <- list(); out_vl <- list()
  depth <- 0L
  while (nrow(tk)) {
    depth <- depth + 1L
    if (depth > 10000L) .evaluate_mi_error("org.basex.query.QueryException: Stack Overflow: Try tail recursion?")
    g <- match(vl$task, tk$task)
    s <- .recipes_gsum(g, vl$num, nrow(tk))
    big <- !is.na(s) & (if (use_abs) abs(s) else s) > 0.001
    grow <- big & tk$name %in% with_coefs
    leaf <- big & !grow
    if (any(leaf)) {
      out_tk[[length(out_tk) + 1L]] <- tk[leaf]
      out_vl[[length(out_vl) + 1L]] <- vl[leaf[g]]
    }
    if (!any(grow)) break
    ex <- vl[grow[g]]
    key <- paste(ex$task, ex$v, sep = "\r")
    uk <- unique(key)
    gk <- match(key, uk)
    first <- match(uk, key)
    tv <- data.table(task = ex$task[first], v = ex$v[first], osum = .recipes_gsum(gk, ex$num, length(uk)),
                     src = ex$src[first], upos = seq_along(uk))
    tv[, name := tk$name[match(task, tk$task)]]
    J <- expand(tk, tv)
    if (!nrow(J)) break
    J[, text := .recipes_text(p)]
    J[, num := .recipes_num(text)]
    setorderv(J, c("task", "child", "upos"))
    ck <- paste(J$task, J$child, sep = "\r")
    uc <- unique(ck)
    fc <- match(uc, ck)
    ntk <- data.table(task = seq_along(uc), name = J$cname[fc], ccs = J$ccs[fc],
                      path = paste0(tk$path[match(J$task[fc], tk$task)], sprintf("%05d", J$child[fc])),
                      stay = J$stay[fc])
    nvl <- data.table(task = match(ck, uc), v = J$vintage, num = J$num, text = J$text, src = J$src)
    st <- ntk$stay[nvl$task]
    if (any(ntk$stay)) {
      out_tk[[length(out_tk) + 1L]] <- ntk[stay == TRUE, !"stay"]
      out_vl[[length(out_vl) + 1L]] <- nvl[st]
    }
    tk <- ntk[stay == FALSE, !"stay"]
    vl <- nvl[!st]
  }
  if (!length(out_tk)) return(list(tk = tk[0], vl = vl[0]))
  # renumber tasks across depths, then order the leaves depth-first (by path)
  off <- 0L
  for (k in seq_along(out_tk)) {
    m <- match(out_vl[[k]]$task, out_tk[[k]]$task)
    out_tk[[k]] <- copy(out_tk[[k]])[, task := off + seq_len(.N)]
    out_vl[[k]] <- copy(out_vl[[k]])[, task := off + m]
    off <- off + nrow(out_tk[[k]])
  }
  lt <- rbindlist(out_tk)
  lv <- rbindlist(out_vl)
  o <- order(lt$path, method = "radix")
  lt <- lt[o]
  ov <- order(match(lv$task, lt$task), method = "radix")   # stable: values keep their order within a leaf
  list(tk = lt, vl = lv[ov])
}

# ---- Recipe: CO2 emissions by sector (no bio) (excluding resource production) -------------------------------------

.recipes_co2_bio <- c("regional biomass", "regional biomassOil", "regional corn for ethanol",
                      "regional sugar for ethanol", "regional sugarbeet for ethanol", "regional woodpulp for energy")

# The PrimaryFuelCO2Coef table of the query text (local:get-carbon-coef; xs:decimal, used as xs:double).
.recipes_co2_coef <- c("biomass" = 0, "coal" = 27.3, "crude oil" = 19.6, "delivered biomass" = 23,
                       "delivered coal" = 27.3, "delivered gas" = 14.2, "gas pipeline" = 14.2,
                       "gas processing" = 14.2, "limestone" = 0.08, "natural gas" = 14.2,
                       "refined liquids enduse" = 19.6, "refined liquids industrial" = 19.6, "refining" = 19.6,
                       "regional biomass" = 23, "regional biomassOil" = 19.6, "regional coal" = 27.3,
                       "regional corn for ethanol" = 19.6, "regional natural gas" = 14.2, "regional oil" = 19.6,
                       "regional sugar for ethanol" = 19.6, "regional woodpulp for energy" = 23,
                       "traded unconventional oil" = 19.6, "unconventional oil" = 21.1,
                       "unconventional oil production" = 19.6, "wholesale gas" = 14.2)

.recipes_co2_carbon <- function(good) {
  v <- unname(.recipes_co2_coef[good])
  ifelse(is.na(v), 0, v)
}

# local:run-emiss-by-enduse: the CO2 emissions of the sectors other than the six bio sectors (stored nodes), then the
# bio sectors' CO2 traced to the sectors that use their output.
.recipes_co2 <- function(db, b) {
  chunks <- list()
  for (s in b$scen) for (r in b$regions) {
    trees <- .recipes_trees(db, s, r)
    if (!length(trees)) next
    tr <- .recipes_one_tree(trees)
    rt <- .recipes_region(tr, c("emissions", "demand-physical", "physical-output", "carbon-content"))
    out <- .recipes_co2_region(rt, tr$reg)
    if (nrow(out$native)) chunks[[length(chunks) + 1L]] <- .recipes_db_chunk(tr, out$native)
    if (!is.null(out$flat)) chunks[[length(chunks) + 1L]] <- .recipes_doc_chunk(tr, out$flat)
  }
  chunks
}

.recipes_co2_region <- function(rt, reg) {
  nodes <- rt$nodes; lv <- rt$leaves
  secs <- nodes[parent == reg$id & type %in% "sector"]
  em <- lv[tag == "emissions"]
  co2n <- nodes[tag == "CO2"]
  # $currTree/*[@type='sector' and not(@name = bio)]//CO2[@type='GHG' and @name='CO2']/emissions/text()
  nb <- secs[!(name %in% .recipes_co2_bio)]
  c1 <- .recipes_in(co2n[type %in% "GHG" & name %in% "CO2"], nb)
  native <- em[parent %in% c1$id]
  ces <- secs[name %in% .recipes_co2_bio]
  if (!nrow(ces)) return(list(native = native, flat = NULL))
  dp <- lv[tag == "demand-physical"]
  po <- lv[tag == "physical-output"]
  cc <- lv[tag == "carbon-content"]
  op <- nodes[tag == "output-primary"]
  inp <- nodes[type %in% "input"]
  # the sector each input lies in (sectors do not nest)
  sn <- nodes[type %in% "sector"]
  k <- findInterval(inp$id, sn$id)
  inside <- k > 0L
  inside[inside] <- inp$id[inside] < sn$end_id[k[inside]]
  inp[, `:=`(sec_id = ifelse(inside, sn$id[pmax(k, 1L)], NA_integer_),
             sec_name = ifelse(inside, sn$name[pmax(k, 1L)], NA_character_))]

  dp_bp <- .recipes_by_parent(dp); po_bp <- .recipes_by_parent(po); op_bp <- .recipes_by_parent(op)
  inp_by_name <- split(seq_len(nrow(inp)), inp$name)

  # local:generate-sector-output-coefs
  coefs <- list()
  queue <- unique(ces$name)
  while (length(queue)) {
    nm <- queue[1]; queue <- queue[-1]
    if (!is.null(coefs[[nm]]) || nm == "traded unconventional oil" || !nm %in% secs$name ||
        .recipes_co2_carbon(nm) == 0) next
    ui <- inp[if (is.null(inp_by_name[[nm]])) integer() else inp_by_name[[nm]]]
    use <- unique(ui[!is.na(sec_id)][order(sec_id)]$sec_name)
    tot <- .recipes_by_vintage(dp[.recipes_rows(dp_bp, ui$id)])
    isum <- .recipes_rt(tot$s)
    if (!length(use)) next
    outs <- list()
    for (o in use) {
      csi <- ui[sec_name %in% o]
      tids <- sort(unique(csi$parent))
      techs <- nodes[findInterval(tids, nodes$id)]   # nodes are sorted by id, and every parent is a node
      osum <- .recipes_sum_at(dp[.recipes_rows(dp_bp, csi$id)], tot$u)
      cin <- .recipes_sum_at(.recipes_in(cc, techs), tot$u)
      opt <- op[.recipes_rows(op_bp, techs$id)]
      cout <- .recipes_sum_at(po[.recipes_rows(po_bp, opt$id)], tot$u) * .recipes_co2_carbon(o)
      cr <- ifelse(cin > 0, cout / cin, 0)
      outs[[length(outs) + 1L]] <- list(name = o, share = stats::setNames(.recipes_rt(osum / isum), tot$u),
                                        cr = stats::setNames(.recipes_rt(cr), tot$u))
    }
    coefs[[nm]] <- outs
    queue <- unique(c(queue, use))
  }

  # local:apply-coefs: emissions go on to the using sector's users with share * carbon_ratio (child 2j - 1 of output
  # j) and stay in the using sector with share * (1 - carbon_ratio) (child 2j, a result element at once)
  ct <- rbindlist(lapply(names(coefs), function(sec) {
    rbindlist(lapply(seq_along(coefs[[sec]]), function(j) {
      o <- coefs[[sec]][[j]]
      data.table(sector = sec, j = j, cname = o$name, vintage = names(o$share), share = unname(o$share),
                 cr = unname(o$cr))
    }))
  }))
  c2 <- co2n[name %in% c("CO2", "CO2_FUG")]
  top <- unique(ces$name)
  tk <- data.table(task = seq_along(top), name = top, ccs = FALSE, path = sprintf("%05d", seq_along(top)))
  vl <- rbindlist(lapply(seq_along(top), function(k) {
    r <- which(em$parent %in% .recipes_in(c2, ces[name %in% top[k]])$id)
    data.table(task = k, v = as.character(em$year[r]), num = em$num[r], text = NA_character_, src = r)
  }))
  leaves <- .recipes_trace(tk, vl, names(coefs), function(tk, tv) {
    J <- ct[tv, on = list(sector = name, vintage = v), allow.cartesian = TRUE, nomatch = NULL]
    go <- J[, list(task, j, cname, vintage, src, upos, k = share * cr, osum)][!is.na(k) & k > 0]
    go[, `:=`(child = 2L * j - 1L, stay = FALSE)]
    st <- J[, list(task, j, cname, vintage, src, upos, k = share * (1.0 - cr), osum)][!is.na(k) & k > 0]
    st[, `:=`(child = 2L * j, stay = TRUE)]
    out <- rbindlist(list(go, st))
    out[, `:=`(p = osum * k, ccs = FALSE)]
    out
  }, use_abs = TRUE)
  if (!nrow(leaves$tk)) return(list(native = native, flat = NULL))
  lt <- leaves$tk; lv <- leaves$vl
  rows <- data.table(g = match(lv$task, lt$task), tag = em$tag[lv$src], name = em$name[lv$src],
                     type = em$type[lv$src], year = em$year[lv$src], vintage = em$vintage[lv$src],
                     unit = em$unit[lv$src], other_attrs = em$other_attrs[lv$src],
                     value = ifelse(is.na(lv$text), em$value[lv$src], NA_real_),
                     text = ifelse(is.na(lv$text), em$text[lv$src], lv$text))
  flat <- list(elems = data.table(outer_tag = NA_character_, outer_name = NA_character_, tag = "sector",
                                  name = lt$name, type = "sector"),
               rows = rows[order(g)])
  list(native = native, flat = flat)
}
