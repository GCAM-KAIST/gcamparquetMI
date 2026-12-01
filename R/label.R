# Labels of query results: ModelInterface's Map path, used by ComboTableModel (QueryGenerator.java:823-885,
# DemographicsQueryBuilder.java:388-458, GDPQueryBuilder.java:211-264, ClimateQueryBuilder.java:169-172).
# Every node is labelled once; a result's row path is the chain of its ancestors' keys, root first.

.label_sep <- "\001"   # joins path keys; sorts below every printable character, so joined paths sort level by level

# XMLDB.getAllAttr (XMLDB.java:327-344): the name first, then every other attribute in sorted-name order except
# name, type, unit and year unless `show` lists them, joined by ",".
.label_all_attr <- function(nd, show = NULL) {
  n <- nrow(nd)
  out <- rep(NA_character_, n)
  slow <- !is.na(nd$other_attrs)
  fast <- which(!slow)
  if (length(fast)) {
    f <- nd[fast]
    acc <- f$name
    add <- function(acc, piece) ifelse(is.na(piece), acc, ifelse(is.na(acc), piece, paste0(acc, ",", piece)))
    if ("name" %in% show) acc <- add(acc, ifelse(is.na(f$name), NA, paste0("name=", f$name)))
    if ("type" %in% show) acc <- add(acc, ifelse(is.na(f$type), NA, paste0("type=", f$type)))
    if ("unit" %in% show) acc <- add(acc, ifelse(is.na(f$unit), NA, paste0("unit=", f$unit)))
    acc <- add(acc, ifelse(is.na(f$vintage), NA, paste0("vintage=", f$vintage)))
    if ("year" %in% show) acc <- add(acc, ifelse(is.na(f$year), NA, paste0("year=", f$year)))
    acc[is.na(acc)] <- ""
    out[fast] <- acc
  }
  sl <- which(slow)
  if (length(sl)) out[sl] <- .label_all_attr_long(nd[sl], show)
  out
}

# getAllAttr for rows that have other attributes: every attribute as a long (row, key, value) table, sorted by
# key in code-point order, then joined per row.
.label_all_attr_long <- function(nd, show) {
  n <- nrow(nd)
  std <- list(name = nd$name, type = nd$type, unit = nd$unit,
              year = ifelse(is.na(nd$year), NA_character_, as.character(nd$year)),
              vintage = ifelse(is.na(nd$vintage), NA_character_, as.character(nd$vintage)))
  long_std <- rbindlist(lapply(names(std), function(k) {
    ok <- !is.na(std[[k]])
    data.table(row = which(ok), akey = rep(k, sum(ok)), val = std[[k]][ok])
  }))
  oa <- .evaluate_other_attrs(nd$other_attrs)
  len <- lengths(oa)
  long_oa <- data.table(row = rep(seq_len(n), len), akey = unlist(lapply(oa, names), use.names = FALSE),
                        val = unlist(oa, use.names = FALSE))
  if (nrow(long_oa)) long_std <- long_std[!long_oa, on = list(row, akey)]   # other_attrs wins on a repeated key
  long <- rbindlist(list(long_std, long_oa), use.names = TRUE)
  first <- rep(NA_character_, n)
  nm <- long[akey == "name"]
  first[nm$row] <- nm$val
  inc <- long[!akey %in% c("name", "type", "unit", "year") | akey %in% show]
  setorderv(inc, c("row", "akey"))
  agg <- inc[, list(s = paste0(akey, "=", val, collapse = ",")), by = row]
  rest <- rep(NA_character_, n)
  rest[agg$row] <- agg$s
  out <- ifelse(is.na(first), ifelse(is.na(rest), "", rest), ifelse(is.na(rest), first, paste0(first, ",", rest)))
  out
}

.label_has_attr <- function(nd) {
  !(is.na(nd$name) & is.na(nd$type) & is.na(nd$unit) & is.na(nd$year) & is.na(nd$vintage) & is.na(nd$other_attrs))
}

# labelRewriteMap.get(level).get(x), applied where a map exists for `level`.
.label_rewrite <- function(spec, level, x) {
  rw <- spec$rewrite
  if (is.null(rw)) return(x)
  for (lv in unique(level)) {
    k <- match(lv, rw$levels)
    if (is.na(k)) next
    m <- rw$maps[[k]]
    hit <- match(x, names(m))                    # match(), not m[x]: a key "" must also be found
    sel <- which(level == lv & !is.na(hit))
    if (length(sel)) x[sel] <- unname(m[hit[sel]])
  }
  x
}

# Per-node contribution: key (NA = collapsed), node-level match/value, year-level match/value.
.label_contrib <- function(nd, spec, collapse, is_global) {
  nl <- spec$axis1; yl <- spec$axis2
  nl_key <- nl[["key"]]; nl_attr <- nl[["attr"]]
  yl_key <- yl[["key"]]; yl_attr <- yl[["attr"]]
  tag <- nd$tag
  type_attr <- nd$type
  type <- ifelse(is.na(type_attr), tag, type_attr)
  has_attr <- .label_has_attr(nd)
  show <- spec$show_attr
  b <- spec$builder
  # getAllAttr is needed only where a level can be kept: rows with attributes, not collapsed by type
  cand <- has_attr & (b == "gdpQueryBuilder" | !type %in% collapse)
  all_attr <- rep(NA_character_, nrow(nd))
  # Demographics and GDP pass no showAttribute list to getAllAttr for kept levels (their addToDataTree passes null)
  dg <- b %in% c("demographicsQuery", "gdpQueryBuilder")
  for (ty in unique(type[cand])) {
    sel <- which(cand & type == ty)
    all_attr[sel] <- .label_all_attr(nd[sel], if (dg) NULL else show[[ty]])
  }
  attr_of <- function(a) .evaluate_attr(nd, a)
  if (b %in% c("demographicsQuery", "gdpQueryBuilder")) {
    nmatch <- !is.na(type_attr) & type_attr == nl_key
    nval <- if (identical(nl_key, "region") && is_global) rep("Global", nrow(nd)) else attr_of(if (is.na(nl_attr)) "name" else nl_attr)
    if (b == "demographicsQuery") {
      by_tag <- !nmatch & tag == nl_key
      if (any(by_tag)) nval[by_tag] <- attr_of(if (is.na(nl_attr)) "ageGroup" else nl_attr)[by_tag]
      nmatch <- nmatch | by_tag
    }
    ymatch <- tag == yl_key
    yval <- attr_of(if (is.na(yl_attr)) "year" else yl_attr)
    lab <- .label_rewrite(spec, type, all_attr)
    key <- ifelse(!nmatch & !ymatch & has_attr & (b == "gdpQueryBuilder" | !type %in% collapse), paste0(type, "@", lab), NA_character_)
    if (b == "demographicsQuery") {
      mf <- type %in% c("male", "female")
      if (any(mf)) key[mf] <- paste0(type[mf], "@", .label_rewrite(spec, type[mf], type[mf]))
    }
  } else {
    nmatch <- nl_key == type | nl_key == tag
    nval <- attr_of(if (is.na(nl_attr)) "name" else nl_attr)
    for (ty in intersect(unique(type[nmatch]), names(show))) {
      sel <- which(nmatch & type == ty)
      nval[sel] <- .label_all_attr(nd[sel], show[[ty]])
    }
    ymatch <- yl_key == type | yl_key == tag
    yval <- attr_of(if (is.na(yl_attr)) "year" else yl_attr)
    keep <- which(!nmatch & !ymatch & !(is_global & type == "region") & has_attr & !type %in% collapse)
    key <- rep(NA_character_, nrow(nd))
    if (length(keep)) {
      lab <- .label_rewrite(spec, type[keep], all_attr[keep])
      key[keep] <- paste0(type[keep], "@", lab)
    }
  }
  nmatch[is.na(nmatch)] <- FALSE; ymatch[is.na(ymatch)] <- FALSE
  data.table(id = nd$id, parent = nd$parent, depth = nd$depth, lkey = key, nmatch = nmatch, nval = nval,
             ymatch = ymatch, yval = yval)
}

# Labels of the result element rows `res` (document order) of one scenario document.
# Returns res with path, nval, yval columns added (NA nval/yval: MI cannot categorize the result).
.label_results <- function(env, res, spec, collapse, is_global) {
  sk <- .evaluate_skeleton(env)
  anc <- list()
  seen <- integer()
  frontier <- unique(res$parent[res$parent >= 0L])
  while (length(frontier)) {
    rows <- sk[list(frontier), on = "id", nomatch = NULL]
    rows <- rows[, .evaluate_cols, with = FALSE]
    anc[[length(anc) + 1L]] <- rows
    seen <- c(seen, rows$id)
    frontier <- setdiff(unique(rows$parent[rows$parent >= 0L]), seen)
  }
  lab_cols <- c("id", "parent", "depth", "tag", "name", "type", "year", "vintage", "unit", "other_attrs")
  own <- unclass(res)[lab_cols]; setDT(own)                       # shares res's columns; no copy
  nodes <- rbindlist(c(lapply(anc, function(a) a[, lab_cols, with = FALSE]), list(own)), use.names = TRUE)
  if (anyDuplicated(nodes$id)) nodes <- unique(nodes, by = "id")
  rm(anc, own)
  ct <- .label_contrib(nodes, spec, collapse, is_global)
  rm(nodes)
  n <- nrow(ct)
  # Pointers, root first: kp = row of the deepest kept level in the ancestor-or-self chain, np/yp = row of the
  # deepest node-level/year-level match (0 = none). Path strings are built only for the kept levels.
  kp <- integer(n); np <- integer(n); yp <- integer(n)
  kpath <- rep(NA_character_, n)
  pos <- match(ct$parent, ct$id)
  keyed <- !is.na(ct$lkey)
  for (d in sort(unique(ct$depth))) {
    idx <- which(ct$depth == d)
    p <- pos[idx]
    ok <- !is.na(p)
    bk <- integer(length(idx)); bk[ok] <- kp[p[ok]]
    bn <- integer(length(idx)); bn[ok] <- np[p[ok]]
    by <- integer(length(idx)); by[ok] <- yp[p[ok]]
    kself <- keyed[idx]
    if (any(kself)) {
      ki <- idx[kself]; pk <- bk[kself]
      base <- character(length(ki)); base[pk > 0L] <- kpath[pk[pk > 0L]]
      kpath[ki] <- paste0(base, .label_sep, ct$lkey[ki])
      bk[kself] <- ki
    }
    nself <- ct$nmatch[idx]; bn[nself] <- idx[nself]
    yself <- ct$ymatch[idx]; by[yself] <- idx[yself]
    kp[idx] <- bk; np[idx] <- bn; yp[idx] <- by
  }
  m <- match(res$id, ct$id)
  pk <- kp[m]; pn <- np[m]; py <- yp[m]
  path <- character(length(m)); path[pk > 0L] <- kpath[pk[pk > 0L]]
  nval <- rep(NA_character_, length(m)); nval[pn > 0L] <- ct$nval[pn[pn > 0L]]
  yval <- rep(NA_character_, length(m)); yval[py > 0L] <- ct$yval[py[py > 0L]]
  if (spec$builder == "ClimateQuery") {
    pre <- pn == 0L
    nval[pre] <- res$tag[pre]             # ClimateQueryBuilder presets the node name before the default labelling
  }
  # only what the table needs, in result order
  data.table(id = res$id, tag = res$tag, unit = res$unit, value = res$value, text = res$text,
             path = path, nval = nval, yval = yval,
             elem = if (is.null(res$elem)) FALSE else !is.na(res$elem) & res$elem)
}
