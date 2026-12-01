// Parquet -> document order, and the BaseX 9.x (STORAGE 9.0.1) writer. A node file (sorted by tag, region, id) is
// loaded row group by row group into compact arrays indexed by id; from there the document is replayed in order,
// either into the serialization hash (the converter's check) or into the files of a new BaseX database. The writer
// follows the research prototypes bxwrite.py and t10_writer.py (not included here), which reproduced
// BaseX 9.5's CREATE DB byte for byte on a 1.09 M-node subset.
#include <Rcpp.h>

#include <algorithm>
#include <memory>
#include <unordered_map>

#include "basex.h"

using namespace Rcpp;
using namespace gpq;

namespace {

[[noreturn]] void refuse(const std::string& msg) { throw std::runtime_error(msg); }

// A string column (a factor, or a character vector) as dictionary codes + 1, 0 for missing.
void codes(SEXP f, Dict& d, std::vector<uint32_t>& out) {
  R_xlen_t m = Rf_xlength(f);
  out.resize(m);
  if (Rf_isFactor(f)) {
    SEXP lv = Rf_getAttrib(f, R_LevelsSymbol);
    std::vector<uint32_t> map(Rf_xlength(lv));
    for (R_xlen_t i = 0; i < Rf_xlength(lv); i++) {
      SEXP s = STRING_ELT(lv, i);
      map[i] = d.get(CHAR(s), (size_t) LENGTH(s)) + 1;
    }
    const int* x = INTEGER(f);
    for (R_xlen_t i = 0; i < m; i++) out[i] = x[i] == NA_INTEGER ? 0 : map[x[i] - 1];
  } else if (TYPEOF(f) == STRSXP) {
    std::unordered_map<SEXP, uint32_t> seen;   // CHARSXPs are cached, so equal strings share one pointer
    for (R_xlen_t i = 0; i < m; i++) {
      SEXP s = STRING_ELT(f, i);
      if (s == NA_STRING) { out[i] = 0; continue; }
      auto it = seen.find(s);
      if (it == seen.end()) it = seen.emplace(s, d.get(CHAR(s), (size_t) LENGTH(s)) + 1).first;
      out[i] = it->second;
    }
  } else {
    refuse("a string column is neither a factor nor a character vector");
  }
}

// Add one row group of a node file to a tree sized for the whole file.
void tree_add(Tree& t, List df) {
  IntegerVector id = df["id"], dep = df["depth"], yr = df["year"], vt = df["vintage"];
  NumericVector val = df["value"];
  SEXP ftag = df["tag"], fname = df["name"], ftype = df["type"], funit = df["unit"], fother = df["other_attrs"],
       forder = df["attr_order"], ftext = df["text"];
  std::vector<uint32_t> ctag, cname, ctype, cunit, cother, corder, ctext;
  codes(ftag, t.tags, ctag);
  codes(fname, t.vals, cname);
  codes(ftype, t.vals, ctype);
  codes(funit, t.vals, cunit);
  codes(fother, t.others, cother);
  codes(forder, t.orders, corder);
  codes(ftext, t.texts, ctext);
  if (t.tags.keys.size() > 65535) refuse("more than 65535 distinct element names");
  R_xlen_t m = id.size();
  for (R_xlen_t i = 0; i < m; i++) {
    int k = id[i];
    if (k == NA_INTEGER || k < 0 || k >= t.n) refuse("a node id is outside 0 .. rows - 1");
    if (t.flags[k] & F_SET) refuse("a node id appears twice");
    uint8_t fl = F_SET;
    uint32_t tg = ctag[i];
    if (!tg) refuse("a node has no tag");
    t.tag[k] = (uint16_t) (tg - 1);
    if (dep[i] == NA_INTEGER || dep[i] < 0 || dep[i] > 255) refuse("a node depth is missing or above 255");
    t.depth[k] = (uint8_t) dep[i];
    t.name[k] = cname[i];
    t.aset[k] = t.aset_of(ASet{ctype[i], cunit[i], cother[i], corder[i], vt[i]});
    if (yr[i] != NA_INTEGER) { fl |= F_YEAR; t.year[k] = (int16_t) yr[i]; }
    t.text[k] = ctext[i];
    if (!R_IsNA(val[i])) { fl |= F_VALUE; t.value[k] = val[i]; }
    t.flags[k] = fl;
  }
  t.filled += m;
}

}  // namespace

// [[Rcpp::export(.basex_write_tree_new)]]
SEXP basex_write_tree_new(double rows) {
  if (rows < 0 || rows > 2147483647.0) stop("row count out of range");
  XPtr<Tree> xp(new Tree((int64_t) rows), true);
  return xp;
}

// Add one row group (a data frame with id, depth, tag, name, type, unit, year, vintage, other_attrs, attr_order,
// value and text; string columns as factors).
// [[Rcpp::export(.basex_write_tree_add)]]
void basex_write_tree_add(SEXP xp_, List df) {
  XPtr<Tree> t(xp_);
  try {
    tree_add(*t, df);
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// The serialization SHA-256 of the loaded document, its byte count, the row count and the rows per tag.
// [[Rcpp::export(.basex_write_tree_hash)]]
List basex_write_tree_hash(SEXP xp_) {
  XPtr<Tree> t(xp_);
  try {
    t->prepare();
    XmlSink sink;
    std::vector<Tree::AttrRef> at;
    std::vector<double> counts(t->tags.keys.size(), 0);
    const char* tp;
    size_t tn;
    for (int64_t k = 0; k < t->n; k++) {
      if ((k & 0xFFFFF) == 0) Rcpp::checkUserInterrupt();
      size_t d = t->depth[k];
      if (d > sink.open() || (k > 0 && d == 0)) refuse("node depths do not describe one document in id order");
      while (sink.open() > d) sink.end();
      const std::string& tag = t->tags.keys[t->tag[k]];
      counts[t->tag[k]]++;
      sink.start(tag);
      t->attrs(k, at);
      for (auto& a : at) sink.attr(*a.key, a.v, a.n);
      if (t->text_of(k, tp, tn)) sink.text(tp, tn);
    }
    std::string sha = sink.finish();
    uint64_t bytes = sink.bytes();
    NumericVector tc(counts.begin(), counts.end());
    CharacterVector nm(t->tags.keys.size());
    for (size_t i = 0; i < t->tags.keys.size(); i++) nm[i] = String(t->tags.keys[i], CE_UTF8);
    tc.attr("names") = nm;
    return List::create(_["sha256"] = sha, _["bytes"] = (double) bytes,
                        _["rows"] = (double) t->n, _["tag_counts"] = tc);
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// ---- BaseX writer --------------------------------------------------------------------------------------------------

namespace {

// org.basex.util.hash.TokenSet as BaseX 9.5 builds it: capacity 8, doubled when full at the start of any put(),
// head insertion into the bucket chains, Java's 31-based hash over the first 96 bytes.
struct TokenSet {
  std::vector<std::string> keys;
  std::vector<int32_t> next, buckets;
  int32_t size = 1;
  TokenSet() : keys(8), next(8, 0), buckets(8, 0) {}
  static int32_t jhash(const std::string& s) {
    uint32_t h = 0;
    size_t l = std::min<size_t>(s.size(), 96);
    for (size_t i = 0; i < l; i++) h = h * 31u + (uint32_t) (int32_t) (signed char) s[i];
    return (int32_t) h;
  }
  void check() {
    int32_t cap = (int32_t) next.size();
    if (size < cap) return;
    int32_t ns = size << 1;
    std::vector<int32_t> tmp(ns, 0);
    for (int32_t b : buckets) {
      int32_t i = b;
      while (i) {
        int32_t p = jhash(keys[i]) & (ns - 1);
        int32_t nx = next[i];
        next[i] = tmp[p];
        tmp[p] = i;
        i = nx;
      }
    }
    buckets.swap(tmp);
    next.resize(ns, 0);
    keys.resize(ns);
  }
  int32_t put(const std::string& key) {
    check();
    int32_t b = jhash(key) & ((int32_t) next.size() - 1);
    for (int32_t i = buckets[b]; i; i = next[i]) if (keys[i] == key) return i;
    int32_t s = size++;
    next[s] = buckets[b];
    keys[s] = key;
    buckets[b] = s;
    return s;
  }
};

struct OutBuf {
  std::string b;
  void num(int64_t v) { bx_num_put(b, (uint32_t) (int32_t) v); }
  void token(const std::string& t) { num((int64_t) t.size()); b.append(t); }
  void byte(int v) { b.push_back((char) v); }
  void nums(const std::vector<int32_t>& a) { num((int64_t) a.size()); for (int32_t v : a) num(v); }
};

void write_tokenset(OutBuf& o, const TokenSet& ts) {
  o.num((int64_t) ts.keys.size());
  for (auto& k : ts.keys) o.token(k);
  o.nums(ts.next);
  o.nums(ts.buckets);
  o.num(ts.size);
}

void write_stats_none(OutBuf& o) {   // StatsType.NONE, count 0, leaf, legacy double
  o.num(4);
  o.num(0);
  o.byte(1);
  o.token("0");
}

// org.basex.util.Compress.pack: the packed bytes (with their Num length) when packing pays off.
bool bx_pack(const char* p, size_t len, std::string& out) {
  static int PACK1[128], PACK2[128];
  static bool init = false;
  if (!init) {
    for (int p = 0; p < 128; p++) {
      PACK1[BX_UNPACK1[p]] = p;
      PACK2[bx_swapcase(BX_UNPACK1[p])] = p;
    }
    init = true;
  }
  if (len < 5) return false;
  size_t tl = len - 1;
  int lc = 0, uc = 0;
  for (size_t i = 0; i < len; i++) {
    unsigned char t = (unsigned char) p[i];
    lc += (t >= 0x41 && t <= 0x5A) ? -1 : 1;
    uc += t < 0x80 ? 1 : -1;
  }
  if (uc < 0) return false;
  out.clear();
  bx_num_put(out, (uint32_t) len);
  const int* map = lc >= 0 ? PACK1 : PACK2;
  unsigned cur = lc >= 0 ? 2 : 0;
  int off = 2;
  for (size_t i = 0; i < len; i++) {
    unsigned char t = (unsigned char) p[i];
    int b = t < 0x80 ? map[t] : (int) t - 256;
    uint32_t in;
    int s;
    if (b >= 0 && b < 0x08) { in = 1u | (uint32_t) b << 1; s = 4; }
    else if (b >= 0x08 && b < 0x10) { in = 2u | (uint32_t) b << 2; s = 5; }
    else if (b >= 0x10 && b < 0x20) { in = 4u | (uint32_t) b << 3; s = 7; }
    else if (b >= 0x20 && b < 0x40) { in = 8u | (uint32_t) b << 4; s = 9; }
    else { in = (uint32_t) b << 4; s = 12; }
    for (int k = 0; k < s; k++) {
      cur |= (in & 1u) << off;
      in >>= 1;
      off = (off + 1) & 7;
      if (off == 0) {
        if (out.size() == tl) return false;
        out.push_back((char) (cur & 0xFF));
        cur = 0;
      }
    }
  }
  if (off != 0) {
    if (out.size() == tl) return false;
    out.push_back((char) (cur & 0xFF));
  }
  return true;
}

// org.basex.util.Inline.pack: an inline reference, or 0 when the value goes to the heap.
uint64_t bx_inline_pack(const char* tok, size_t tl) {
  if (tl > 0 && !(tl > 1 && !(tok[0] >= '1' && tok[0] <= '9'))) {
    uint64_t v = 0;
    bool ok = true;
    for (size_t i = 0; i < tl; i++) {
      unsigned char b = (unsigned char) tok[i];
      v = v * 10 + (uint64_t) (b - '0');
      if (b < '0' || b > '9' || v > 2147483647ULL) { ok = false; break; }
    }
    if (ok) return BX_INLINE | v;
  }
  if (tl <= 4) {
    uint64_t v = BX_INLINE | BX_STRING | ((uint64_t) tl << 32);
    int c = 32;
    for (size_t i = 0; i < tl; i++) { c -= 8; v |= (uint64_t) (unsigned char) tok[i] << c; }
    return v;
  }
  if (tl < 16) {
    bool ws = true;
    for (size_t i = 0; i < tl; i++) {
      unsigned char b = (unsigned char) tok[i];
      if (!(b == 0x09 || b == 0x0A || b == 0x0D || b == 0x20)) { ws = false; break; }
    }
    if (ws) {
      uint64_t v = BX_INLINE | BX_STRING | BX_COMPRESS | ((uint64_t) tl << 32);
      int c = 32;
      for (size_t i = 0; i < tl; i++) {
        unsigned char b = (unsigned char) tok[i];
        c -= 1; v |= (uint64_t) (b < 0x0B ? 0 : 1) << c;
        c -= 1; v |= (uint64_t) (b & 1) << c;
      }
      return v;
    }
  }
  return 0;
}

struct HeapOut {
  std::FILE* f = nullptr;
  std::string buf, packed;
  int64_t size = 0;
  uint64_t ref(const char* v, size_t n) {
    uint64_t inl = bx_inline_pack(v, n);
    if (inl) return inl;
    bool comp = bx_pack(v, n, packed);
    const char* tok = comp ? packed.data() : v;
    size_t tlen = comp ? packed.size() : n;
    uint64_t off = (uint64_t) size;
    if (off >= BX_COMPRESS) refuse("a value heap exceeds 256 GB");
    size_t before = buf.size();
    bx_num_put(buf, (uint32_t) tlen);
    buf.append(tok, tlen);
    size += (int64_t) (buf.size() - before);
    if (buf.size() >= (1u << 22)) flush();
    return comp ? (off | BX_COMPRESS) : off;
  }
  void flush() {
    if (!buf.empty() && std::fwrite(buf.data(), 1, buf.size(), f) != buf.size()) refuse("write error");
    buf.clear();
  }
};

class Writer {
 public:
  std::string folder;
  std::FILE* tbl = nullptr;
  HeapOut txt, atv;
  unsigned char page[4096];
  int pos = 0;
  int64_t pages = 0, pre = 0;
  TokenSet elem, attr;
  std::vector<int64_t> docs;

  void open(const std::string& dir) {
    folder = dir;
    std::memset(page, 0, sizeof page);
    tbl = std::fopen((dir + "/tbl.basex").c_str(), "wb");
    txt.f = std::fopen((dir + "/txt.basex").c_str(), "wb");
    atv.f = std::fopen((dir + "/atv.basex").c_str(), "wb");
    if (!tbl || !txt.f || !atv.f) refuse("cannot create the database files in " + dir);
  }
  ~Writer() {
    for (std::FILE* f : {tbl, txt.f, atv.f}) if (f) std::fclose(f);
  }
  // TableOutput: 4096-byte pages from one reused buffer, so the tail of the last page keeps the bytes of the page
  // before it.
  void record(const unsigned char* r) {
    std::memcpy(page + pos, r, 16);
    pos += 16;
    if (pos == 4096) {
      if (std::fwrite(page, 1, 4096, tbl) != 4096) refuse("write error");
      pages++;
      pos = 0;
    }
  }
  static void put4(unsigned char* r, int o, uint32_t v) {
    r[o] = (unsigned char) (v >> 24); r[o + 1] = (unsigned char) (v >> 16);
    r[o + 2] = (unsigned char) (v >> 8); r[o + 3] = (unsigned char) v;
  }
  static void put_ref(unsigned char* r, uint64_t ref) {
    r[3] = (unsigned char) (ref >> 32);
    put4(r, 4, (uint32_t) (ref & 0xFFFFFFFFULL));
  }
  void rec_doc(uint64_t ref, uint32_t size, uint32_t id) {
    unsigned char r[16] = {0};
    r[0] = BX_DOC;
    put_ref(r, ref);
    put4(r, 8, size);
    put4(r, 12, id);
    record(r);
  }
  void rec_elem(int asize, int name, uint32_t dist, uint32_t size, uint32_t id) {
    unsigned char r[16] = {0};
    r[0] = (unsigned char) ((std::min(asize, 31) << 3) | BX_ELEM);
    r[1] = (unsigned char) ((name >> 8) & 0x7F);
    r[2] = (unsigned char) (name & 0xFF);
    put4(r, 4, dist);
    put4(r, 8, size);
    put4(r, 12, id);
    record(r);
  }
  void rec_attr(int dist, int name, uint64_t ref, uint32_t id) {
    unsigned char r[16] = {0};
    r[0] = (unsigned char) ((std::min(dist, 31) << 3) | BX_ATTR);
    r[1] = (unsigned char) ((name >> 8) & 0x7F);
    r[2] = (unsigned char) (name & 0xFF);
    put_ref(r, ref);
    put4(r, 12, id);
    record(r);
  }
  void rec_text(uint32_t dist, uint64_t ref, uint32_t id) {
    unsigned char r[16] = {0};
    r[0] = BX_TEXT;
    put_ref(r, ref);
    put4(r, 8, dist);
    put4(r, 12, id);
    record(r);
  }

  // Append one document; returns the hash and byte count of its serialization as written.
  std::pair<std::string, uint64_t> doc(Tree& t, const std::string& name) {
    t.prepare();
    int64_t n = t.n;
    if (n < 1 || t.depth[0] != 0) refuse("the node file does not start with the document element");
    // pass 1: records per element (1 + attributes + text) and subtree sizes
    std::vector<uint32_t> nodes(n), size(n);
    std::vector<Tree::AttrRef> at;
    const char* tp;
    size_t tn;
    for (int64_t k = 0; k < n; k++) nodes[k] = (uint32_t) (1 + t.nattrs(k) + (t.has_text(k) ? 1 : 0));
    std::vector<uint64_t> acc(258, 0);
    for (int64_t k = n - 1; k >= 0; k--) {
      int d = t.depth[k];
      uint64_t s = nodes[k] + acc[d + 1];
      acc[d + 1] = 0;
      acc[d] += s;
      if (s > 2147483647ULL) refuse("a subtree exceeds BaseX's 2^31 node limit");
      size[k] = (uint32_t) s;
    }
    if (acc[0] != size[0]) refuse("the node file holds more than one document element");
    if ((uint64_t) pre + 1 + acc[0] > 2147483647ULL) refuse("the database exceeds BaseX's 2^31 node limit");
    // pass 2: records and values in document order
    int64_t doc_pre = pre;
    docs.push_back(doc_pre);
    rec_doc(txt.ref(name.data(), name.size()), (uint32_t) (1 + size[0]), (uint32_t) pre);
    pre++;
    std::vector<int32_t> tag_id(t.tags.keys.size(), 0);
    std::vector<std::vector<int32_t>> order_id(t.order_split.size());
    std::vector<int64_t> stack(258, 0);
    XmlSink sink;
    for (int64_t k = 0; k < n; k++) {
      if ((k & 0xFFFFF) == 0) Rcpp::checkUserInterrupt();
      int d = t.depth[k];
      if ((size_t) d > sink.open() || (k > 0 && d == 0)) refuse("node depths do not describe one document in id order");
      while (sink.open() > (size_t) d) sink.end();
      uint16_t tg = t.tag[k];
      const std::string& tagname = t.tags.keys[tg];
      if (!tag_id[tg]) tag_id[tg] = elem.put(tagname); else elem.check();
      size_t na = t.attrs(k, at);
      int64_t ppre = d == 0 ? doc_pre : stack[d - 1];
      int64_t e = pre;
      rec_elem((int) na + 1, tag_id[tg], (uint32_t) (e - ppre), size[k], (uint32_t) e);
      sink.start(tagname);
      if (na) {
        uint32_t oc = t.asets[t.aset[k] - 1].order - 1;
        std::vector<int32_t>& ids = order_id[oc];
        if (ids.empty()) for (auto& a : at) ids.push_back(attr.put(*a.key));
        else for (size_t i = 0; i < na; i++) attr.check();
        for (size_t i = 0; i < na; i++) {
          rec_attr((int) i + 1, ids[i], atv.ref(at[i].v, at[i].n), (uint32_t) (e + 1 + i));
          sink.attr(*at[i].key, at[i].v, at[i].n);
        }
      }
      if (t.text_of(k, tp, tn)) {
        rec_text((uint32_t) (1 + na), txt.ref(tp, tn), (uint32_t) (e + 1 + na));
        sink.text(tp, tn);
      }
      stack[d] = e;
      pre = e + nodes[k];
    }
    std::string sha = sink.finish();
    return std::make_pair(sha, sink.bytes());
  }

  // Finish the files: the last table page, tbli, a GCAM-style inf.basex and the empty text-index pair.
  void close(const std::vector<std::pair<std::string, std::string>>& meta) {
    if (pos > 0) {
      if (pages == 0) std::memset(page + pos, 0, 4096 - pos);
      if (std::fwrite(page, 1, 4096, tbl) != 4096) refuse("write error");
      pages++;
      pos = 0;
    }
    txt.flush();
    atv.flush();
    for (std::FILE** f : {&tbl, &txt.f, &atv.f}) {
      if (std::fclose(*f) != 0) refuse("write error");
      *f = nullptr;
    }
    OutBuf o;
    o.num(pages);
    o.num(2147483647);
    write_file("tbli.basex", o.b);
    OutBuf inf;
    for (auto& kv : meta) { inf.token(kv.first); inf.token(kv.second); }
    inf.byte(0);
    inf.token("TAGS");
    write_tokenset(inf, elem);
    for (int32_t i = 1; i < elem.size; i++) write_stats_none(inf);
    inf.token("ATTS");
    write_tokenset(inf, attr);
    for (int32_t i = 1; i < attr.size; i++) write_stats_none(inf);
    inf.token("PATH");
    inf.byte(1);
    inf.num(0); inf.byte(0); inf.num(0); inf.num(0); inf.token("1");   // root path node: no children
    write_stats_none(inf);
    inf.token("NS");
    TokenSet empty;
    write_tokenset(inf, empty);
    write_tokenset(inf, empty);
    inf.num(-1); inf.num(0); inf.num(0);                                // namespace root node
    inf.token("DOCS");
    inf.num((int64_t) docs.size());
    int64_t prev = 0;
    for (size_t i = 0; i < docs.size(); i++) { inf.num(i == 0 ? docs[i] : docs[i] - prev); prev = docs[i]; }
    inf.byte(0);
    write_file("inf.basex", inf.b);
    write_file("txtl.basex", std::string(4, '\0'));
    write_file("txtr.basex", std::string());
  }
  void write_file(const std::string& name, const std::string& data) {
    std::FILE* f = std::fopen((folder + "/" + name).c_str(), "wb");
    if (!f) refuse("cannot create " + name);
    bool ok = data.empty() || std::fwrite(data.data(), 1, data.size(), f) == data.size();
    if (std::fclose(f) != 0 || !ok) refuse("write error in " + name);
  }
};

}  // namespace

// [[Rcpp::export(.basex_write_open)]]
SEXP basex_write_open(std::string folder) {
  try {
    std::unique_ptr<Writer> w(new Writer());
    w->open(folder);
    XPtr<Writer> xp(w.release(), true);
    return xp;
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// Append the document held by a loaded tree; returns its position and the hash of the serialization written.
// [[Rcpp::export(.basex_write_doc)]]
List basex_write_doc(SEXP writer, SEXP tree, std::string name) {
  XPtr<Writer> w(writer);
  XPtr<Tree> t(tree);
  try {
    int64_t at = w->pre;
    auto h = w->doc(*t, name);
    return List::create(_["pre"] = (double) at, _["size"] = (double) (w->pre - at), _["sha256"] = h.first,
                        _["bytes"] = (double) h.second);
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// Close the database. `meta`: the inf.basex fields in order; SIZE, LASTID and NDOCS are filled in here.
// [[Rcpp::export(.basex_write_close)]]
List basex_write_close(SEXP writer, CharacterVector meta) {
  XPtr<Writer> w(writer);
  try {
    CharacterVector nm = meta.attr("names");
    std::vector<std::pair<std::string, std::string>> m;
    for (R_xlen_t i = 0; i < meta.size(); i++) {
      std::string k = as<std::string>(nm[i]);
      std::string v = as<std::string>(meta[i]);
      if (k == "SIZE") v = std::to_string(w->pre);
      else if (k == "LASTID") v = std::to_string(w->pre - 1);
      else if (k == "NDOCS") v = std::to_string(w->docs.size());
      m.emplace_back(k, v);
    }
    w->close(m);
    return List::create(_["size"] = (double) w->pre, _["pages"] = (double) w->pages,
                        _["docs"] = NumericVector(w->docs.begin(), w->docs.end()));
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// Free a loaded tree, or a writer, now (instead of when R collects it).
// [[Rcpp::export(.basex_write_free)]]
void basex_write_free(SEXP xp_, bool writer = false) {
  if (writer) {
    XPtr<Writer> w(xp_);
    w.release();
  } else {
    XPtr<Tree> t(xp_);
    t.release();
  }
}
