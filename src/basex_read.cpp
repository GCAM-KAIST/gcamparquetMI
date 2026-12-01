// BaseX 9.x (STORAGE 9.0.1) reader: opens a database folder read-only, lists its documents, and reads one scenario
// document in order (holder elements one by one, every region or other subtree as one sequential range), streaming
// the serialization into SHA-256 and keeping the elements a scan asks for in the compact arrays of basex.h. The
// gcam-compact-nodes-v1 rows are then emitted in batches, already in the node file's (tag, region, id) order, and
// the lookup rows in id order. It follows the BaseX 9.5 sources.
#ifdef _WIN32
#ifndef NOMINMAX
#define NOMINMAX
#endif
#ifndef WIN32_LEAN_AND_MEAN
#define WIN32_LEAN_AND_MEAN
#endif
#include <windows.h>
#else
#include <fcntl.h>
#include <unistd.h>
#endif

#include <Rcpp.h>

#include <algorithm>
#include <memory>
#include <unordered_map>

#include "basex.h"

using namespace Rcpp;
using namespace gpq;

namespace {

[[noreturn]] void refuse(const std::string& msg) { throw std::runtime_error(msg); }

// ---- inf.basex -----------------------------------------------------------------------------------------------------

struct In {
  const unsigned char* b;
  size_t n, p = 0;
  In(const unsigned char* b_, size_t n_) : b(b_), n(n_) {}
  void need(size_t k) { if (p + k > n) refuse("inf.basex ends early"); }
  unsigned byte() { need(1); return b[p++]; }
  int32_t num() {
    need(1);
    int nl = (b[p] >> 6) == 0 ? 1 : (b[p] >> 6) == 1 ? 2 : (b[p] >> 6) == 2 ? 4 : 5;
    need(nl);
    uint32_t v = bx_num(b + p, nl);
    p += nl;
    return (int32_t) v;
  }
  std::string token() {
    int32_t len = num();
    if (len < 0) refuse("inf.basex: bad token length");
    need(len);
    std::string s((const char*) b + p, len);
    p += len;
    return s;
  }
  std::vector<std::string> tokens() {
    int32_t k = num();
    std::vector<std::string> out;
    for (int32_t i = 0; i < k; i++) out.push_back(token());
    return out;
  }
  void nums() { int32_t k = num(); for (int32_t i = 0; i < k; i++) num(); }
};

void skip_stats(In& i) {
  int t = i.num() & 0xF;
  if (t == 2 || t == 5 || t == 3 || t == 6) { i.token(); i.token(); }
  if (t == 1 || t == 5 || t == 6) { i.tokens(); i.nums(); i.nums(); i.num(); i.nums(); }
  i.num();
  i.byte();
  i.token();
}

std::vector<std::string> read_names(In& i) {
  std::vector<std::string> keys = i.tokens();
  i.nums();
  i.nums();
  int32_t size = i.num();
  for (int32_t k = 1; k < size; k++) skip_stats(i);
  if (size < 1 || (size_t) size > keys.size()) refuse("inf.basex: bad name table");
  keys.resize(size);
  return keys;
}

void skip_pathnode(In& i) {
  i.num(); i.byte(); i.num();
  int32_t cl = i.num();
  i.token();
  skip_stats(i);
  for (int32_t k = 0; k < cl; k++) skip_pathnode(i);
}

void skip_tokenset(In& i) { i.tokens(); i.nums(); i.nums(); i.num(); }

void skip_nsnode(In& i) {
  i.num(); i.nums();
  int32_t size = i.num();
  for (int32_t k = 0; k < size; k++) skip_nsnode(i);
}

std::vector<unsigned char> read_file(const std::string& f) {
  std::FILE* fp = std::fopen(f.c_str(), "rb");
  if (!fp) refuse("cannot open " + f);
  int64_t n = file_size(fp);
  std::vector<unsigned char> d((size_t) n);
  if (n && std::fread(d.data(), 1, (size_t) n, fp) != (size_t) n) { std::fclose(fp); refuse("short read of " + f); }
  std::fclose(fp);
  return d;
}

struct Inf {
  std::vector<std::pair<std::string, std::string>> meta;
  std::vector<std::string> elem, attr;   // index 0 is unused
  std::vector<int64_t> docs;
  bool has_docs = false;
  std::string get(const std::string& k) const {
    for (auto& kv : meta) if (kv.first == k) return kv.second;
    return "";
  }
};

Inf read_inf(const std::string& folder) {
  std::vector<unsigned char> d = read_file(folder + "/inf.basex");
  Inf inf;
  In i(d.data(), d.size());
  while (true) {
    std::string k = i.token();
    if (k.empty()) break;
    inf.meta.emplace_back(k, i.token());
  }
  while (true) {
    std::string k = i.token();
    if (k.empty()) break;
    if (k == "TAGS") inf.elem = read_names(i);
    else if (k == "ATTS") inf.attr = read_names(i);
    else if (k == "PATH") { if (i.byte()) skip_pathnode(i); }
    else if (k == "NS") { skip_tokenset(i); skip_tokenset(i); skip_nsnode(i); }
    else if (k == "DOCS") {
      int32_t n = i.num();
      int64_t acc = 0;
      for (int32_t k2 = 0; k2 < n; k2++) { acc = (k2 == 0 ? 0 : acc) + i.num(); inf.docs.push_back(acc); }
      inf.has_docs = true;
    } else refuse("inf.basex: unknown section " + k);
  }
  return inf;
}

// tbli.basex: the page map. Only the regular layout (logical page i stored at page i) is read.
void read_tbli(const std::string& folder, int64_t& pages, bool& regular) {
  std::vector<unsigned char> d = read_file(folder + "/tbli.basex");
  In i(d.data(), d.size());
  pages = (uint32_t) i.num();
  int32_t used = i.num();
  regular = used == 2147483647 || used == 0;
}

// ---- Files ---------------------------------------------------------------------------------------------------------

inline uint32_t be32(const unsigned char* r, int o) {
  return ((uint32_t) r[o] << 24) | ((uint32_t) r[o + 1] << 16) | ((uint32_t) r[o + 2] << 8) | r[o + 3];
}
inline uint64_t ref40(const unsigned char* r) { return ((uint64_t) r[3] << 32) | be32(r, 4); }
inline int rkind(const unsigned char* r) { return r[0] & 7; }
inline int rname(const unsigned char* r) { return ((r[1] & 0x7F) << 8) | r[2]; }
inline int64_t rsize(const unsigned char* r) {
  int k = rkind(r);
  return (k == BX_ELEM || k == BX_DOC) ? (int64_t) be32(r, 8) : 1;
}
inline int64_t rdist(const unsigned char* r) {
  int k = rkind(r);
  if (k == BX_ELEM) return be32(r, 4);
  if (k == BX_ATTR) return r[0] >> 3;
  if (k == BX_DOC) return 0;
  return be32(r, 8);
}

struct File {
  std::FILE* f = nullptr;
  int64_t size = 0;
  std::string path;
  void open(const std::string& p) {
    path = p;
    f = std::fopen(p.c_str(), "rb");
    if (!f) refuse("cannot open " + p);
    size = file_size(f);
  }
  void read(int64_t off, void* dst, size_t n) {
    if (file_seek(f, off) != 0 || std::fread(dst, 1, n, f) != n) refuse("short read of " + path);
  }
  ~File() { if (f) std::fclose(f); }
};

// Sequential and random access to the 16-byte node records of tbl.basex.
struct Table {
  File file;
  int64_t nrec = 0;
  std::vector<unsigned char> buf;
  int64_t bs = 0, be = 0;
  static const int64_t BLOCK = 1 << 16;
  const unsigned char* rec(int64_t pre) {
    if (pre < bs || pre >= be) {
      if (pre < 0 || pre >= nrec) refuse("node record out of range");
      bs = pre;
      be = std::min(nrec, pre + BLOCK);
      buf.resize((size_t) (be - bs) * 16);
      file.read(bs * 16, buf.data(), buf.size());
    }
    return &buf[(size_t) (pre - bs) * 16];
  }
  unsigned char one[16];
  const unsigned char* at(int64_t pre) {   // random single record, leaves the block buffer alone
    if (pre >= bs && pre < be) return &buf[(size_t) (pre - bs) * 16];
    if (pre < 0 || pre >= nrec) refuse("node record out of range");
    file.read(pre * 16, one, 16);
    return one;
  }
};

// txt.basex / atv.basex: tokens (Num length + bytes) read through a moving window.
struct Heap {
  File file;
  std::vector<unsigned char> win;
  int64_t ws = 0, we = 0;
  static constexpr int64_t WINDOW = 16 << 20;   // constexpr: defined inline (C++17), so std::max may take it by reference at -O0
  void load(int64_t off, int64_t k) {
    k = std::min(k, file.size - off);
    if (k <= 0) refuse("value reference out of range in " + file.path);
    win.resize((size_t) k);
    file.read(off, win.data(), (size_t) k);
    ws = off;
    we = off + k;
  }
  const unsigned char* token(int64_t off, int& nl, uint32_t& len) {
    if (off < ws || off + 5 > we) load(off, WINDOW);
    const unsigned char* t = &win[(size_t) (off - ws)];
    len = bx_num(t, nl);
    if (off + nl + (int64_t) len > we) {
      load(off, std::max<int64_t>(WINDOW, nl + (int64_t) len));
      t = &win[0];
    }
    return t;
  }
};

struct Db {
  std::string folder;
  Inf inf;
  Table tbl;
  Heap txt, atv;
  std::unordered_map<std::string, std::string> unpacked;
  std::string key;
  void open(const std::string& f) {
    folder = f;
    inf = read_inf(f);
    if (inf.get("STORAGE") != "9.0.1") refuse("unsupported BaseX storage version '" + inf.get("STORAGE") + "'");
    int64_t pages;
    bool regular;
    read_tbli(f, pages, regular);
    if (!regular) refuse("the node table has an irregular page map (a database updated in place), which is not read");
    tbl.file.open(f + "/tbl.basex");
    tbl.nrec = std::stoll(inf.get("SIZE"));
    if (tbl.nrec * 16 > tbl.file.size) refuse("tbl.basex is shorter than SIZE records");
    txt.file.open(f + "/txt.basex");
    atv.file.open(f + "/atv.basex");
  }
  void value(uint64_t ref, bool attr, std::string& out) {
    if (ref & BX_INLINE) { bx_inline(ref, out); return; }
    int64_t off = (int64_t) (ref & (BX_COMPRESS - 1));
    int nl;
    uint32_t n;
    const unsigned char* t = (attr ? atv : txt).token(off, nl, n);
    if (!(ref & BX_COMPRESS)) { out.assign((const char*) t + nl, n); return; }
    key.assign((const char*) t + nl, n);
    auto it = unpacked.find(key);
    if (it != unpacked.end()) { out = it->second; return; }
    bx_unpack(t + nl, out);
    if (unpacked.size() > 2000000) unpacked.clear();
    unpacked.emplace(key, out);
  }
};

// ---- One scenario document -----------------------------------------------------------------------------------------
// A document is read by scans over its records. The first scan streams the serialization into SHA-256, counts the rows
// per (tag, region) and keeps every element while the count stays within a row limit (one scan for most documents).
// A larger document is then read again once per group of (tag, region) keys in the node file's order, keeping only
// that group's rows, and once per id window for the lookup rows, so that memory stays bounded whatever its size.

enum StepType { OPEN = 0, RANGE = 1, CLOSE = 2 };
struct Step {
  int type;
  int64_t a, b;   // OPEN/CLOSE: a = pre; RANGE: [a, b)
  int depth;      // depth of the holder, or of the range's root elements
};

enum Mode { M_FIRST = 0, M_GROUP = 1, M_LOOKUP = 2, M_HASH = 3 };

struct Pending {   // the element whose attribute records are being read
  bool active = false;
  int64_t row = -1, id = -1;
  int depth = 0, tag = 0;
  std::vector<std::pair<int, std::string>> attrs;
  size_t nattr = 0;
};

struct Open {
  int64_t pre, end;
  bool has_child, has_text;
  int64_t row, id;
  int tag;
};

// The elements at depths 2 to 5 on the current path (their ids and names give d2_id..d5_id, region and level3..5).
struct Ctx {
  int32_t parent;   // context of the ancestor one level up, -1 at depth 2
  int32_t id;
  uint32_t name;    // vals code + 1, 0 = no name
  uint8_t depth, region;
};

class DocReader {
 public:
  Db db;
  int64_t doc_pre = 0, doc_end = 0;
  std::string doc_name;
  std::vector<Step> plan;
  int64_t cap = 16000000;
  // scan state
  Mode mode = M_HASH;
  bool hashing = false, keep_all = false, ctx_on = false;
  int64_t limit = 0, next_id = 0, reserve_rows = 0;
  XmlSink sink;
  std::vector<Open> hstack, st;
  Pending pend;
  std::string v, tmp, js, ord;
  // kept rows: the tree's columns plus id, parent, end (-1 for a leaf) and context
  std::unique_ptr<Tree> tree;
  std::vector<int32_t> kid, kparent, kend, kctx;
  std::vector<Ctx> ctxs;
  int32_t ctx_stack[6];
  std::vector<uint32_t> elem_code;   // element name id -> tree tag code + 1
  // filters
  std::vector<char> group_tag;                 // per element name id: some key of the group has this tag
  std::unordered_map<uint64_t, char> group_keys;
  int64_t lw_a = 0, lw_b = 0;
  // results of the first scan
  bool first_done = false;
  std::string sha;
  uint64_t bytes = 0;
  int64_t elements = 0;
  std::vector<int64_t> tag_count;
  Dict regions;                                // names of depth-2 region elements
  uint32_t cur_region = 0;                     // regions code + 1 of the current depth-2 ancestor
  std::unordered_map<uint64_t, int64_t> key_count;
  std::vector<char> year_seen;
  std::vector<std::string> region_names;       // depth 2, type "region"
  bool mv_found = false, mv_has = false;
  std::string mv_text;
  int region_tag = -1;

  void open(const std::string& folder, int64_t dpre, double cap_records) {
    db.open(folder);
    cap = (int64_t) cap_records;
    doc_pre = dpre;
    const unsigned char* r = db.tbl.at(dpre);
    if (rkind(r) != BX_DOC) refuse("no document node at the given position");
    doc_end = dpre + rsize(r);
    uint64_t ref = ref40(r);
    db.value(ref, false, doc_name);
    for (size_t k = 1; k < db.inf.elem.size(); k++) if (db.inf.elem[k] == "region") region_tag = (int) k;
    int64_t root = dpre + 1;
    if (root >= doc_end) refuse("the document is empty");
    const unsigned char* rr = db.tbl.at(root);
    if (rkind(rr) != BX_ELEM) refuse("the first node of the document is not an element (comments and processing "
                                     "instructions are not stored by the v1 format)");
    if (root + rsize(rr) != doc_end) refuse("the document has more than one top-level node");
    plan_holder(root, 0);
    coalesce();
  }
  int64_t records() const { return doc_end - doc_pre; }

  // ---- planning: elements at depth 0 and 1 (and subtrees above the record cap) are read one by one as holders;
  // everything else is read as sequential ranges of whole subtrees
  int64_t attr_end(int64_t p) {   // first pre after the attributes of the element at p
    unsigned char r[16];
    std::memcpy(r, db.tbl.at(p), 16);
    int64_t asize = r[0] >> 3;
    if (asize < 31) return p + asize;
    int64_t end = p + rsize(r), q = p + 1;
    while (q < end && rkind(db.tbl.at(q)) == BX_ATTR) q++;
    return q;
  }
  bool has_child_elem(int64_t p) {
    unsigned char r[16];
    std::memcpy(r, db.tbl.at(p), 16);
    int64_t end = p + rsize(r);
    for (int64_t q = attr_end(p); q < end; q += rsize(db.tbl.at(q))) if (rkind(db.tbl.at(q)) == BX_ELEM) return true;
    return false;
  }
  void plan_holder(int64_t p, int depth) {
    unsigned char r[16];
    std::memcpy(r, db.tbl.at(p), 16);
    plan.push_back(Step{OPEN, p, 0, depth});
    int64_t end = p + rsize(r);
    bool seen_elem = false;
    for (int64_t q = attr_end(p); q < end;) {
      unsigned char c[16];
      std::memcpy(c, db.tbl.at(q), 16);
      int k = rkind(c);
      if (k == BX_TEXT) {
        if (seen_elem) refuse("an element has text after a child element (mixed content is not stored by the v1 "
                              "format)");
        q++;
        continue;
      }
      if (k == BX_COMM || k == BX_PI) refuse("the document holds comments or processing instructions, which the v1 "
                                             "format does not store");
      if (k != BX_ELEM) refuse("unexpected node kind in the document");
      seen_elem = true;
      int64_t qs = rsize(c);
      if (depth + 1 <= 1 || (qs > cap && has_child_elem(q))) plan_holder(q, depth + 1);
      else plan.push_back(Step{RANGE, q, q + qs, depth + 1});
      q += qs;
    }
    plan.push_back(Step{CLOSE, p, 0, depth});
  }
  void coalesce() {   // neighbouring ranges become one sequential read, up to the record cap
    std::vector<Step> out;
    for (auto& s : plan) {
      if (s.type == RANGE && !out.empty() && out.back().type == RANGE && out.back().b == s.a &&
          out.back().depth == s.depth && (s.b - out.back().a) <= cap) {
        out.back().b = s.b;
      } else {
        out.push_back(s);
      }
    }
    plan.swap(out);
  }

  // ---- kept rows
  void drop_kept() {
    tree.reset(new Tree());
    std::vector<int32_t>().swap(kid);
    std::vector<int32_t>().swap(kparent);
    std::vector<int32_t>().swap(kend);
    std::vector<int32_t>().swap(kctx);
    std::vector<Ctx>().swap(ctxs);
    std::fill(elem_code.begin(), elem_code.end(), 0);
  }
  void reserve_kept(int64_t k) {
    Tree& t = *tree;
    t.tag.reserve(k); t.depth.reserve(k); t.flags.reserve(k); t.name.reserve(k); t.aset.reserve(k);
    t.text.reserve(k); t.year.reserve(k); t.value.reserve(k);
    kid.reserve(k); kparent.reserve(k); kend.reserve(k); kctx.reserve(k);
  }
  void pop_kept() {
    Tree& t = *tree;
    t.tag.pop_back(); t.depth.pop_back(); t.flags.pop_back(); t.name.pop_back(); t.aset.pop_back();
    t.text.pop_back(); t.year.pop_back(); t.value.pop_back();
    t.n--; t.filled--;
    kid.pop_back(); kparent.pop_back(); kend.pop_back(); kctx.pop_back();
  }
  bool wants(int tag, int64_t id) const {
    if (mode == M_FIRST) return keep_all;
    if (mode == M_GROUP) return group_tag[tag] != 0;
    if (mode == M_LOOKUP) return id >= lw_a && id < lw_b;
    return false;
  }

  // ---- elements
  void begin_elem(const unsigned char* r, int depth, int64_t parent_id) {
    int tag = rname(r);
    if ((r[1] >> 7) || r[3]) refuse("the document uses XML namespaces, which the v1 format does not store");
    if (tag <= 0 || (size_t) tag >= db.inf.elem.size()) refuse("unknown element name id");
    const std::string& tn = db.inf.elem[tag];
    if (tn.find(':') != std::string::npos) refuse("the document uses XML namespaces, which the v1 format does not store");
    if (depth > 255) refuse("the document is deeper than 255 levels");
    int64_t id = next_id++;
    if (next_id > 2147483647LL) refuse("the document has more than 2^31 elements");
    if (mode == M_FIRST) tag_count[tag]++;
    if (hashing) sink.start(tn);
    pend.active = true;
    pend.nattr = 0;
    pend.row = -1;
    pend.id = id;
    pend.depth = depth;
    pend.tag = tag;
    if (wants(tag, id)) {
      if (!elem_code[tag]) elem_code[tag] = tree->tags.get(tn) + 1;
      pend.row = tree->push((uint16_t) (elem_code[tag] - 1), (uint8_t) depth);
      kid.push_back((int32_t) id);
      kparent.push_back((int32_t) parent_id);
      kend.push_back(-1);
      kctx.push_back(depth > 5 ? ctx_stack[5] : -1);
    }
  }
  void add_attr(const unsigned char* r) {
    int nm = rname(r);
    if (r[11] || nm <= 0 || (size_t) nm >= db.inf.attr.size()) refuse("the document uses XML namespaces, which the v1 "
                                                                       "format does not store");
    const std::string& an = db.inf.attr[nm];
    if (an.find(':') != std::string::npos) refuse("the document uses XML namespaces, which the v1 format does not store");
    if (pend.nattr == pend.attrs.size()) pend.attrs.emplace_back();
    auto& a = pend.attrs[pend.nattr++];
    a.first = nm;
    bool need = hashing || pend.row >= 0 || (an == "name" && pend.depth >= 2 && pend.depth <= 5 && ctx_on);
    if (need) db.value(ref40(r), true, a.second);
    else a.second.clear();
    if (hashing) sink.attr(an, a.second.data(), a.second.size());
  }
  // name, type, unit, year, vintage; the others as JSON in attribute order, then non-integer year and vintage
  void finish_attrs() {
    if (!pend.active) return;
    pend.active = false;
    const std::string* nm = nullptr;
    const std::string* type = nullptr;
    for (size_t k = 0; k < pend.nattr; k++) {
      const std::string& an = db.inf.attr[pend.attrs[k].first];
      if (an == "name") nm = &pend.attrs[k].second;
      else if (an == "type") type = &pend.attrs[k].second;
    }
    int d = pend.depth;
    if (d == 2) {
      cur_region = ((mode == M_FIRST || mode == M_GROUP) && pend.tag == region_tag && nm) ? regions.get(*nm) + 1 : 0;
    }
    if (mode == M_FIRST) {
      uint64_t key = ((uint64_t) pend.tag << 32) | (d >= 2 ? cur_region : 0);
      key_count[key]++;
      if (d == 2 && type && *type == "region" && nm) region_names.push_back(*nm);
    }
    if (mode == M_GROUP && pend.row >= 0) {
      uint64_t key = ((uint64_t) pend.tag << 32) | (d >= 2 ? cur_region : 0);
      if (!group_keys.count(key)) {
        pop_kept();
        pend.row = -1;
        if (!st.empty() && st.back().id == pend.id) st.back().row = -1;   // its open entry no longer has a row
      }
    }
    // context of an element at depth 2 to 5
    int32_t own_ctx = -1;
    if (ctx_on && d >= 2 && d <= 5) {
      Ctx c;
      c.parent = d > 2 ? ctx_stack[d - 1] : -1;
      c.id = (int32_t) pend.id;
      c.name = nm ? tree->vals.get(*nm) + 1 : 0;
      c.depth = (uint8_t) d;
      c.region = d == 2 && pend.tag == region_tag;
      own_ctx = (int32_t) ctxs.size();
      ctxs.push_back(c);
      ctx_stack[d] = own_ctx;
    }
    if (pend.row < 0) {
      if (mode == M_FIRST) note_year();
      return;
    }
    Tree& t = *tree;
    int64_t row = pend.row;
    if (own_ctx >= 0) kctx[row] = own_ctx;
    js.clear();
    ord.clear();
    const std::string* yr = nullptr;
    const std::string* vt = nullptr;
    uint32_t type_c = 0, unit_c = 0;
    int nother = 0;
    for (size_t k = 0; k < pend.nattr; k++) {
      const std::string& an = db.inf.attr[pend.attrs[k].first];
      const std::string& av = pend.attrs[k].second;
      if (k) ord.push_back(',');
      ord.append(an);
      if (an == "name") t.name[row] = t.vals.get(av) + 1;
      else if (an == "type") type_c = t.vals.get(av) + 1;
      else if (an == "unit") unit_c = t.vals.get(av) + 1;
      else if (an == "year") yr = &av;
      else if (an == "vintage") vt = &av;
      else {
        js.append(nother++ ? ", " : "{");
        json_str(js, an.data(), an.size());
        js.append(": ");
        json_str(js, av.data(), av.size());
      }
    }
    int iv;
    if (yr) {
      if (canon_int16(yr->data(), yr->size(), iv)) {
        t.year[row] = (int16_t) iv;
        t.flags[row] |= F_YEAR;
      } else {
        js.append(nother++ ? ", " : "{");
        js.append("\"year\": ");
        json_str(js, yr->data(), yr->size());
      }
    }
    int32_t vint = NA_INT32;
    if (vt) {
      if (canon_int16(vt->data(), vt->size(), iv)) vint = iv;
      else {
        js.append(nother++ ? ", " : "{");
        js.append("\"vintage\": ");
        json_str(js, vt->data(), vt->size());
      }
    }
    uint32_t other = 0;
    if (nother) { js.push_back('}'); other = t.others.get(js) + 1; }
    uint32_t order = pend.nattr ? t.orders.get(ord) + 1 : 0;
    t.aset[row] = t.aset_of(ASet{type_c, unit_c, other, order, vint});
    if (mode == M_FIRST) note_year();
  }
  // years of the whole document (from the first scan, kept or not)
  void note_year() {
    for (size_t k = 0; k < pend.nattr; k++) {
      if (db.inf.attr[pend.attrs[k].first] != "year") continue;
      const std::string& yv = pend.attrs[k].second;
      int iv;
      if (canon_int16(yv.data(), yv.size(), iv)) year_seen[iv + 32768] = 1;
    }
  }
  void set_text(int64_t row, int depth, int tag, const unsigned char* r) {
    bool first_mv = mode == M_FIRST && !mv_found && depth == 1 && db.inf.elem[tag] == "model-version";
    if (!hashing && row < 0 && !first_mv) return;
    db.value(ref40(r), false, v);
    if (hashing) sink.text(v.data(), v.size());
    double x;
    bool num = py_float(v.data(), v.size(), x);
    bool keep_text = !num;
    if (num) { py_repr(x, tmp); keep_text = tmp != v; }
    if (first_mv) { mv_found = true; mv_has = keep_text; mv_text = v; }
    if (row < 0) return;
    Tree& t = *tree;
    if (num) { t.value[row] = x; t.flags[row] |= F_VALUE; }
    if (keep_text) t.text[row] = t.texts.get(v) + 1;
  }
  void close_elem(const Open& o) {
    if (hashing) sink.end();
    if (o.row < 0) return;
    if (o.has_child) kend[o.row] = (int32_t) next_id;
    else if (mode == M_LOOKUP) {   // the lookup keeps only elements with children; a leaf is the last row
      if (kid.empty() || kid.back() != o.id) refuse("lookup rows out of order");
      pop_kept();
    }
  }
  void check_limit() {
    if (mode == M_FIRST && keep_all && (int64_t) kid.size() > limit) {   // too large to keep whole: count only
      keep_all = false;
      ctx_on = false;
      drop_kept();
      for (auto& o : hstack) o.row = -1;
      for (auto& o : st) o.row = -1;
      pend.row = -1;
    }
  }

  // ---- holders: elements whose children are read separately
  void holder_open(const Step& s) {
    int64_t p = s.a;
    unsigned char r[16];
    std::memcpy(r, db.tbl.at(p), 16);
    int64_t parent = -1;
    if (!hstack.empty()) { hstack.back().has_child = true; parent = hstack.back().id; }
    begin_elem(r, s.depth, parent);
    int64_t ae = attr_end(p), end = p + rsize(r);
    for (int64_t q = p + 1; q < ae; q++) {
      unsigned char a[16];
      std::memcpy(a, db.tbl.at(q), 16);
      add_attr(a);
    }
    finish_attrs();
    int64_t row = pend.row;
    if (ae < end) {
      unsigned char c[16];
      std::memcpy(c, db.tbl.at(ae), 16);
      if (rkind(c) == BX_TEXT) set_text(row, s.depth, pend.tag, c);
    }
    hstack.push_back(Open{p, end, false, false, row, pend.id, pend.tag});
  }
  void holder_close() {
    Open o = hstack.back();
    hstack.pop_back();
    close_elem(o);
  }

  // ---- a range of whole subtrees, read sequentially
  void scan(const Step& s) {
    st.clear();
    for (int64_t p = s.a; p < s.b; p++) {
      if ((p & 0xFFFFF) == 0) { Rcpp::checkUserInterrupt(); check_limit(); }
      const unsigned char* r = db.tbl.rec(p);
      int k = rkind(r);
      if (k != BX_ATTR) {
        finish_attrs();
        while (!st.empty() && st.back().end <= p) { Open o = st.back(); st.pop_back(); close_elem(o); }
      }
      if (k == BX_ELEM) {
        if (st.empty() && hstack.empty()) refuse("unexpected node structure");
        Open& par = st.empty() ? hstack.back() : st.back();
        if (p - rdist(r) != par.pre) refuse("unexpected node structure");
        par.has_child = true;
        int64_t parent = par.id;
        begin_elem(r, s.depth + (int) st.size(), parent);
        st.push_back(Open{p, p + rsize(r), false, false, pend.row, pend.id, pend.tag});
      } else if (k == BX_ATTR) {
        int64_t dd = rdist(r);   // stored in 5 bits: 31 means "31 or more"
        if (!pend.active || st.empty() || (dd < 31 && p - dd != st.back().pre)) refuse("unexpected attribute record");
        add_attr(r);
      } else if (k == BX_TEXT) {
        if (st.empty() || p - rdist(r) != st.back().pre) refuse("unexpected text record");
        Open& t = st.back();
        if (t.has_child || t.has_text) refuse("an element has text after a child element (mixed content is not "
                                              "stored by the v1 format)");
        t.has_text = true;
        set_text(t.row, s.depth + (int) st.size() - 1, t.tag, r);
      } else if (k == BX_COMM || k == BX_PI) {
        refuse("the document holds comments or processing instructions, which the v1 format does not store");
      } else {
        refuse("unexpected node kind in the document");
      }
    }
    finish_attrs();
    while (!st.empty()) {
      if (st.back().end > s.b) refuse("unexpected node structure");
      Open o = st.back();
      st.pop_back();
      close_elem(o);
    }
  }

  // One scan of the document in the given mode.
  void run(Mode m) {
    mode = m;
    hashing = m == M_FIRST || m == M_HASH;
    next_id = 0;
    hstack.clear();
    st.clear();
    pend = Pending();
    cur_region = 0;
    for (int d = 0; d < 6; d++) ctx_stack[d] = -1;
    if (m == M_FIRST) {
      tag_count.assign(db.inf.elem.size(), 0);
      key_count.clear();
      year_seen.assign(65536, 0);
      region_names.clear();
      regions = Dict();
      mv_found = false;
    }
    elem_code.assign(db.inf.elem.size(), 0);
    drop_kept();
    // room for the rows this scan keeps, reserved once: growing eight arrays by doubling in step would briefly need
    // twice their size
    int64_t want = m == M_FIRST && keep_all ? std::min<int64_t>(limit, (int64_t) (records() / 3.5 * 1.15) + 1024)
                 : m == M_GROUP ? reserve_rows
                 : m == M_LOOKUP ? (int64_t) ((lw_b - lw_a) * 0.35) + 1024 : 0;
    if (want > 0) reserve_kept(want);
    ctx_on = m == M_GROUP || (m == M_FIRST && keep_all);
    for (const Step& s : plan) {
      if (s.type == OPEN) holder_open(s);
      else if (s.type == CLOSE) holder_close();
      else scan(s);
      check_limit();
    }
    if (!hstack.empty()) refuse("unexpected node structure");
    if (hashing) {
      sha = sink.finish();
      bytes = sink.bytes();
      sink = XmlSink();
    }
    if (m == M_FIRST) { elements = next_id; first_done = true; }
    tree->n = (int64_t) kid.size();
    tree->filled = tree->n;
  }
};

// ---- Rows from the kept elements ------------------------------------------------------------------------------------

// Factor codes whose levels are only the strings a batch uses.
struct Levels {
  const Dict* d;
  std::vector<int32_t> local;   // dictionary code -> level number (1-based), 0 = not used yet
  std::vector<uint32_t> used;
  explicit Levels(const Dict* d_) : d(d_), local(d_->keys.size(), 0) {}
  int code(uint32_t c) {   // c = dictionary code + 1, 0 = missing
    if (!c) return NA_INTEGER;
    int32_t& l = local[c - 1];
    if (!l) { used.push_back(c - 1); l = (int32_t) used.size(); }
    return l;
  }
  SEXP levels() const {
    CharacterVector out(used.size());
    for (size_t i = 0; i < used.size(); i++) {
      const std::string& s = d->keys[used[i]];
      out[i] = Rf_mkCharLenCE(s.data(), (int) s.size(), CE_UTF8);
    }
    return out;
  }
};

SEXP as_factor(IntegerVector codes, const Levels& lv) {
  codes.attr("levels") = lv.levels();
  codes.attr("class") = "factor";
  return codes;
}

List as_frame(List cols, const std::vector<std::string>& names, R_xlen_t n) {
  CharacterVector nm(names.size());
  for (size_t i = 0; i < names.size(); i++) nm[i] = names[i];
  cols.attr("names") = nm;
  cols.attr("class") = "data.frame";
  cols.attr("row.names") = IntegerVector::create(NA_INTEGER, -(int) n);
  return cols;
}

// Emits the kept rows: node rows in (tag, region, id) order, lookup rows (elements with children) in id order.
class Emitter {
 public:
  DocReader* d = nullptr;
  int64_t n = 0;
  std::vector<int32_t> order;
  int64_t node_pos = 0, look_pos = 0;
  bool ready = false;

  // ancestors at depths 2..5 of a kept row (from its context chain)
  void chain(int64_t r, int32_t* aid, uint32_t* aname, uint32_t& region) const {
    for (int k = 0; k < 6; k++) { aid[k] = -1; aname[k] = 0; }
    region = 0;
    for (int32_t c = d->kctx[r]; c >= 0; c = d->ctxs[c].parent) {
      const Ctx& x = d->ctxs[c];
      aid[x.depth] = x.id;
      aname[x.depth] = x.name;
      if (x.depth == 2 && x.region) region = x.name;
    }
  }

  void prepare(DocReader& rd) {
    d = &rd;
    Tree& tr = *rd.tree;
    n = tr.n;
    node_pos = look_pos = 0;
    size_t T = tr.tags.keys.size();
    std::vector<uint32_t> ti(T);
    for (size_t i = 0; i < T; i++) ti[i] = (uint32_t) i;
    std::sort(ti.begin(), ti.end(), [&](uint32_t a, uint32_t b) { return tr.tags.keys[a] < tr.tags.keys[b]; });
    std::vector<int32_t> tag_rank(T);
    for (size_t i = 0; i < T; i++) tag_rank[ti[i]] = (int32_t) i;
    // regions of the kept rows, ranked in byte order with missing last (found with a seen-table, and recomputed per
    // row below rather than stored, to keep the peak low)
    std::vector<char> seen(tr.vals.keys.size() + 1, 0);
    std::vector<uint32_t> rn;
    int32_t aid[6];
    uint32_t aname[6];
    auto region_of = [&](int64_t r) -> uint32_t {
      uint32_t reg = 0;
      if (tr.depth[r] >= 2) chain(r, aid, aname, reg);
      return reg;
    };
    for (int64_t r = 0; r < n; r++) {
      uint32_t reg = region_of(r);
      if (reg && !seen[reg]) { seen[reg] = 1; rn.push_back(reg - 1); }
    }
    std::sort(rn.begin(), rn.end(), [&](uint32_t a, uint32_t b) { return tr.vals.keys[a] < tr.vals.keys[b]; });
    int32_t nreg = (int32_t) rn.size();
    std::vector<int32_t> rank(tr.vals.keys.size() + 1, nreg);
    for (size_t i = 0; i < rn.size(); i++) rank[rn[i] + 1] = (int32_t) i;
    std::vector<char>().swap(seen);
    auto key = [&](int64_t r) -> int64_t {
      return (int64_t) tag_rank[tr.tag[r]] * (nreg + 1) + rank[region_of(r)];
    };
    int64_t K = (int64_t) T * (nreg + 1);
    std::vector<int64_t> cnt(K + 1, 0);
    for (int64_t r = 0; r < n; r++) cnt[key(r) + 1]++;
    for (int64_t i = 0; i < K; i++) cnt[i + 1] += cnt[i];
    order.assign(n, 0);
    for (int64_t r = 0; r < n; r++) order[cnt[key(r)]++] = (int32_t) r;
    ready = true;
  }

  SEXP nodes(int64_t maxrows) {
    int64_t m = std::min<int64_t>(maxrows, n - node_pos);
    if (m <= 0) return R_NilValue;
    Tree& tr = *d->tree;
    Levels ltag(&tr.tags), lval(&tr.vals), loth(&tr.others), lord(&tr.orders), ltxt(&tr.texts);
    IntegerVector c_parent(m), c_depth(m), c_tag(m), c_name(m), c_type(m), c_year(m), c_vintage(m), c_unit(m),
        c_other(m), c_order(m), c_text(m), c_region(m), c_l3(m), c_l4(m), c_l5(m), c_id(m), c_end(m), c_d2(m),
        c_d3(m), c_d4(m), c_d5(m);
    NumericVector c_value(m);
    int32_t aid[6];
    uint32_t aname[6];
    uint32_t reg;
    for (int64_t i = 0; i < m; i++) {
      int64_t r = order[node_pos + i];
      int dp = tr.depth[r];
      chain(r, aid, aname, reg);
      const ASet* a = tr.aset[r] ? &tr.asets[tr.aset[r] - 1] : nullptr;
      c_parent[i] = d->kparent[r];
      c_depth[i] = dp;
      c_tag[i] = ltag.code(tr.tag[r] + 1);
      c_name[i] = lval.code(tr.name[r]);
      c_type[i] = lval.code(a ? a->type : 0);
      c_year[i] = (tr.flags[r] & F_YEAR) ? tr.year[r] : NA_INTEGER;
      c_vintage[i] = a && a->vintage != NA_INT32 ? a->vintage : NA_INTEGER;
      c_unit[i] = lval.code(a ? a->unit : 0);
      c_other[i] = loth.code(a ? a->other : 0);
      c_order[i] = lord.code(a ? a->order : 0);
      c_value[i] = (tr.flags[r] & F_VALUE) ? tr.value[r] : NA_REAL;
      c_text[i] = ltxt.code(tr.text[r]);
      c_region[i] = dp >= 2 ? lval.code(reg) : NA_INTEGER;
      c_l3[i] = dp >= 3 ? lval.code(aname[3]) : NA_INTEGER;
      c_l4[i] = dp >= 4 ? lval.code(aname[4]) : NA_INTEGER;
      c_l5[i] = dp >= 5 ? lval.code(aname[5]) : NA_INTEGER;
      c_id[i] = d->kid[r];
      c_end[i] = d->kend[r] >= 0 ? d->kend[r] : NA_INTEGER;
      c_d2[i] = dp > 2 ? aid[2] : -1;
      c_d3[i] = dp > 3 ? aid[3] : -1;
      c_d4[i] = dp > 4 ? aid[4] : -1;
      c_d5[i] = dp > 5 ? aid[5] : -1;
    }
    node_pos += m;
    List cols(22);
    cols[0] = c_parent; cols[1] = c_depth; cols[2] = as_factor(c_tag, ltag); cols[3] = as_factor(c_name, lval);
    cols[4] = as_factor(c_type, lval); cols[5] = c_year; cols[6] = c_vintage; cols[7] = as_factor(c_unit, lval);
    cols[8] = as_factor(c_other, loth); cols[9] = as_factor(c_order, lord); cols[10] = c_value;
    cols[11] = as_factor(c_text, ltxt); cols[12] = as_factor(c_region, lval); cols[13] = as_factor(c_l3, lval);
    cols[14] = as_factor(c_l4, lval); cols[15] = as_factor(c_l5, lval); cols[16] = c_id; cols[17] = c_end;
    cols[18] = c_d2; cols[19] = c_d3; cols[20] = c_d4; cols[21] = c_d5;
    static const std::vector<std::string> nm = {
        "parent", "depth", "tag", "name", "type", "year", "vintage", "unit", "other_attrs", "attr_order", "value",
        "text", "region", "level3", "level4", "level5", "id", "end_id", "d2_id", "d3_id", "d4_id", "d5_id"};
    return as_frame(cols, nm, m);
  }

  SEXP lookup(int64_t maxrows) {
    std::vector<int64_t> rows;
    while (look_pos < n && (int64_t) rows.size() < maxrows) {
      if (d->kend[look_pos] >= 0) rows.push_back(look_pos);
      look_pos++;
    }
    if (rows.empty()) return R_NilValue;
    Tree& tr = *d->tree;
    R_xlen_t m = (R_xlen_t) rows.size();
    Levels ltag(&tr.tags), lval(&tr.vals), loth(&tr.others), ltxt(&tr.texts);
    IntegerVector c_id(m), c_parent(m), c_tag(m), c_type(m), c_name(m), c_year(m), c_vintage(m), c_unit(m),
        c_other(m), c_text(m);
    NumericVector c_value(m);
    for (R_xlen_t i = 0; i < m; i++) {
      int64_t r = rows[i];
      const ASet* a = tr.aset[r] ? &tr.asets[tr.aset[r] - 1] : nullptr;
      c_id[i] = d->kid[r];
      c_parent[i] = d->kparent[r];
      c_tag[i] = ltag.code(tr.tag[r] + 1);
      c_type[i] = lval.code(a ? a->type : 0);
      c_name[i] = lval.code(tr.name[r]);
      c_year[i] = (tr.flags[r] & F_YEAR) ? tr.year[r] : NA_INTEGER;
      c_vintage[i] = a && a->vintage != NA_INT32 ? a->vintage : NA_INTEGER;
      c_unit[i] = lval.code(a ? a->unit : 0);
      c_other[i] = loth.code(a ? a->other : 0);
      c_value[i] = (tr.flags[r] & F_VALUE) ? tr.value[r] : NA_REAL;
      c_text[i] = ltxt.code(tr.text[r]);
    }
    List cols(11);
    cols[0] = c_id; cols[1] = c_parent; cols[2] = as_factor(c_tag, ltag); cols[3] = as_factor(c_type, lval);
    cols[4] = as_factor(c_name, lval); cols[5] = c_year; cols[6] = c_vintage; cols[7] = as_factor(c_unit, lval);
    cols[8] = as_factor(c_other, loth); cols[9] = c_value; cols[10] = as_factor(c_text, ltxt);
    static const std::vector<std::string> nm = {"id", "parent", "tag", "type", "name", "year", "vintage", "unit",
                                                "other_attrs", "value", "text"};
    return as_frame(cols, nm, m);
  }
};

struct Session {
  DocReader reader;
  Emitter emit;
  std::vector<std::vector<uint64_t>> groups;   // keys of each group, from .basex_read_groups()
  std::vector<int64_t> group_rows;
};

SEXP tag_levels(const Inf& inf) {
  CharacterVector v(inf.elem.size() - 1);
  for (size_t i = 1; i < inf.elem.size(); i++)
    v[i - 1] = Rf_mkCharLenCE(inf.elem[i].data(), (int) inf.elem[i].size(), CE_UTF8);
  return v;
}

}  // namespace

// ---- R entry points --------------------------------------------------------------------------------------------------

// Metadata of a BaseX database folder: meta fields, name tables, documents and the files' state.
// [[Rcpp::export(.basex_read_info)]]
List basex_read_info(std::string folder) {
  try {
    Inf inf = read_inf(folder);
    int64_t pages;
    bool regular;
    read_tbli(folder, pages, regular);
    CharacterVector mk(inf.meta.size()), mv(inf.meta.size());
    for (size_t i = 0; i < inf.meta.size(); i++) {
      mk[i] = inf.meta[i].first;
      mv[i] = Rf_mkCharLenCE(inf.meta[i].second.data(), (int) inf.meta[i].second.size(), CE_UTF8);
    }
    mv.attr("names") = mk;
    NumericVector docs(inf.docs.begin(), inf.docs.end());
    return List::create(_["meta"] = mv, _["elem"] = tag_levels(inf),
                        _["n_attr"] = (int) inf.attr.size() - 1, _["docs"] = docs, _["has_docs"] = inf.has_docs,
                        _["tbli_regular"] = regular, _["tbli_pages"] = (double) pages);
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// One row per document: position, record range, document name, root tag and the root's name and date attributes.
// [[Rcpp::export(.basex_read_docs)]]
DataFrame basex_read_docs(std::string folder) {
  try {
    Db db;
    db.open(folder);
    size_t n = db.inf.docs.size();
    NumericVector pre(n), size(n);
    CharacterVector doc(n), root(n), name(n), date(n);
    std::string v;
    for (size_t i = 0; i < n; i++) {
      int64_t p = db.inf.docs[i];
      unsigned char r[16];
      std::memcpy(r, db.tbl.at(p), 16);
      if (rkind(r) != BX_DOC) refuse("DOCS lists a position that is not a document node");
      pre[i] = (double) p;
      size[i] = (double) rsize(r);
      db.value(ref40(r), false, v);
      doc[i] = Rf_mkCharLenCE(v.data(), (int) v.size(), CE_UTF8);
      root[i] = NA_STRING;
      name[i] = NA_STRING;
      date[i] = NA_STRING;
      if (rsize(r) > 1) {
        unsigned char e[16];
        std::memcpy(e, db.tbl.at(p + 1), 16);
        if (rkind(e) == BX_ELEM) {
          int k = rname(e);
          if (k > 0 && (size_t) k < db.inf.elem.size()) root[i] = Rf_mkCharCE(db.inf.elem[k].c_str(), CE_UTF8);
          int64_t asize = e[0] >> 3;
          for (int64_t q = p + 2; q < p + 1 + rsize(e) && (asize >= 31 || q < p + 1 + asize); q++) {
            unsigned char a[16];
            std::memcpy(a, db.tbl.at(q), 16);
            if (rkind(a) != BX_ATTR) break;
            int an = rname(a);
            if (an <= 0 || (size_t) an >= db.inf.attr.size()) continue;
            if (db.inf.attr[an] == "name" || db.inf.attr[an] == "date") {
              db.value(ref40(a), true, v);
              SEXP s = Rf_mkCharLenCE(v.data(), (int) v.size(), CE_UTF8);
              if (db.inf.attr[an] == "name") name[i] = s; else date[i] = s;
            }
          }
        }
      }
    }
    return DataFrame::create(_["pre"] = pre, _["size"] = size, _["document"] = doc, _["root"] = root,
                             _["name"] = name, _["date"] = date, _["stringsAsFactors"] = false);
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// Open one document for scanning.
// [[Rcpp::export(.basex_read_open)]]
SEXP basex_read_open(std::string folder, double doc_pre, double cap = 16e6) {
  try {
    std::unique_ptr<Session> s(new Session());
    s->reader.open(folder, (int64_t) doc_pre, cap);
    XPtr<Session> xp(s.release(), true);
    return xp;
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// One scan of the document.
// "first": serialization hash, rows per tag and per (tag, region), and the dataset facts; every element is kept when
//   `a` > 0 and the document has at most `a` elements (kept_all = TRUE).
// "group": keeps the rows of group `a` from .basex_read_groups(). "lookup": keeps the elements with children whose
//   id is in [a, b). "hash": the serialization hash only (a database read back).
// [[Rcpp::export(.basex_read_scan)]]
List basex_read_scan(SEXP xp_, std::string mode, double a = 0, double b = 0) {
  XPtr<Session> s(xp_);
  try {
    DocReader& d = s->reader;
    s->emit.ready = false;
    if (mode == "first") {
      d.limit = (int64_t) a;
      d.keep_all = a > 0;
      d.run(M_FIRST);
      NumericVector counts(d.tag_count.begin() + 1, d.tag_count.end());
      counts.attr("names") = tag_levels(d.db.inf);
      std::vector<int> years;
      for (int y = 0; y < 65536; y++) if (d.year_seen[y]) years.push_back(y - 32768);
      std::vector<std::string> rg = d.region_names;
      std::sort(rg.begin(), rg.end());
      rg.erase(std::unique(rg.begin(), rg.end()), rg.end());
      CharacterVector regions(rg.size());
      for (size_t i = 0; i < rg.size(); i++) regions[i] = String(rg[i], CE_UTF8);
      CharacterVector mv(1);
      mv[0] = d.mv_has ? (SEXP) Rf_mkCharLenCE(d.mv_text.data(), (int) d.mv_text.size(), CE_UTF8) : NA_STRING;
      return List::create(_["sha256"] = d.sha, _["bytes"] = (double) d.bytes, _["elements"] = (double) d.elements,
                          _["document"] = String(d.doc_name, CE_UTF8), _["tag_counts"] = counts,
                          _["kept_all"] = d.keep_all, _["years"] = IntegerVector(years.begin(), years.end()),
                          _["regions"] = regions, _["model_version"] = mv);
    }
    if (!d.first_done && mode != "hash") refuse("the first scan has not run");
    if (mode == "group") {
      size_t g = (size_t) a;
      if (g >= s->groups.size()) refuse("no such group");
      d.group_tag.assign(d.db.inf.elem.size(), 0);
      d.group_keys.clear();
      for (uint64_t k : s->groups[g]) {
        d.group_keys[k] = 1;
        d.group_tag[(size_t) (k >> 32)] = 1;
      }
      d.reserve_rows = s->group_rows[g];
      d.run(M_GROUP);
    } else if (mode == "lookup") {
      d.lw_a = (int64_t) a;
      d.lw_b = (int64_t) b;
      d.run(M_LOOKUP);
    } else if (mode == "hash") {
      d.run(M_HASH);
      return List::create(_["sha256"] = d.sha, _["bytes"] = (double) d.bytes, _["elements"] = (double) d.next_id);
    } else {
      refuse("unknown scan mode " + mode);
    }
    return List::create(_["rows"] = (double) d.tree->n);
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// Groups of (tag, region) keys in the node file's order (tag, then region in byte order with missing last), each of
// at most `max_rows` rows unless one key alone is larger. Returns one row per group: first and last key, rows.
// [[Rcpp::export(.basex_read_groups)]]
DataFrame basex_read_groups(SEXP xp_, double max_rows) {
  XPtr<Session> s(xp_);
  try {
    DocReader& d = s->reader;
    if (!d.first_done) refuse("the first scan has not run");
    std::vector<std::pair<uint64_t, int64_t>> keys(d.key_count.begin(), d.key_count.end());
    auto rname_of = [&](uint64_t k) -> const std::string* {
      uint32_t rc = (uint32_t) (k & 0xFFFFFFFFULL);
      return rc ? &d.regions.keys[rc - 1] : nullptr;
    };
    std::sort(keys.begin(), keys.end(), [&](const std::pair<uint64_t, int64_t>& x, const std::pair<uint64_t, int64_t>& y) {
      const std::string& tx = d.db.inf.elem[x.first >> 32];
      const std::string& ty = d.db.inf.elem[y.first >> 32];
      if (tx != ty) return tx < ty;
      const std::string* rx = rname_of(x.first);
      const std::string* ry = rname_of(y.first);
      if (!rx || !ry) return rx != nullptr && ry == nullptr;   // missing region last
      return *rx < *ry;
    });
    s->groups.clear();
    std::vector<int64_t> rows;
    std::vector<std::string> first, last;
    // balanced groups: as few as max_rows allows, of about equal size
    int64_t total = 0;
    for (auto& k : keys) total += k.second;
    int64_t ngroups = std::max<int64_t>(1, (int64_t) std::ceil((double) total / max_rows));
    int64_t target = (total + ngroups - 1) / ngroups;
    int64_t cur = 0;
    for (auto& k : keys) {
      if (s->groups.empty() || (cur > 0 && cur + k.second > target)) {
        s->groups.emplace_back();
        rows.push_back(0);
        cur = 0;
      }
      s->groups.back().push_back(k.first);
      cur += k.second;
      rows.back() = cur;
    }
    s->group_rows = rows;
    for (auto& g : s->groups) {
      auto lab = [&](uint64_t k) {
        const std::string* r = rname_of(k);
        return d.db.inf.elem[k >> 32] + "/" + (r ? *r : std::string("-"));
      };
      first.push_back(lab(g.front()));
      last.push_back(lab(g.back()));
    }
    return DataFrame::create(_["first"] = first, _["last"] = last, _["rows"] = NumericVector(rows.begin(), rows.end()),
                             _["stringsAsFactors"] = false);
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// The next batch of node-file rows of the kept elements, in (tag, region, id) order, or NULL.
// [[Rcpp::export(.basex_read_nodes)]]
SEXP basex_read_nodes(SEXP xp_, double max_rows = 1048576) {
  XPtr<Session> s(xp_);
  try {
    if (!s->reader.tree) refuse("no scan has kept rows");
    if (!s->emit.ready) s->emit.prepare(s->reader);
    return s->emit.nodes((int64_t) max_rows);
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// The next batch of lookup rows (kept elements with child elements) in id order, or NULL.
// [[Rcpp::export(.basex_read_lookup)]]
SEXP basex_read_lookup(SEXP xp_, double max_rows = 1048576) {
  XPtr<Session> s(xp_);
  try {
    if (!s->reader.tree) refuse("no scan has kept rows");
    if (!s->emit.ready) s->emit.prepare(s->reader);
    return s->emit.lookup((int64_t) max_rows);
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// Close the files and free the kept rows now (instead of when R collects the object).
// [[Rcpp::export(.basex_read_close)]]
void basex_read_close(SEXP xp_) {
  XPtr<Session> s(xp_);
  s.release();
}

// Whether another process has the file open for writing (Windows: a sharing or lock violation when opening it with
// read sharing only; elsewhere: a conflicting fcntl write lock).
// [[Rcpp::export(.basex_read_in_use)]]
bool basex_read_in_use(std::string path) {
#ifdef _WIN32
  int n = MultiByteToWideChar(CP_UTF8, 0, path.c_str(), -1, nullptr, 0);
  std::wstring w((size_t) n, L'\0');
  MultiByteToWideChar(CP_UTF8, 0, path.c_str(), -1, &w[0], n);
  HANDLE h = CreateFileW(w.c_str(), GENERIC_READ, FILE_SHARE_READ, nullptr, OPEN_EXISTING, FILE_ATTRIBUTE_NORMAL,
                         nullptr);
  if (h == INVALID_HANDLE_VALUE) {
    DWORD e = GetLastError();
    return e == ERROR_SHARING_VIOLATION || e == ERROR_LOCK_VIOLATION;
  }
  CloseHandle(h);
  return false;
#else
  int fd = ::open(path.c_str(), O_RDONLY);
  if (fd < 0) return false;
  struct flock fl;
  std::memset(&fl, 0, sizeof fl);
  fl.l_type = F_RDLCK;
  fl.l_whence = SEEK_SET;
  fl.l_start = 0;
  fl.l_len = 0;
  bool busy = fcntl(fd, F_GETLK, &fl) == 0 && fl.l_type != F_UNLCK;
  ::close(fd);
  return busy;
#endif
}

// Python float text rules, exposed for the tests: value = float(text), and whether repr(value) equals the text.
// [[Rcpp::export(.basex_read_pyfloat)]]
List basex_read_pyfloat(CharacterVector x) {
  R_xlen_t n = x.size();
  NumericVector val(n);
  CharacterVector rep(n);
  std::string s;
  for (R_xlen_t i = 0; i < n; i++) {
    if (CharacterVector::is_na(x[i])) { val[i] = NA_REAL; rep[i] = NA_STRING; continue; }
    const char* c = CHAR(STRING_ELT(x, i));
    double v;
    if (py_float(c, std::strlen(c), v)) {
      val[i] = v;
      py_repr(v, s);
      rep[i] = s;
    } else {
      val[i] = NA_REAL;
      rep[i] = NA_STRING;
    }
  }
  return List::create(_["value"] = val, _["repr"] = rep);
}

// SHA-256 of each string's UTF-8 bytes, and of a file's bytes.
// [[Rcpp::export(.basex_read_sha256)]]
CharacterVector basex_read_sha256(CharacterVector x) {
  CharacterVector out(x.size());
  for (R_xlen_t i = 0; i < x.size(); i++) {
    if (CharacterVector::is_na(x[i])) { out[i] = NA_STRING; continue; }
    const char* c = Rf_translateCharUTF8(STRING_ELT(x, i));
    Sha256 h;
    h.update(c, std::strlen(c));
    out[i] = h.hex();
  }
  return out;
}

// [[Rcpp::export(.basex_read_sha256_file)]]
std::string basex_read_sha256_file(std::string path) {
  std::FILE* f = std::fopen(path.c_str(), "rb");
  if (!f) stop("cannot open " + path);
  Sha256 h;
  std::vector<unsigned char> b(1 << 20);
  size_t n;
  while ((n = std::fread(b.data(), 1, b.size(), f)) > 0) h.update(b.data(), n);
  std::fclose(f);
  return h.hex();
}

