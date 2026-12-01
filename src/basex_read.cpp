// BaseX 9.x (STORAGE 9.0.1) reader: opens a database folder read-only, lists its documents, and reads one scenario
// document in order (holder elements one by one, every region or other subtree as one sequential range) into the
// compact id-ordered tree of basex.h, while streaming the serialization into SHA-256. The gcam-compact-nodes-v1
// rows are then emitted from the tree in batches, already in the node file's (tag, region, id) order, and the
// lookup rows in id order. Ported from the research prototypes bxscan.cpp and bxread.py
// (not included here), which follow the BaseX 9.5 sources.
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

enum StepType { OPEN = 0, RANGE = 1, CLOSE = 2 };
struct Step {
  int type;
  int64_t a, b;   // OPEN/CLOSE: a = pre; RANGE: [a, b)
  int depth;      // depth of the holder, or of the range's root elements
};

struct Pending {   // the element whose attribute records are being read
  bool active = false;
  int64_t row = -1;
  std::vector<std::pair<int, std::string>> attrs;
  size_t nattr = 0;
};

struct Open {
  int64_t pre, end;
  bool has_child, has_text;
  int64_t row;
};

class DocReader {
 public:
  Db db;
  int64_t doc_pre = 0, doc_end = 0;
  std::string doc_name;
  std::vector<Step> plan;
  int64_t next_id = 0;
  XmlSink sink;
  std::unique_ptr<Tree> tree;   // null when only the serialization is hashed
  std::vector<Open> hstack, st;
  std::vector<int64_t> tag_count;
  std::vector<uint32_t> elem_code;   // element name id -> tree tag code + 1
  int64_t cap = 16000000;
  Pending pend;
  std::string v, tmp, js, ord;
  bool done = false;
  std::string sha;
  uint64_t bytes = 0;

  void open(const std::string& folder, int64_t dpre, bool build_tree, double cap_records) {
    db.open(folder);
    if (build_tree) tree.reset(new Tree());
    cap = (int64_t) cap_records;
    doc_pre = dpre;
    const unsigned char* r = db.tbl.at(dpre);
    if (rkind(r) != BX_DOC) refuse("no document node at the given position");
    doc_end = dpre + rsize(r);
    uint64_t ref = ref40(r);
    db.value(ref, false, doc_name);
    tag_count.assign(db.inf.elem.size(), 0);
    elem_code.assign(db.inf.elem.size(), 0);
    int64_t root = dpre + 1;
    if (root >= doc_end) refuse("the document is empty");
    const unsigned char* rr = db.tbl.at(root);
    if (rkind(rr) != BX_ELEM) refuse("the first node of the document is not an element (comments and processing "
                                     "instructions are not stored by the v1 format)");
    if (root + rsize(rr) != doc_end) refuse("the document has more than one top-level node");
    plan_holder(root, 0);
    coalesce();
  }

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

  // ---- elements
  void begin_elem(const unsigned char* r, int depth) {
    int tag = rname(r);
    if ((r[1] >> 7) || r[3]) refuse("the document uses XML namespaces, which the v1 format does not store");
    if (tag <= 0 || (size_t) tag >= db.inf.elem.size()) refuse("unknown element name id");
    const std::string& tn = db.inf.elem[tag];
    if (tn.find(':') != std::string::npos) refuse("the document uses XML namespaces, which the v1 format does not store");
    if (depth > 255) refuse("the document is deeper than 255 levels");
    next_id++;
    if (next_id > 2147483647LL) refuse("the document has more than 2^31 elements");
    tag_count[tag]++;
    sink.start(tn);
    pend.active = true;
    pend.nattr = 0;
    pend.row = -1;
    if (tree) {
      if (!elem_code[tag]) elem_code[tag] = tree->tags.get(tn) + 1;
      pend.row = tree->push((uint16_t) (elem_code[tag] - 1), (uint8_t) depth);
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
    db.value(ref40(r), true, a.second);
    sink.attr(an, a.second.data(), a.second.size());
  }
  // name, type, unit, year, vintage; the others as JSON in attribute order, then non-integer year and vintage
  void finish_attrs() {
    if (!pend.active) return;
    pend.active = false;
    if (pend.row < 0) return;
    Tree& t = *tree;
    int64_t row = pend.row;
    js.clear();
    ord.clear();
    const std::string* yr = nullptr;
    const std::string* vt = nullptr;
    uint32_t type = 0, unit = 0;
    int nother = 0;
    for (size_t k = 0; k < pend.nattr; k++) {
      const std::string& an = db.inf.attr[pend.attrs[k].first];
      const std::string& av = pend.attrs[k].second;
      if (k) ord.push_back(',');
      ord.append(an);
      if (an == "name") t.name[row] = t.vals.get(av) + 1;
      else if (an == "type") type = t.vals.get(av) + 1;
      else if (an == "unit") unit = t.vals.get(av) + 1;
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
    t.aset[row] = t.aset_of(ASet{type, unit, other, order, vint});
  }
  void set_text(int64_t row, const unsigned char* r) {
    db.value(ref40(r), false, v);
    sink.text(v.data(), v.size());
    if (row < 0) return;
    Tree& t = *tree;
    double x;
    if (py_float(v.data(), v.size(), x)) {
      t.value[row] = x;
      t.flags[row] |= F_VALUE;
      py_repr(x, tmp);
      if (tmp != v) t.text[row] = t.texts.get(v) + 1;
    } else {
      t.text[row] = t.texts.get(v) + 1;
    }
  }

  // ---- holders: elements whose children are read separately
  void holder_open(const Step& s) {
    int64_t p = s.a;
    unsigned char r[16];
    std::memcpy(r, db.tbl.at(p), 16);
    if (!hstack.empty()) hstack.back().has_child = true;
    begin_elem(r, s.depth);
    int64_t row = pend.row;
    int64_t ae = attr_end(p), end = p + rsize(r);
    for (int64_t q = p + 1; q < ae; q++) {
      unsigned char a[16];
      std::memcpy(a, db.tbl.at(q), 16);
      add_attr(a);
    }
    finish_attrs();
    if (ae < end) {
      unsigned char c[16];
      std::memcpy(c, db.tbl.at(ae), 16);
      if (rkind(c) == BX_TEXT) set_text(row, c);
    }
    hstack.push_back(Open{p, end, false, false, row});
  }
  void holder_close() {
    hstack.pop_back();
    sink.end();
  }

  // ---- a range of whole subtrees, read sequentially
  void scan(const Step& s) {
    st.clear();
    for (int64_t p = s.a; p < s.b; p++) {
      if ((p & 0xFFFFF) == 0) Rcpp::checkUserInterrupt();
      const unsigned char* r = db.tbl.rec(p);
      int k = rkind(r);
      if (k != BX_ATTR) {
        finish_attrs();
        while (!st.empty() && st.back().end <= p) { st.pop_back(); sink.end(); }
      }
      if (k == BX_ELEM) {
        if (st.empty() && hstack.empty()) refuse("unexpected node structure");
        Open& par = st.empty() ? hstack.back() : st.back();
        if (p - rdist(r) != par.pre) refuse("unexpected node structure");
        par.has_child = true;
        begin_elem(r, s.depth + (int) st.size());
        st.push_back(Open{p, p + rsize(r), false, false, pend.row});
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
        set_text(t.row, r);
      } else if (k == BX_COMM || k == BX_PI) {
        refuse("the document holds comments or processing instructions, which the v1 format does not store");
      } else {
        refuse("unexpected node kind in the document");
      }
    }
    finish_attrs();
    while (!st.empty()) {
      if (st.back().end > s.b) refuse("unexpected node structure");
      st.pop_back();
      sink.end();
    }
  }

  void run() {
    for (const Step& s : plan) {
      if (s.type == OPEN) holder_open(s);
      else if (s.type == CLOSE) holder_close();
      else scan(s);
    }
    if (!hstack.empty()) refuse("unexpected node structure");
    sha = sink.finish();
    bytes = sink.bytes();
    done = true;
  }
};

// ---- Rows from the tree ---------------------------------------------------------------------------------------------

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

class Emitter {
 public:
  Tree* t = nullptr;
  int64_t n = 0;
  std::vector<int32_t> parent, end, order;
  int32_t region_tag = -1, nregion = 0;
  std::vector<int32_t> region_rank;   // per vals code
  int64_t node_pos = 0, look_pos = 0;

  int64_t anc2(int64_t k) const {   // the ancestor (or self) at depth 2
    while (t->depth[k] > 2) k = parent[k];
    return k;
  }
  int32_t rrank(int64_t k) const {
    if (t->depth[k] < 2) return nregion;
    int64_t a = anc2(k);
    if (t->tag[a] != region_tag || !t->name[a]) return nregion;
    return region_rank[t->name[a] - 1];
  }

  void prepare(Tree& tr) {
    t = &tr;
    n = tr.n;
    parent.assign(n, -1);
    end.assign(n, 0);
    std::vector<int32_t> stk;
    for (int64_t k = 0; k < n; k++) {
      size_t d = tr.depth[k];
      if (d > stk.size() || (k > 0 && d == 0)) refuse("node depths do not describe one document in id order");
      while (stk.size() > d) { end[stk.back()] = (int32_t) k; stk.pop_back(); }
      parent[k] = d ? stk[d - 1] : -1;
      stk.push_back((int32_t) k);
    }
    while (!stk.empty()) { end[stk.back()] = (int32_t) n; stk.pop_back(); }
    // tags and regions in byte order (std::string compares bytes as unsigned char)
    size_t T = tr.tags.keys.size();
    std::vector<uint32_t> ti(T);
    for (size_t i = 0; i < T; i++) ti[i] = (uint32_t) i;
    std::sort(ti.begin(), ti.end(), [&](uint32_t a, uint32_t b) { return tr.tags.keys[a] < tr.tags.keys[b]; });
    std::vector<int32_t> tag_rank(T);
    for (size_t i = 0; i < T; i++) tag_rank[ti[i]] = (int32_t) i;
    auto it = tr.tags.map.find("region");
    region_tag = it == tr.tags.map.end() ? -1 : (int32_t) it->second;
    std::vector<uint32_t> rn;
    for (int64_t k = 0; k < n; k++)
      if (tr.depth[k] == 2 && (int32_t) tr.tag[k] == region_tag && tr.name[k]) rn.push_back(tr.name[k] - 1);
    std::sort(rn.begin(), rn.end());
    rn.erase(std::unique(rn.begin(), rn.end()), rn.end());
    std::sort(rn.begin(), rn.end(), [&](uint32_t a, uint32_t b) { return tr.vals.keys[a] < tr.vals.keys[b]; });
    region_rank.assign(tr.vals.keys.size(), 0);
    for (size_t i = 0; i < rn.size(); i++) region_rank[rn[i]] = (int32_t) i;
    nregion = (int32_t) rn.size();
    // counting sort by (tag, region with missing last); ids stay ascending within each key
    int64_t K = (int64_t) T * (nregion + 1);
    std::vector<int64_t> cnt(K + 1, 0);
    for (int64_t k = 0; k < n; k++) cnt[(int64_t) tag_rank[tr.tag[k]] * (nregion + 1) + rrank(k) + 1]++;
    for (int64_t i = 0; i < K; i++) cnt[i + 1] += cnt[i];
    order.assign(n, 0);
    for (int64_t k = 0; k < n; k++) order[cnt[(int64_t) tag_rank[tr.tag[k]] * (nregion + 1) + rrank(k)]++] = (int32_t) k;
  }

  bool has_child(int64_t k) const { return k + 1 < n && t->depth[k + 1] > t->depth[k]; }

  // The next batch of node-file rows, in (tag, region, id) order; NULL when done.
  SEXP nodes(int64_t maxrows) {
    int64_t m = std::min<int64_t>(maxrows, n - node_pos);
    if (m <= 0) return R_NilValue;
    Tree& tr = *t;
    Levels ltag(&tr.tags), lval(&tr.vals), loth(&tr.others), lord(&tr.orders), ltxt(&tr.texts);
    IntegerVector c_parent(m), c_depth(m), c_tag(m), c_name(m), c_type(m), c_year(m), c_vintage(m), c_unit(m),
        c_other(m), c_order(m), c_text(m), c_region(m), c_l3(m), c_l4(m), c_l5(m), c_id(m), c_end(m), c_d2(m),
        c_d3(m), c_d4(m), c_d5(m);
    NumericVector c_value(m);
    for (int64_t i = 0; i < m; i++) {
      int64_t k = order[node_pos + i];
      int d = tr.depth[k];
      int64_t anc[6] = {-1, -1, -1, -1, -1, -1};
      for (int64_t x = k;;) {
        int dx = tr.depth[x];
        if (dx <= 5) anc[dx] = x;
        if (dx <= 2) break;
        x = parent[x];
      }
      const ASet* a = tr.aset[k] ? &tr.asets[tr.aset[k] - 1] : nullptr;
      c_parent[i] = parent[k];
      c_depth[i] = d;
      c_tag[i] = ltag.code(tr.tag[k] + 1);
      c_name[i] = lval.code(tr.name[k]);
      c_type[i] = lval.code(a ? a->type : 0);
      c_year[i] = (tr.flags[k] & F_YEAR) ? tr.year[k] : NA_INTEGER;
      c_vintage[i] = a && a->vintage != NA_INT32 ? a->vintage : NA_INTEGER;
      c_unit[i] = lval.code(a ? a->unit : 0);
      c_other[i] = loth.code(a ? a->other : 0);
      c_order[i] = lord.code(a ? a->order : 0);
      c_value[i] = (tr.flags[k] & F_VALUE) ? tr.value[k] : NA_REAL;
      c_text[i] = ltxt.code(tr.text[k]);
      c_region[i] = d >= 2 && (int32_t) tr.tag[anc[2]] == region_tag ? lval.code(tr.name[anc[2]]) : NA_INTEGER;
      c_l3[i] = d >= 3 ? lval.code(tr.name[anc[3]]) : NA_INTEGER;
      c_l4[i] = d >= 4 ? lval.code(tr.name[anc[4]]) : NA_INTEGER;
      c_l5[i] = d >= 5 ? lval.code(tr.name[anc[5]]) : NA_INTEGER;
      c_id[i] = (int) k;
      c_end[i] = has_child(k) ? end[k] : NA_INTEGER;
      c_d2[i] = d > 2 ? (int) anc[2] : -1;
      c_d3[i] = d > 3 ? (int) anc[3] : -1;
      c_d4[i] = d > 4 ? (int) anc[4] : -1;
      c_d5[i] = d > 5 ? (int) anc[5] : -1;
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

  // The next batch of lookup rows (elements with child elements) in id order; NULL when done.
  SEXP lookup(int64_t maxrows) {
    std::vector<int64_t> ids;
    while (look_pos < n && (int64_t) ids.size() < maxrows) {
      if (has_child(look_pos)) ids.push_back(look_pos);
      look_pos++;
    }
    if (ids.empty()) return R_NilValue;
    Tree& tr = *t;
    R_xlen_t m = (R_xlen_t) ids.size();
    Levels ltag(&tr.tags), lval(&tr.vals), loth(&tr.others), ltxt(&tr.texts);
    IntegerVector c_id(m), c_parent(m), c_tag(m), c_type(m), c_name(m), c_year(m), c_vintage(m), c_unit(m),
        c_other(m), c_text(m);
    NumericVector c_value(m);
    for (R_xlen_t i = 0; i < m; i++) {
      int64_t k = ids[i];
      const ASet* a = tr.aset[k] ? &tr.asets[tr.aset[k] - 1] : nullptr;
      c_id[i] = (int) k;
      c_parent[i] = parent[k];
      c_tag[i] = ltag.code(tr.tag[k] + 1);
      c_type[i] = lval.code(a ? a->type : 0);
      c_name[i] = lval.code(tr.name[k]);
      c_year[i] = (tr.flags[k] & F_YEAR) ? tr.year[k] : NA_INTEGER;
      c_vintage[i] = a && a->vintage != NA_INT32 ? a->vintage : NA_INTEGER;
      c_unit[i] = lval.code(a ? a->unit : 0);
      c_other[i] = loth.code(a ? a->other : 0);
      c_value[i] = (tr.flags[k] & F_VALUE) ? tr.value[k] : NA_REAL;
      c_text[i] = ltxt.code(tr.text[k]);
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

// Open one document. `tree = FALSE` only streams the serialization (for hashing a database read back).
// [[Rcpp::export(.basex_read_open)]]
SEXP basex_read_open(std::string folder, double doc_pre, bool tree = true, double cap = 16e6) {
  try {
    std::unique_ptr<Session> s(new Session());
    s->reader.open(folder, (int64_t) doc_pre, tree, cap);
    XPtr<Session> xp(s.release(), true);
    return xp;
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// Read the whole document. Returns the serialization hash and size, the element count and rows per tag, and (with
// a tree) the dataset facts: years, region names (depth 2, type "region") and the model-version text.
// [[Rcpp::export(.basex_read_run)]]
List basex_read_run(SEXP xp_) {
  XPtr<Session> s(xp_);
  try {
    DocReader& d = s->reader;
    if (!d.done) d.run();
    NumericVector counts(d.tag_count.begin() + 1, d.tag_count.end());
    counts.attr("names") = tag_levels(d.db.inf);
    List out = List::create(_["sha256"] = d.sha, _["bytes"] = (double) d.bytes, _["elements"] = (double) d.next_id,
                            _["document"] = String(d.doc_name, CE_UTF8), _["tag_counts"] = counts);
    if (d.tree) {
      Tree& t = *d.tree;
      std::vector<int> years;
      std::vector<std::string> regions;
      std::vector<char> seen(65536, 0);
      auto rt = t.vals.map.find("region");
      uint32_t region_type = rt == t.vals.map.end() ? 0 : rt->second + 1;
      CharacterVector mv(1);
      mv[0] = NA_STRING;
      bool mv_found = false;
      auto mt = t.tags.map.find("model-version");
      for (int64_t k = 0; k < t.n; k++) {
        if (t.flags[k] & F_YEAR) {
          int y = t.year[k];
          if (!seen[y + 32768]) { seen[y + 32768] = 1; years.push_back(y); }
        }
        if (t.depth[k] == 2 && region_type && t.aset[k] && t.asets[t.aset[k] - 1].type == region_type && t.name[k])
          regions.push_back(t.vals.keys[t.name[k] - 1]);
        if (!mv_found && t.depth[k] == 1 && mt != t.tags.map.end() && t.tag[k] == mt->second) {
          mv_found = true;
          if (t.text[k]) mv[0] = String(t.texts.keys[t.text[k] - 1], CE_UTF8);
        }
      }
      std::sort(years.begin(), years.end());
      std::sort(regions.begin(), regions.end());
      regions.erase(std::unique(regions.begin(), regions.end()), regions.end());
      CharacterVector rg(regions.size());
      for (size_t i = 0; i < regions.size(); i++) rg[i] = String(regions[i], CE_UTF8);
      out["years"] = IntegerVector(years.begin(), years.end());
      out["regions"] = rg;
      out["model_version"] = mv;
    }
    return out;
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// The next batch of node-file rows in (tag, region, id) order, or NULL.
// [[Rcpp::export(.basex_read_nodes)]]
SEXP basex_read_nodes(SEXP xp_, double max_rows = 1048576) {
  XPtr<Session> s(xp_);
  try {
    if (!s->reader.done || !s->reader.tree) refuse("the document has not been read into a tree");
    if (!s->emit.t) s->emit.prepare(*s->reader.tree);
    return s->emit.nodes((int64_t) max_rows);
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// The next batch of lookup rows (elements with child elements) in id order, or NULL.
// [[Rcpp::export(.basex_read_lookup)]]
SEXP basex_read_lookup(SEXP xp_, double max_rows = 1048576) {
  XPtr<Session> s(xp_);
  try {
    if (!s->reader.done || !s->reader.tree) refuse("the document has not been read into a tree");
    if (!s->emit.t) s->emit.prepare(*s->reader.tree);
    return s->emit.lookup((int64_t) max_rows);
  } catch (std::exception& e) {
    stop(e.what());
  }
}

// Close the files and free the tree now (instead of when R collects the object).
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

