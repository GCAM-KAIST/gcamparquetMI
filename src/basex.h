// Shared parts of the BaseX reader (basex_read.cpp) and writer (basex_write.cpp):
// SHA-256, the serialization sink, Python's float text rules (float() and repr()), JSON for
// other_attrs, and the BaseX number and token encodings. No R headers here.
#ifndef GCAMPARQUETMI_BASEX_H
#define GCAMPARQUETMI_BASEX_H

#include <charconv>
#include <cmath>
#include <cstdint>
#include <cstdio>
#include <cstring>
#include <string>
#include <stdexcept>
#include <system_error>
#include <unordered_map>
#include <utility>
#include <vector>

namespace gpq {

// ---- SHA-256 (FIPS 180-4) ---------------------------------------------------------------------------------------

class Sha256 {
 public:
  Sha256() { reset(); }
  void reset() {
    static const uint32_t init[8] = {0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a,
                                     0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19};
    std::memcpy(h_, init, sizeof h_);
    len_ = 0;
    nbuf_ = 0;
  }
  void update(const unsigned char* p, size_t n) {
    len_ += n;
    if (nbuf_) {
      size_t k = std::min(n, (size_t) 64 - nbuf_);
      std::memcpy(buf_ + nbuf_, p, k);
      nbuf_ += k; p += k; n -= k;
      if (nbuf_ == 64) { block(buf_); nbuf_ = 0; }
    }
    while (n >= 64) { block(p); p += 64; n -= 64; }
    if (n) { std::memcpy(buf_, p, n); nbuf_ = n; }
  }
  void update(const char* p, size_t n) { update((const unsigned char*) p, n); }
  std::string hex() {
    uint64_t bits = len_ * 8;
    unsigned char pad[72] = {0x80};
    size_t padn = (nbuf_ < 56) ? 56 - nbuf_ : 120 - nbuf_;
    uint64_t keep = len_;
    update(pad, padn);
    unsigned char lb[8];
    for (int i = 0; i < 8; i++) lb[i] = (unsigned char) (bits >> (56 - 8 * i));
    update(lb, 8);
    len_ = keep;
    static const char* hx = "0123456789abcdef";
    std::string out(64, '0');
    for (int i = 0; i < 8; i++)
      for (int j = 0; j < 4; j++) {
        unsigned b = (h_[i] >> (24 - 8 * j)) & 0xFF;
        out[i * 8 + j * 2] = hx[b >> 4];
        out[i * 8 + j * 2 + 1] = hx[b & 15];
      }
    return out;
  }
  uint64_t bytes() const { return len_; }

 private:
  uint32_t h_[8];
  uint64_t len_;
  unsigned char buf_[64];
  size_t nbuf_;
  static inline uint32_t rotr(uint32_t x, int n) { return (x >> n) | (x << (32 - n)); }
  void block(const unsigned char* p) {
    static const uint32_t k[64] = {
        0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
        0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
        0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
        0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
        0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
        0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
        0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
        0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2};
    uint32_t w[64];
    for (int i = 0; i < 16; i++)
      w[i] = ((uint32_t) p[4 * i] << 24) | ((uint32_t) p[4 * i + 1] << 16) | ((uint32_t) p[4 * i + 2] << 8) |
             (uint32_t) p[4 * i + 3];
    for (int i = 16; i < 64; i++) {
      uint32_t s0 = rotr(w[i - 15], 7) ^ rotr(w[i - 15], 18) ^ (w[i - 15] >> 3);
      uint32_t s1 = rotr(w[i - 2], 17) ^ rotr(w[i - 2], 19) ^ (w[i - 2] >> 10);
      w[i] = w[i - 16] + s0 + w[i - 7] + s1;
    }
    uint32_t a = h_[0], b = h_[1], c = h_[2], d = h_[3], e = h_[4], f = h_[5], g = h_[6], h = h_[7];
    for (int i = 0; i < 64; i++) {
      uint32_t S1 = rotr(e, 6) ^ rotr(e, 11) ^ rotr(e, 25);
      uint32_t ch = (e & f) ^ (~e & g);
      uint32_t t1 = h + S1 + ch + k[i] + w[i];
      uint32_t S0 = rotr(a, 2) ^ rotr(a, 13) ^ rotr(a, 22);
      uint32_t mj = (a & b) ^ (a & c) ^ (b & c);
      uint32_t t2 = S0 + mj;
      h = g; g = f; f = e; e = d + t1; d = c; c = b; b = a; a = t1 + t2;
    }
    h_[0] += a; h_[1] += b; h_[2] += c; h_[3] += d; h_[4] += e; h_[5] += f; h_[6] += g; h_[7] += h;
  }
};

// ---- The serialization of a scenario document ----------------------------------------------------------------------
// BaseX "indent no" serialization as rebuilt by gcam-compact-nodes-v1 writers: no declaration, attributes in stored
// order, the element text right after the start tag, `<x/>` for an element with neither text nor children.

inline void esc_text(std::string& o, const char* s, size_t n) {
  for (size_t i = 0; i < n; i++) {
    char c = s[i];
    switch (c) {
      case '&': o.append("&amp;"); break;
      case '<': o.append("&lt;"); break;
      case '>': o.append("&gt;"); break;
      case '\r': o.append("&#xD;"); break;
      default: o.push_back(c);
    }
  }
}

inline void esc_attr(std::string& o, const char* s, size_t n) {
  for (size_t i = 0; i < n; i++) {
    char c = s[i];
    switch (c) {
      case '&': o.append("&amp;"); break;
      case '<': o.append("&lt;"); break;
      case '>': o.append("&gt;"); break;
      case '\r': o.append("&#xD;"); break;
      case '"': o.append("&quot;"); break;
      case '\t': o.append("&#x9;"); break;
      case '\n': o.append("&#xA;"); break;
      default: o.push_back(c);
    }
  }
}

class XmlSink {
 public:
  XmlSink() { buf_.reserve(1 << 21); }
  void start(const std::string& tag) {
    if (!stack_.empty() && !stack_.back().second) { buf_.push_back('>'); stack_.back().second = true; }
    buf_.push_back('<');
    buf_.append(tag);
    stack_.emplace_back(tag, false);
    check();
  }
  void attr(const std::string& name, const char* v, size_t n) {
    buf_.push_back(' ');
    buf_.append(name);
    buf_.append("=\"");
    esc_attr(buf_, v, n);
    buf_.push_back('"');
    check();
  }
  void text(const char* v, size_t n) {
    if (!stack_.empty() && !stack_.back().second) { buf_.push_back('>'); stack_.back().second = true; }
    esc_text(buf_, v, n);
    check();
  }
  void end() {
    if (stack_.back().second) {
      buf_.append("</");
      buf_.append(stack_.back().first);
      buf_.push_back('>');
    } else {
      buf_.append("/>");
    }
    stack_.pop_back();
    check();
  }
  size_t open() const { return stack_.size(); }
  std::string finish() {
    while (!stack_.empty()) end();
    flush();
    return sha_.hex();
  }
  uint64_t bytes() const { return sha_.bytes() + buf_.size(); }

 private:
  Sha256 sha_;
  std::string buf_;
  std::vector<std::pair<std::string, bool>> stack_;   // tag, start tag closed with '>'
  void check() { if (buf_.size() >= (1u << 20)) flush(); }
  void flush() { sha_.update(buf_.data(), buf_.size()); buf_.clear(); }
};

// ---- Python float text rules ---------------------------------------------------------------------------------------

// repr() of a Python float: shortest round-trip digits; exponent form when the decimal point position is <= -4 or
// > 16 ("1e-05", "1e+16"), otherwise fixed with at least one fractional digit ("1975.0").
inline void py_repr(double v, std::string& out) {
  out.clear();
  if (std::isnan(v)) { out = "nan"; return; }
  if (std::isinf(v)) { out = v < 0 ? "-inf" : "inf"; return; }
  if (v == 0) { out = std::signbit(v) ? "-0.0" : "0.0"; return; }
  char b[64];
  auto r = std::to_chars(b, b + sizeof b, v, std::chars_format::scientific);
  const char* p = b;
  const char* e = r.ptr;
  bool neg = false;
  if (*p == '-') { neg = true; p++; }
  char dig[32];
  int nd = 0;
  const char* q = p;
  for (; q < e && *q != 'e'; q++) if (*q != '.') dig[nd++] = *q;
  int ex = 0;
  if (q < e) std::from_chars(q + 1 + (q[1] == '+'), e, ex);
  int decpt = ex + 1;
  if (neg) out.push_back('-');
  if (decpt <= -4 || decpt > 16) {
    out.push_back(dig[0]);
    if (nd > 1) { out.push_back('.'); out.append(dig + 1, nd - 1); }
    out.push_back('e');
    int x = decpt - 1;
    out.push_back(x < 0 ? '-' : '+');
    if (x < 0) x = -x;
    if (x < 10) out.push_back('0');
    out.append(std::to_string(x));
  } else if (decpt <= 0) {
    out.append("0.");
    out.append((size_t) -decpt, '0');
    out.append(dig, nd);
  } else if (decpt >= nd) {
    out.append(dig, nd);
    out.append((size_t) (decpt - nd), '0');
    out.append(".0");
  } else {
    out.append(dig, decpt);
    out.push_back('.');
    out.append(dig + decpt, nd - decpt);
  }
}

inline bool ascii_space(char c) { return c == ' ' || (c >= '\t' && c <= '\r'); }

inline bool ieq(const char* s, size_t n, const char* lit) {
  size_t m = std::strlen(lit);
  if (n != m) return false;
  for (size_t i = 0; i < n; i++) {
    char c = s[i];
    if (c >= 'A' && c <= 'Z') c += 32;
    if (c != lit[i]) return false;
  }
  return true;
}

// Python float(text) for ASCII text: surrounding whitespace, a sign, inf/infinity/nan in any case, decimal digits
// with single underscores between digits, correctly rounded. Text with non-ASCII bytes is treated as not a number.
inline bool py_float(const char* s, size_t n, double& v) {
  while (n && ascii_space(*s)) { s++; n--; }
  while (n && ascii_space(s[n - 1])) n--;
  if (!n) return false;
  for (size_t i = 0; i < n; i++) if ((unsigned char) s[i] >= 0x80) return false;
  bool neg = false;
  if (*s == '+' || *s == '-') { neg = *s == '-'; s++; n--; }
  if (!n) return false;
  if (ieq(s, n, "inf") || ieq(s, n, "infinity")) { v = neg ? -HUGE_VAL : HUGE_VAL; return true; }
  if (ieq(s, n, "nan")) { v = neg ? -std::nan("") : std::nan(""); return true; }
  char tmp[512];
  std::string big;
  char* d = tmp;
  if (n >= sizeof tmp) { big.resize(n + 1); d = &big[0]; }
  size_t m = 0;
  bool digit_before_point = false, digit_after_point = false, seen_point = false, seen_exp = false;
  int lead_exp = 0;   // rough decimal magnitude, for overflow/underflow after a range error
  bool nonzero = false;
  for (size_t i = 0; i < n; i++) {
    char c = s[i];
    if (c == '_') {
      if (i == 0 || i + 1 >= n || !(s[i - 1] >= '0' && s[i - 1] <= '9') || !(s[i + 1] >= '0' && s[i + 1] <= '9'))
        return false;
      continue;
    }
    if (c >= '0' && c <= '9') {
      if (!seen_exp) {
        if (seen_point) digit_after_point = true; else digit_before_point = true;
        if (c != '0') nonzero = true;
        if (!seen_point && nonzero) lead_exp++;
        if (seen_point && !nonzero) lead_exp--;
      }
    } else if (c == '.') {
      if (seen_point || seen_exp) return false;
      seen_point = true;
    } else if (c == 'e' || c == 'E') {
      if (seen_exp || !(digit_before_point || digit_after_point)) return false;
      seen_exp = true;
    } else if ((c == '+' || c == '-') && m && (d[m - 1] == 'e' || d[m - 1] == 'E')) {
    } else {
      return false;
    }
    d[m++] = c;
  }
  if (!(digit_before_point || digit_after_point)) return false;
  if (seen_exp && !(d[m - 1] >= '0' && d[m - 1] <= '9')) return false;
  double x = 0;
  auto r = std::from_chars(d, d + m, x, std::chars_format::general);
  if (r.ptr != d + m) return false;
  if (r.ec == std::errc::result_out_of_range) {
    long ev = 0;
    if (seen_exp) {
      const char* p = d;
      while (*p != 'e' && *p != 'E') p++;
      ev = std::strtol(p + 1, nullptr, 10);
    }
    x = (nonzero && lead_exp + ev > 0) ? HUGE_VAL : 0.0;
  } else if (r.ec != std::errc()) {
    return false;
  }
  v = neg ? -x : x;
  return true;
}

// year and vintage are kept as int16 only when the text is the canonical decimal form of a value in range.
inline bool canon_int16(const char* s, size_t n, int& v) {
  if (!n || n > 6) return false;
  size_t i = 0;
  bool neg = false;
  if (s[0] == '-') { neg = true; i = 1; if (n == 1) return false; }
  if (s[i] == '0' && n - i > 1) return false;
  if (neg && n == 2 && s[1] == '0') return false;
  long x = 0;
  for (; i < n; i++) {
    if (s[i] < '0' || s[i] > '9') return false;
    x = x * 10 + (s[i] - '0');
  }
  if (neg) x = -x;
  if (x < -32768 || x > 32767) return false;
  v = (int) x;
  return true;
}

// ---- JSON of other_attrs (Python json.dumps(..., ensure_ascii=False)) ------------------------------------------------

inline void json_str(std::string& o, const char* s, size_t n) {
  static const char* hx = "0123456789abcdef";
  o.push_back('"');
  for (size_t i = 0; i < n; i++) {
    unsigned char c = (unsigned char) s[i];
    switch (c) {
      case '"': o.append("\\\""); break;
      case '\\': o.append("\\\\"); break;
      case '\n': o.append("\\n"); break;
      case '\r': o.append("\\r"); break;
      case '\t': o.append("\\t"); break;
      case '\b': o.append("\\b"); break;
      case '\f': o.append("\\f"); break;
      default:
        if (c < 0x20) {
          o.append("\\u00");
          o.push_back(hx[c >> 4]);
          o.push_back(hx[c & 15]);
        } else {
          o.push_back((char) c);
        }
    }
  }
  o.push_back('"');
}

inline void utf8_put(std::string& o, uint32_t cp) {
  if (cp < 0x80) o.push_back((char) cp);
  else if (cp < 0x800) { o.push_back((char) (0xC0 | (cp >> 6))); o.push_back((char) (0x80 | (cp & 0x3F))); }
  else if (cp < 0x10000) {
    o.push_back((char) (0xE0 | (cp >> 12))); o.push_back((char) (0x80 | ((cp >> 6) & 0x3F)));
    o.push_back((char) (0x80 | (cp & 0x3F)));
  } else {
    o.push_back((char) (0xF0 | (cp >> 18))); o.push_back((char) (0x80 | ((cp >> 12) & 0x3F)));
    o.push_back((char) (0x80 | ((cp >> 6) & 0x3F))); o.push_back((char) (0x80 | (cp & 0x3F)));
  }
}

// Parse a JSON object whose values are strings. Returns false on anything else.
inline bool json_obj(const char* s, size_t n, std::vector<std::pair<std::string, std::string>>& kv) {
  kv.clear();
  size_t i = 0;
  auto ws = [&]() { while (i < n && (s[i] == ' ' || s[i] == '\t' || s[i] == '\n' || s[i] == '\r')) i++; };
  auto hex4 = [&](uint32_t& u) -> bool {
    if (i + 4 > n) return false;
    u = 0;
    for (int k = 0; k < 4; k++) {
      char c = s[i++];
      u <<= 4;
      if (c >= '0' && c <= '9') u |= c - '0';
      else if (c >= 'a' && c <= 'f') u |= c - 'a' + 10;
      else if (c >= 'A' && c <= 'F') u |= c - 'A' + 10;
      else return false;
    }
    return true;
  };
  auto str = [&](std::string& o) -> bool {
    o.clear();
    if (i >= n || s[i] != '"') return false;
    i++;
    while (i < n && s[i] != '"') {
      if (s[i] != '\\') { o.push_back(s[i++]); continue; }
      if (++i >= n) return false;
      char c = s[i++];
      switch (c) {
        case '"': o.push_back('"'); break;
        case '\\': o.push_back('\\'); break;
        case '/': o.push_back('/'); break;
        case 'b': o.push_back('\b'); break;
        case 'f': o.push_back('\f'); break;
        case 'n': o.push_back('\n'); break;
        case 'r': o.push_back('\r'); break;
        case 't': o.push_back('\t'); break;
        case 'u': {
          uint32_t u;
          if (!hex4(u)) return false;
          if (u >= 0xD800 && u < 0xDC00 && i + 6 <= n && s[i] == '\\' && s[i + 1] == 'u') {
            size_t keep = i;
            i += 2;
            uint32_t lo;
            if (hex4(lo) && lo >= 0xDC00 && lo < 0xE000) u = 0x10000 + ((u - 0xD800) << 10) + (lo - 0xDC00);
            else i = keep;
          }
          utf8_put(o, u);
          break;
        }
        default: return false;
      }
    }
    if (i >= n) return false;
    i++;
    return true;
  };
  ws();
  if (i >= n || s[i] != '{') return false;
  i++;
  ws();
  if (i < n && s[i] == '}') { i++; ws(); return i == n; }
  std::string k, v;
  while (true) {
    ws();
    if (!str(k)) return false;
    ws();
    if (i >= n || s[i] != ':') return false;
    i++;
    ws();
    if (!str(v)) return false;
    kv.emplace_back(k, v);
    ws();
    if (i < n && s[i] == ',') { i++; continue; }
    if (i < n && s[i] == '}') { i++; break; }
    return false;
  }
  ws();
  return i == n;
}

// ---- BaseX storage encodings (STORAGE 9.0.1) -------------------------------------------------------------------------

const uint64_t BX_INLINE = 0x8000000000ULL, BX_COMPRESS = 0x4000000000ULL, BX_STRING = 0x2000000000ULL;
enum { BX_DOC = 0, BX_ELEM = 1, BX_TEXT = 2, BX_ATTR = 3, BX_COMM = 4, BX_PI = 5 };

// org.basex.util.Num / DataInput.readNum
inline uint32_t bx_num(const unsigned char* t, int& nl) {
  uint32_t v = t[0];
  switch (v >> 6) {
    case 0: nl = 1; return v;
    case 1: nl = 2; return ((v & 0x3F) << 8) | t[1];
    case 2: nl = 4; return ((v & 0x3F) << 24) | ((uint32_t) t[1] << 16) | ((uint32_t) t[2] << 8) | t[3];
    default: nl = 5; return ((uint32_t) t[1] << 24) | ((uint32_t) t[2] << 16) | ((uint32_t) t[3] << 8) | t[4];
  }
}

inline void bx_num_put(std::string& o, uint32_t v) {
  if (v > 0x3FFFFFFF) {
    o.push_back((char) 0xC0);
    o.push_back((char) (v >> 24)); o.push_back((char) (v >> 16)); o.push_back((char) (v >> 8)); o.push_back((char) v);
  } else if (v > 0x3FFF) {
    o.push_back((char) ((v >> 24) | 0x80)); o.push_back((char) (v >> 16)); o.push_back((char) (v >> 8));
    o.push_back((char) v);
  } else if (v > 0x3F) {
    o.push_back((char) ((v >> 8) | 0x40)); o.push_back((char) v);
  } else {
    o.push_back((char) v);
  }
}

// org.basex.util.Compress tables
static const unsigned char BX_UNPACK1[128] = {
    0x20, 0x61, 0x65, 0x6E, 0x69, 0x6F, 0x72, 0x73, 0x74, 0x6C, 0x75, 0x68, 0x64, 0x63, 0x67, 0x6D,
    0x70, 0x79, 0x62, 0x6B, 0x66, 0x76, 0x43, 0x53, 0x77, 0x4D, 0x41, 0x42, 0x50, 0x7A, 0x2E, 0x0A,
    0x54, 0x52, 0x4B, 0x4C, 0x47, 0x4E, 0x48, 0x6A, 0x45, 0x49, 0x44, 0x46, 0x4A, 0x78, 0x4F, 0x71,
    0x30, 0x31, 0x32, 0x33, 0x34, 0x35, 0x36, 0x37, 0x38, 0x39, 0x3A, 0x2D, 0x27, 0x2C, 0x22, 0x3F,
    0x56, 0x57, 0x55, 0x5A, 0x59, 0x51, 0x58, 0x09, 0x40, 0x28, 0x2F, 0x29, 0x2B, 0x7E, 0x21, 0x23,
    0x24, 0x25, 0x26, 0x2A, 0x3B, 0x3C, 0x3D, 0x3E, 0x5B, 0x5C, 0x5D, 0x5E, 0x5F, 0x60, 0x7B, 0x7C,
    0x7D, 0x7F, 0x00, 0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08, 0x0B, 0x0C, 0x0D, 0x0E, 0x0F,
    0x10, 0x11, 0x12, 0x13, 0x14, 0x15, 0x16, 0x17, 0x18, 0x19, 0x1A, 0x1B, 0x1C, 0x1D, 0x1E, 0x1F};

inline unsigned char bx_swapcase(unsigned char c) {
  if (c >= 'A' && c <= 'Z') return c + 0x20;
  if (c >= 'a' && c <= 'z') return c - 0x20;
  return c;
}

// Compress.unpack: `t` points at the packed token (its Num length prefix is the unpacked size).
inline void bx_unpack(const unsigned char* t, std::string& out) {
  int nl;
  uint32_t size = bx_num(t, nl);
  long pos = ((long) nl << 3) + 1;
  auto bit = [&](long p) { return (t[p >> 3] >> (p & 7)) & 1; };
  bool lower = bit(pos++);
  out.assign(size, '\0');
  for (uint32_t b = 0; b < size; b++) {
    int bits, o = 0;
    if (bit(pos++)) bits = 3;
    else if (bit(pos++)) { bits = 3; o = 0x08; }
    else if (bit(pos++)) { bits = 4; o = 0x10; }
    else if (bit(pos++)) { bits = 5; o = 0x20; }
    else bits = 8;
    for (int k = 0; k < bits; k++, pos++) if (bit(pos)) o |= 1 << k;
    unsigned char c;
    if (o >= 0x80) c = (unsigned char) o;
    else { c = BX_UNPACK1[o]; if (!lower) c = bx_swapcase(c); }
    out[b] = (char) c;
  }
}

// Inline values (org.basex.util.Inline): integers, strings of up to 4 bytes, short whitespace runs.
inline void bx_inline(uint64_t ref, std::string& out) {
  if (!(ref & BX_STRING)) { out = std::to_string((uint32_t) (ref & 0xFFFFFFFFULL)); return; }
  int tl = (int) ((ref >> 32) & 0xF);
  uint32_t w = (uint32_t) (ref & 0xFFFFFFFFULL);
  out.assign(tl, '\0');
  if (tl <= 4) {
    for (int i = 0; i < tl; i++) out[i] = (char) ((w >> (24 - 8 * i)) & 0xFF);
  } else {
    static const char WS[4] = {0x0A, 0x09, 0x20, 0x0D};
    for (int i = 0; i < tl; i++) out[i] = WS[(w >> (30 - 2 * i)) & 3];
  }
}

// ---- A scenario document as compact arrays indexed by element id (preorder) ----------------------------------------

const int32_t NA_INT32 = INT32_MIN;   // R's NA_integer_

struct Dict {
  std::unordered_map<std::string, uint32_t> map;
  std::vector<std::string> keys;
  uint32_t get(const char* s, size_t n) {
    std::string k(s, n);
    auto it = map.find(k);
    if (it != map.end()) return it->second;
    uint32_t c = (uint32_t) keys.size();
    keys.push_back(k);
    map.emplace(std::move(k), c);
    return c;
  }
  uint32_t get(const std::string& s) { return get(s.data(), s.size()); }
};

// The attributes other than name and year of one element: type, unit, other_attrs, attr_order and vintage.
struct ASet {
  uint32_t type, unit, other, order;   // dictionary code + 1, 0 = absent
  int32_t vintage;                     // NA_INT32 = absent
};
struct ASetKey {
  size_t operator()(const ASet& a) const {
    size_t h = a.type;
    h = h * 1000003u ^ a.unit;
    h = h * 1000003u ^ a.other;
    h = h * 1000003u ^ a.order;
    h = h * 1000003u ^ (uint32_t) a.vintage;
    return h;
  }
};
struct ASetEq {
  bool operator()(const ASet& a, const ASet& b) const {
    return a.type == b.type && a.unit == b.unit && a.other == b.other && a.order == b.order && a.vintage == b.vintage;
  }
};

enum { F_SET = 1, F_YEAR = 2, F_VALUE = 4 };

// About 26 bytes per element: tag, depth, flags, name, attribute set, year, text and value. Everything else in a v1
// row (parent, end_id, d2_id..d5_id, region, level3..level5) follows from the depths in id order.
class Tree {
 public:
  int64_t n = 0;
  std::vector<uint16_t> tag;
  std::vector<uint8_t> depth, flags;
  std::vector<uint32_t> name, aset, text;   // codes + 1, 0 = absent
  std::vector<int16_t> year;
  std::vector<double> value;
  Dict tags, vals, others, orders, texts;
  std::vector<ASet> asets;
  std::unordered_map<ASet, uint32_t, ASetKey, ASetEq> aset_map;
  int64_t filled = 0;
  int64_t offset = 0;             // id of row 0 (a window of a document)
  bool want_end = false;
  std::vector<int32_t> endid;     // end_id per row when want_end, -1 for a leaf

  Tree() {}
  explicit Tree(int64_t rows) : n(rows) {
    tag.assign(n, 0); depth.assign(n, 0); flags.assign(n, 0); name.assign(n, 0); aset.assign(n, 0);
    text.assign(n, 0); year.assign(n, 0); value.assign(n, 0.0);
  }
  // Append an element (used while reading a document in order).
  int64_t push(uint16_t t, uint8_t d) {
    tag.push_back(t); depth.push_back(d); flags.push_back(F_SET); name.push_back(0); aset.push_back(0);
    text.push_back(0); year.push_back(0); value.push_back(0.0);
    filled++;
    return n++;
  }
  uint32_t aset_of(const ASet& a) {
    if (!(a.type || a.unit || a.other || a.order || a.vintage != NA_INT32)) return 0;
    auto it = aset_map.find(a);
    if (it == aset_map.end()) {
      asets.push_back(a);
      it = aset_map.emplace(a, (uint32_t) asets.size()).first;
    }
    return it->second;
  }

  // ---- replay in document order
  std::vector<std::vector<std::string>> order_split;                          // per attr_order code
  std::vector<std::vector<std::pair<std::string, std::string>>> other_parsed;  // per other_attrs code

  void prepare() {
    if (filled != n) throw std::runtime_error("the node file does not hold every id from 0 to rows - 1");
    order_split.assign(orders.keys.size(), {});
    for (size_t i = 0; i < orders.keys.size(); i++) {
      const std::string& s = orders.keys[i];
      size_t a = 0;
      while (true) {
        size_t b = s.find(',', a);
        order_split[i].push_back(s.substr(a, b == std::string::npos ? std::string::npos : b - a));
        if (b == std::string::npos) break;
        a = b + 1;
      }
    }
    other_parsed.assign(others.keys.size(), {});
    for (size_t i = 0; i < others.keys.size(); i++)
      if (!json_obj(others.keys[i].data(), others.keys[i].size(), other_parsed[i]))
        throw std::runtime_error("other_attrs is not a JSON object of strings: " + others.keys[i]);
  }

  // An attribute of a row: its name and value (pointers into the tree, valid until the next call).
  struct AttrRef {
    const std::string* key;
    const char* v;
    size_t n;
  };
  std::string ybuf, vbuf, tbuf;

  size_t nattrs(int64_t k) const {
    const ASet* a = aset[k] ? &asets[aset[k] - 1] : nullptr;
    return a && a->order ? order_split[a->order - 1].size() : 0;
  }
  // The attributes of row k in stored order. Returns the count; values in `out`.
  size_t attrs(int64_t k, std::vector<AttrRef>& out) {
    out.clear();
    const ASet* a = aset[k] ? &asets[aset[k] - 1] : nullptr;
    if (!a || !a->order) {
      if (name[k] || (flags[k] & F_YEAR) || (a && (a->type || a->unit || a->other || a->vintage != NA_INT32)))
        throw std::runtime_error("a node has attributes but no attr_order");
      return 0;
    }
    const std::vector<std::pair<std::string, std::string>>* oth = a->other ? &other_parsed[a->other - 1] : nullptr;
    for (const std::string& key : order_split[a->order - 1]) {
      bool found = false;
      if (oth)
        for (auto& kv : *oth)
          if (kv.first == key) { out.push_back(AttrRef{&key, kv.second.data(), kv.second.size()}); found = true; break; }
      if (found) continue;
      const std::string* s = nullptr;
      if (key == "name" && name[k]) s = &vals.keys[name[k] - 1];
      else if (key == "type" && a->type) s = &vals.keys[a->type - 1];
      else if (key == "unit" && a->unit) s = &vals.keys[a->unit - 1];
      else if (key == "year" && (flags[k] & F_YEAR)) { ybuf = std::to_string(year[k]); s = &ybuf; }
      else if (key == "vintage" && a->vintage != NA_INT32) { vbuf = std::to_string(a->vintage); s = &vbuf; }
      else throw std::runtime_error("attr_order names an attribute without a value: " + key);
      out.push_back(AttrRef{&key, s->data(), s->size()});
    }
    return out.size();
  }
  bool has_text(int64_t k) const { return text[k] || (flags[k] & F_VALUE); }
  // The text of row k: text, else repr(value); false when the element has none.
  bool text_of(int64_t k, const char*& p, size_t& n) {
    if (text[k]) {
      const std::string& s = texts.keys[text[k] - 1];
      p = s.data();
      n = s.size();
      return true;
    }
    if (flags[k] & F_VALUE) {
      py_repr(value[k], tbuf);
      p = tbuf.data();
      n = tbuf.size();
      return true;
    }
    return false;
  }
};

inline int64_t file_seek(std::FILE* f, int64_t off) {
#ifdef _WIN32
  return _fseeki64(f, off, SEEK_SET);
#else
  return fseeko(f, (off_t) off, SEEK_SET);
#endif
}

inline int64_t file_size(std::FILE* f) {
#ifdef _WIN32
  _fseeki64(f, 0, SEEK_END);
  int64_t n = _ftelli64(f);
#else
  fseeko(f, 0, SEEK_END);
  int64_t n = (int64_t) ftello(f);
#endif
  file_seek(f, 0);
  return n;
}

}  // namespace gpq

#endif
