// Path computations that only look at the text of a path.
//
// Nothing here has a destructor: all scratch space comes from R_alloc(), so R
// may longjmp at any point.

#include <cstddef>
#include <cstring>

#include "tidy.h"

namespace {

// A path component, pointing into the string of the path
struct Seg {
  const char* s;
  size_t n;
};

struct Segs {
  Seg* v;
  size_t n;
  size_t cap;
};

void segs_push(Segs* g, const char* s, size_t n) {
  if (g->n == g->cap) {
    size_t cap = g->cap == 0 ? 64 : 2 * g->cap;
    Seg* v = (Seg*)R_alloc(cap, sizeof(Seg));
    if (g->n > 0) {
      memcpy(v, g->v, g->n * sizeof(Seg));
    }
    g->v = v;
    g->cap = cap;
  }
  g->v[g->n].s = s;
  g->v[g->n].n = n;
  ++g->n;
}

// Splits a tidy path. The first component is "/" for a rooted path,
// "//server" for a UNC path and "C:" for a drive.
void split(const char* s, size_t n, Segs* g) {
  const char* end = s + n;
  g->n = 0;

  const char* start = s;
  const char* p = s;
  if (n > 0 && s[0] == '/') {
    if (n > 1 && s[1] == '/') {
      p += 2;
    } else {
      segs_push(g, s, 1);
      start = ++p;
    }
  }
  while (start < end) {
    p = (const char*)memchr(p, '/', end - p);
    if (p == NULL) {
      p = end;
    }
    segs_push(g, start, p - start);
    start = ++p;
  }
}

} // namespace

// Expects tidy paths in valid UTF-8.
// [[export]]
extern "C" SEXP fs_path_split_(SEXP path) {
  R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(Rf_allocVector(VECSXP, n));
  Segs g = {};

  for (R_xlen_t i = 0; i < n; ++i) {
    SEXP x = STRING_ELT(path, i);
    if (x == NA_STRING) {
      SET_VECTOR_ELT(out, i, Rf_ScalarString(x));
      continue;
    }
    split(CHAR(x), LENGTH(x), &g);
    SEXP parts = Rf_allocVector(STRSXP, g.n);
    SET_VECTOR_ELT(out, i, parts);
    for (size_t j = 0; j < g.n; ++j) {
      SET_STRING_ELT(
          parts, j, Rf_mkCharLenCE(g.v[j].s, (int)g.v[j].n, CE_UTF8));
    }
  }

  UNPROTECT(1);
  return out;
}
