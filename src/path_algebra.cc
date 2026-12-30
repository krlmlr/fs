// Path computations that only look at the text of a path.
//
// Nothing here has a destructor: all scratch space comes from R_alloc(), so R
// may longjmp at any point.

#include <climits>
#include <cstddef>
#include <cstring>

#include "error.h" // also has PATH_MAX on Windows, from uv.h
#include "tidy.h"

namespace {

struct Buf {
  char* s;
  size_t n;
  size_t cap;
};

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

// Makes room for a path of length `n`, and for the slash and the NUL that
// tidy_path() can add.
void buf_reserve(Buf* b, size_t n) {
  n += 2;
  if (n <= b->cap) {
    return;
  }
  size_t cap = n < 512 ? 512 : 2 * n;
  char* s = R_alloc(cap, 1);
  if (b->n > 0) {
    memcpy(s, b->s, b->n);
  }
  b->s = s;
  b->cap = cap;
}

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

// path_tidy() in place. It is not idempotent: a backslash that follows two or
// more slashes survives the first pass, so the callers below run it as often as
// path_tidy() would be called in R.
void tidy(Buf* b) {
  if (!is_tidy(b->s, b->n)) {
    b->n = tidy_path(b->s, b->n, b->s);
  }
}

void check_length(size_t n) {
  if (n > PATH_MAX) {
    Rf_error("Total path length must be less than PATH_MAX: %i", PATH_MAX);
  }
}

// Appends a component as path() does. The last one gets no separator.
void append(Buf* b, const char* s, size_t n, bool last) {
  check_length(b->n + n);
  buf_reserve(b, b->n + n + 1);
  memcpy(b->s + b->n, s, n);
  b->n += n;
  if (!last &&
      !(b->n > 0 && (b->s[b->n - 1] == '/' || b->s[b->n - 1] == '\\'))) {
    check_length(b->n + 1);
    b->s[b->n++] = '/';
  }
}

// path_join() of a character vector, returns false if the result is missing
bool join_strings(SEXP x, Buf* b) {
  R_xlen_t n = Rf_xlength(x);
  b->n = 0;
  // The result can be empty, but must point to a string
  buf_reserve(b, 0);
  for (R_xlen_t i = 0; i < n; ++i) {
    // append() can collect garbage, and an ALTREP vector need not keep `elt`
    SEXP elt = PROTECT(STRING_ELT(x, i));
    if (elt == NA_STRING) {
      UNPROTECT(1);
      return false;
    }
    append(b, CHAR(elt), LENGTH(elt), i + 1 == n);
    UNPROTECT(1);
  }
  tidy(b);
  return true;
}

// Whether as.character() and enc2utf8() would leave the vector alone
bool is_utf8_vector(SEXP x) {
  if (TYPEOF(x) != STRSXP || Rf_isObject(x)) {
    return false;
  }
  R_xlen_t n = Rf_xlength(x);
  for (R_xlen_t i = 0; i < n; ++i) {
    SEXP elt = STRING_ELT(x, i);
    if (elt != NA_STRING && !is_utf8(elt)) {
      return false;
    }
  }
  return true;
}

SEXP make_char(const Buf* b) {
  return Rf_mkCharLenCE(b->s, (int)b->n, CE_UTF8);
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

// `parts` is a character vector from enc2utf8(), or a list. Returns NULL for a
// list that needs R code: methods, conversions or nested lists.
// [[export]]
extern "C" SEXP fs_path_join_(SEXP parts) {
  Buf b = {};
  if (TYPEOF(parts) == STRSXP) {
    SEXP out = PROTECT(alloc_fs_path(1));
    SET_STRING_ELT(out, 0, join_strings(parts, &b) ? make_char(&b) : NA_STRING);
    UNPROTECT(1);
    return out;
  }
  if (TYPEOF(parts) != VECSXP || Rf_isObject(parts)) {
    return R_NilValue;
  }

  R_xlen_t n = Rf_xlength(parts);
  SEXP out = PROTECT(alloc_fs_path(n));
  for (R_xlen_t i = 0; i < n; ++i) {
    SEXP x = VECTOR_ELT(parts, i);
    if (!is_utf8_vector(x)) {
      UNPROTECT(1);
      return R_NilValue;
    }
    if (join_strings(x, &b)) {
      // The second pass, for the vector of all paths
      tidy(&b);
      SET_STRING_ELT(out, i, make_char(&b));
    } else {
      SET_STRING_ELT(out, i, NA_STRING);
    }
  }

  UNPROTECT(1);
  return out;
}
