// Path computations that only look at the text of a path.
//
// Nothing here has a destructor: all scratch space comes from R_alloc(), so R
// may longjmp at any point. Every path is copied to a buffer and then
// transformed in place, which works because no step makes a prefix longer,
// except for the final slash of a drive root ("C:" -> "C:/"), for which
// buf_reserve() keeps room.

#include <climits>
#include <cstddef>
#include <cstring>

#include "R.h"
#include "Rinternals.h"

#include "uv.h" // for PATH_MAX on Windows

#undef ERROR

namespace {

struct Buf {
  char* s;
  size_t n;
  size_t cap;
};

// A path component, pointing into a Buf
struct Seg {
  const char* s;
  size_t n;
};

struct Segs {
  Seg* v;
  size_t n;
  size_t cap;
};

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

void buf_set(Buf* b, const char* s, size_t n) {
  b->n = 0;
  buf_reserve(b, n);
  memcpy(b->s, s, n);
  b->n = n;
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

bool seg_equal(const Seg& x, const Seg& y) {
  return x.n == y.n && memcmp(x.s, y.s, x.n) == 0;
}

bool is_dot(const Seg& x) { return x.n == 1 && x.s[0] == '.'; }

bool is_dot_dot(const Seg& x) {
  return x.n == 2 && x.s[0] == '.' && x.s[1] == '.';
}

bool has_drive(const char* s, size_t n) {
  return n >= 2 && s[1] == ':' &&
         ((s[0] >= 'A' && s[0] <= 'Z') || (s[0] >= 'a' && s[0] <= 'z'));
}

// The same as is_absolute_path() in R
bool is_absolute(const char* s, size_t n) {
  return n > 0 &&
         (s[0] == '/' || s[0] == '\\' || s[0] == '~' || has_drive(s, n));
}

// path_tidy() in place. It is not idempotent: a backslash that follows two or
// more slashes survives the first pass, so the callers below run it as often as
// the R functions they implement call path_tidy().
void tidy(Buf* b) {
  char* s = b->s;
  size_t n = b->n;
  size_t out = 0;
  char prev = '\0';
  size_t i = 0;
  while (i < n) {
    char curr = s[i++];
    if (curr == '\\') {
      curr = '/';
    }
    // Two slashes at the start could be a UNC path
    if (i > 2 && prev == '/' && curr == '/') {
      while (i < n && curr == '/') {
        curr = s[i++];
      }
      if (curr == '/') {
        break;
      }
    }
    prev = curr;
    s[out++] = curr;
  }

  if (has_drive(s, out)) {
    if (s[0] >= 'a') {
      s[0] += 'A' - 'a';
    }
    if (out == 2) {
      s[out++] = '/';
    } else if (out > 3 && s[out - 1] == '/') {
      --out;
    }
  } else if (out > 1 && s[out - 1] == '/') {
    --out;
  }
  b->n = out;
}

// path_split() of a tidy path. The first component is "/" for a rooted path,
// "//server" for a UNC path and "C:" for a drive.
void split(const Buf* b, Segs* g, bool drop_dots) {
  const char* s = b->s;
  const char* end = s + b->n;
  g->n = 0;

  const char* start = s;
  const char* p = s;
  if (b->n > 0 && s[0] == '/') {
    if (b->n > 1 && s[1] == '/') {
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
    if (drop_dots && is_dot(g->v[g->n - 1])) {
      --g->n;
    }
    start = ++p;
  }
}

// Appends a component as path() does. `last` components get no separator.
void append(Buf* b, const char* s, size_t n, bool last) {
  if (b->n + n > PATH_MAX) {
    Rf_error("Total path length must be less than PATH_MAX: %i", PATH_MAX);
  }
  buf_reserve(b, b->n + n + 1);
  // `s` can point into `b`, see normalize()
  memmove(b->s + b->n, s, n);
  b->n += n;
  if (!last &&
      !(b->n > 0 && (b->s[b->n - 1] == '/' || b->s[b->n - 1] == '\\'))) {
    b->s[b->n++] = '/';
  }
}

void join(Buf* b, const Seg* v, size_t n) {
  b->n = 0;
  for (size_t i = 0; i < n; ++i) {
    append(b, v[i].s, v[i].n, i + 1 == n);
  }
}

// Whether normalize() and tidy() leave the path alone. It may return false for
// a path that is normal, this only costs time.
bool is_normal(const char* s, size_t n) {
  if (n == 0 || n > PATH_MAX) {
    return false;
  }
  if (n == 1) {
    return s[0] != '\\';
  }
  if (has_drive(s, n)) {
    if (s[0] >= 'a' || n == 2) {
      return false;
    }
    if (n == 3) {
      return s[2] != '\\';
    }
  }
  if (s[n - 1] == '/') {
    return false;
  }
  char prev = '/';
  for (size_t i = 0; i < n; ++i) {
    char curr = s[i];
    if (curr == '\\') {
      return false;
    }
    if (prev == '/') {
      if (curr == '/' && i > 1) {
        return false;
      }
      // Any component with a leading dot that could be "." or ".."
      if (curr == '.' && (i + 1 == n || s[i + 1] == '/' || s[i + 1] == '.')) {
        return false;
      }
    }
    prev = curr;
  }
  return true;
}

// path_norm() in place, `g` is scratch space
void normalize(Buf* b, Segs* g) {
  if (is_normal(b->s, b->n)) {
    return;
  }

  tidy(b);
  split(b, g, true);
  if (g->n == 0) {
    buf_set(b, ".", 1);
    return;
  }

  // The kept components are a stack at the start of the same array
  Seg* v = g->v;
  const Seg first = v[0];
  const bool is_abs = is_absolute(first.s, first.n);
  size_t size = 0;
  for (size_t i = 0; i < g->n; ++i) {
    if (!is_dot_dot(v[i]) || (!is_abs && size == 0) ||
        (size > 0 && is_dot_dot(v[size - 1]))) {
      v[size++] = v[i];
    } else if (size > 0) {
      --size;
    }
  }
  // If nothing is left, the last component on the bottom of the stack stays:
  // "a/.." gives "a".
  if (size == 0) {
    size = 1;
  }

  // The components keep their order, and each of them was followed by a slash,
  // so none is overwritten before it is moved.
  const bool add_root = is_abs && !seg_equal(v[0], first);
  b->n = 0;
  if (add_root) {
    append(b, first.s, first.n, false);
  }
  for (size_t i = 0; i < size; ++i) {
    append(b, v[i].s, v[i].n, i + 1 == size);
  }
  tidy(b);
  tidy(b);
}

// path_abs() in place, for an absolute path or one joined with its start
void make_absolute(Buf* b, Segs* g) {
  normalize(b, g);
  tidy(b);
}

void split_normalized(Buf* b, Segs* g) {
  normalize(b, g);
  tidy(b);
  split(b, g, true);
}

// path_common() of two paths, given their components
void common(const Segs* x, const Segs* y, Buf* out) {
  size_t n = 0;
  while (n < x->n && n < y->n && seg_equal(x->v[n], y->v[n])) {
    ++n;
  }
  join(out, x->v, n);
  tidy(out);
}

bool is_ascii(const char* s, size_t n) {
  for (size_t i = 0; i < n; ++i) {
    if ((unsigned char)s[i] > 127) {
      return false;
    }
  }
  return true;
}

// Whether the string can be a result as it is
bool is_utf8(SEXP x) {
  cetype_t ce = Rf_getCharCE(x);
  return ce == CE_UTF8 || (ce == CE_NATIVE && is_ascii(CHAR(x), LENGTH(x)));
}

SEXP make_char(const Buf* b) {
  return Rf_mkCharLenCE(b->s, (int)b->n, CE_UTF8);
}

void check_interrupt(R_xlen_t i) {
  if (i % 1024 == 1023) {
    R_CheckUserInterrupt();
  }
}

// The starting directory of path_abs(), not known if it needs the working
// directory and there is none.
struct Start {
  Buf path;
  bool is_na;
  bool is_known;
};

void init_start(Start* start, SEXP start_sxp, SEXP wd_sxp, Segs* g) {
  SEXP elt = STRING_ELT(start_sxp, 0);
  const char* s = CHAR(elt);
  const size_t n = LENGTH(elt);
  start->is_na = elt == NA_STRING;
  start->is_known = true;
  if (start->is_na) {
    return;
  }
  if (is_absolute(s, n)) {
    buf_set(&start->path, s, n);
    return;
  }
  if (Rf_xlength(wd_sxp) == 0) {
    start->is_known = false;
    return;
  }
  SEXP wd = STRING_ELT(wd_sxp, 0);
  append(&start->path, CHAR(wd), LENGTH(wd), false);
  append(&start->path, s, n, true);
  tidy(&start->path);
  normalize(&start->path, g);
}

// path_abs() of one element, returns false if the result is missing
bool absolute(SEXP elt, const Start* start, Buf* b, Segs* g) {
  if (elt == NA_STRING) {
    return false;
  }
  const char* s = CHAR(elt);
  const size_t n = LENGTH(elt);
  if (is_absolute(s, n)) {
    buf_set(b, s, n);
  } else {
    if (start->is_na) {
      return false;
    }
    if (!start->is_known) {
      Rf_error("Can't determine the current working directory");
    }
    b->n = 0;
    append(b, start->path.s, start->path.n, false);
    append(b, s, n, true);
    tidy(b);
  }
  make_absolute(b, g);
  return true;
}

} // namespace

// All functions below expect character vectors in UTF-8, as from enc2utf8().

// [[export]]
extern "C" SEXP fs_path_norm_(SEXP path) {
  const R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));
  Buf b = {};
  Segs g = {};

  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    SEXP elt = STRING_ELT(path, i);
    if (elt == NA_STRING ||
        (is_normal(CHAR(elt), LENGTH(elt)) && is_utf8(elt))) {
      SET_STRING_ELT(out, i, elt);
      continue;
    }
    buf_set(&b, CHAR(elt), LENGTH(elt));
    normalize(&b, &g);
    SET_STRING_ELT(out, i, make_char(&b));
  }

  UNPROTECT(1);
  return out;
}

// [[export]]
extern "C" SEXP fs_path_abs_(SEXP path, SEXP start_sxp, SEXP wd_sxp) {
  const R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));
  Buf b = {};
  Segs g = {};
  Start start = {};
  init_start(&start, start_sxp, wd_sxp, &g);

  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    SEXP elt = STRING_ELT(path, i);
    const char* s = CHAR(elt);
    if (elt != NA_STRING && is_absolute(s, LENGTH(elt)) &&
        is_normal(s, LENGTH(elt)) && is_utf8(elt)) {
      SET_STRING_ELT(out, i, elt);
    } else if (absolute(elt, &start, &b, &g)) {
      SET_STRING_ELT(out, i, make_char(&b));
    } else {
      SET_STRING_ELT(out, i, NA_STRING);
    }
  }

  UNPROTECT(1);
  return out;
}

// Returns NULL if `start` is missing
// [[export]]
extern "C" SEXP fs_path_rel_(SEXP path, SEXP start_sxp, SEXP wd_sxp) {
  const R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));
  Buf b = {}, b_norm = {}, from = {}, from_norm = {}, res = {};
  Segs g = {}, g_norm = {}, g_from = {}, g_from_norm = {};

  Start wd = {};
  init_start(&wd, PROTECT(Rf_mkString(".")), wd_sxp, &g);
  if (!absolute(STRING_ELT(start_sxp, 0), &wd, &from, &g)) {
    UNPROTECT(2);
    return R_NilValue;
  }
  buf_set(&from_norm, from.s, from.n);
  split_normalized(&from_norm, &g_from_norm);
  tidy(&from);
  split(&from, &g_from, false);

  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    if (!absolute(STRING_ELT(path, i), &wd, &b, &g)) {
      SET_STRING_ELT(out, i, NA_STRING);
      continue;
    }

    const bool normal = is_normal(b.s, b.n);
    if (!normal) {
      buf_set(&b_norm, b.s, b.n);
      split_normalized(&b_norm, &g_norm);
      tidy(&b);
    }
    split(&b, &g, false);

    // Count the components of the tidied common path
    common(&g_from_norm, normal ? &g : &g_norm, &res);
    split(&res, &g_norm, false);
    const size_t n_common = g_norm.n;

    const size_t n_up = g_from.n > n_common ? g_from.n - n_common : 0;
    const size_t n_down = g.n > n_common ? g.n - n_common : 0;
    if (n_up + n_down == 0) {
      buf_set(&res, ".", 1);
    } else {
      res.n = 0;
      for (size_t j = 0; j < n_up; ++j) {
        append(&res, "..", 2, j + 1 == n_up + n_down);
      }
      for (size_t j = 0; j < n_down; ++j) {
        const Seg& seg = g.v[n_common + j];
        append(&res, seg.s, seg.n, j + 1 == n_down);
      }
      tidy(&res);
      tidy(&res);
    }
    SET_STRING_ELT(out, i, make_char(&res));
  }

  UNPROTECT(2);
  return out;
}

// The common path of the first and the last element, which must be normalized
// [[export]]
extern "C" SEXP fs_path_common_(SEXP path) {
  Buf x = {}, y = {}, res = {};
  Segs gx = {}, gy = {};
  SEXP first = STRING_ELT(path, 0);
  SEXP last = STRING_ELT(path, Rf_xlength(path) - 1);
  buf_set(&x, CHAR(first), LENGTH(first));
  buf_set(&y, CHAR(last), LENGTH(last));
  tidy(&x);
  tidy(&y);
  split(&x, &gx, true);
  split(&y, &gy, true);
  common(&gx, &gy, &res);
  return Rf_ScalarString(make_char(&res));
}

// `path` and `parent` are recycled, the result has the length of `path` if
// `parent` is empty. Returns NULL if absolute and relative paths are mixed.
// [[export]]
extern "C" SEXP fs_path_has_parent_(SEXP path, SEXP parent) {
  const R_xlen_t n_path = Rf_xlength(path);
  const R_xlen_t n_parent = Rf_xlength(parent);
  const R_xlen_t n = n_path == 1 && n_parent > 0 ? n_parent : n_path;
  SEXP out = PROTECT(Rf_allocVector(LGLSXP, n));
  int* res = LOGICAL(out);
  Buf x = {}, y = {}, res_common = {};
  Segs gx = {}, gy = {};

  SEXP prev_path = NULL;
  SEXP prev_parent = NULL;
  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    if (n_parent == 0) {
      res[i] = FALSE;
      continue;
    }
    SEXP path_elt = STRING_ELT(path, n_path == 1 ? 0 : i);
    SEXP parent_elt = STRING_ELT(parent, n_parent == 1 ? 0 : i);
    if (path_elt == NA_STRING || parent_elt == NA_STRING) {
      // Their common path is missing as well
      res[i] = parent_elt == NA_STRING;
      continue;
    }
    const char* s = CHAR(parent_elt);
    const size_t n_s = LENGTH(parent_elt);
    if (is_absolute(CHAR(path_elt), LENGTH(path_elt)) != is_absolute(s, n_s)) {
      UNPROTECT(1);
      return R_NilValue;
    }
    // A recycled argument is split only once
    if (path_elt != prev_path) {
      buf_set(&x, CHAR(path_elt), LENGTH(path_elt));
      split_normalized(&x, &gx);
      prev_path = path_elt;
    }
    if (parent_elt != prev_parent) {
      buf_set(&y, s, n_s);
      split_normalized(&y, &gy);
      prev_parent = parent_elt;
    }
    common(&gx, &gy, &res_common);
    res[i] = res_common.n == n_s && memcmp(res_common.s, s, n_s) == 0;
  }

  UNPROTECT(1);
  return out;
}

// Joins one character vector, returns false if the result is missing
static bool join_strings(SEXP x, Buf* b) {
  const R_xlen_t n = Rf_xlength(x);
  b->n = 0;
  buf_reserve(b, 0);
  for (R_xlen_t i = 0; i < n; ++i) {
    SEXP elt = STRING_ELT(x, i);
    if (elt == NA_STRING) {
      return false;
    }
    append(b, CHAR(elt), LENGTH(elt), i + 1 == n);
  }
  tidy(b);
  return true;
}

// `parts` is a character vector, or a list of them. Returns NULL for a list
// with other elements, or with strings that are not in UTF-8.
// [[export]]
extern "C" SEXP fs_path_join_(SEXP parts) {
  Buf b = {};
  if (TYPEOF(parts) == STRSXP) {
    return Rf_ScalarString(join_strings(parts, &b) ? make_char(&b) : NA_STRING);
  }
  if (TYPEOF(parts) != VECSXP) {
    return R_NilValue;
  }

  const R_xlen_t n = Rf_xlength(parts);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));
  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    SEXP x = VECTOR_ELT(parts, i);
    bool supported = TYPEOF(x) == STRSXP;
    for (R_xlen_t j = 0; supported && j < Rf_xlength(x); ++j) {
      supported = STRING_ELT(x, j) == NA_STRING || is_utf8(STRING_ELT(x, j));
    }
    if (!supported) {
      UNPROTECT(1);
      return R_NilValue;
    }
    if (join_strings(x, &b)) {
      tidy(&b);
      SET_STRING_ELT(out, i, make_char(&b));
    } else {
      SET_STRING_ELT(out, i, NA_STRING);
    }
  }

  UNPROTECT(1);
  return out;
}
