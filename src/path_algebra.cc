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

// The same as is_absolute_path() in R, also for a path that is not tidy
bool is_absolute(const char* s, size_t n) {
  return n > 0 &&
         (s[0] == '/' || s[0] == '\\' || s[0] == '~' || has_drive(s, n));
}

// Splits a tidy path. The first component is "/" for a rooted path,
// "//server" for a UNC path and "C:" for a drive.
void split(const char* s, size_t n, Segs* g, bool drop_dots) {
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
    if (drop_dots && is_dot(g->v[g->n - 1])) {
      --g->n;
    }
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
  // `s` can point into `b`, see normalize()
  memmove(b->s + b->n, s, n);
  b->n += n;
  if (!last &&
      !(b->n > 0 && (b->s[b->n - 1] == '/' || b->s[b->n - 1] == '\\'))) {
    check_length(b->n + 1);
    b->s[b->n++] = '/';
  }
}

// Whether normalize() would leave the path alone, so that it need not be split
// and joined. Can be false for a normal path like "..a", this only costs time.
bool is_normal(const char* s, size_t n) {
  // normalize() fails for a path that is too long
  if (n == 0 || n > PATH_MAX) {
    return false;
  }
  // Dots first: this stops early if there is something to normalize
  const char* end = s + n;
  const char* p = s;
  while ((p = (const char*)memchr(p, '.', end - p)) != NULL) {
    const bool is_first = p == s || p[-1] == '/';
    ++p;
    // Any component that could be "." or ".."
    if (is_first && (p == end || *p == '/' || *p == '.')) {
      return false;
    }
  }
  return is_tidy(s, n);
}

// path_norm() in place, `g` is scratch space. The callers skip it for a path
// that is_normal(), so that no path is checked twice.
void normalize(Buf* b, Segs* g) {
  tidy(b);
  split(b->s, b->n, g, true);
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
  // If nothing is left, the last component at the bottom of the stack stays:
  // "a/.." gives "a".
  if (size == 0) {
    size = 1;
  }

  // Safe in place: no component moves to the right, because each needs its own
  // bytes and at most one slash (none after a root "/"). The root is only added
  // if the first component was popped, which leaves room before v[0]. If the
  // buffer grows, the components still point into the old block, which R keeps.
  const bool add_root = is_abs && !seg_equal(v[0], first);
  b->n = 0;
  if (add_root) {
    append(b, first.s, first.n, false);
  }
  for (size_t i = 0; i < size; ++i) {
    append(b, v[i].s, v[i].n, i + 1 == size);
  }
  // Once for the joined path, once for the vector of all paths
  tidy(b);
  tidy(b);
}

// path_abs() in place, for an absolute path or one joined with its start
void make_absolute(Buf* b, Segs* g) {
  if (!is_normal(b->s, b->n)) {
    normalize(b, g);
    tidy(b);
  }
}

// The starting directory of path_abs(), not known if it needs the working
// directory and there is none.
struct Start {
  Buf path;
  bool is_na;
  bool is_known;
};

// `start` must be zero-initialized, `g` is scratch space.
void init_start(Start* start, SEXP start_sxp, SEXP wd_sxp, Segs* g) {
  // Protected as in join_strings()
  SEXP x = PROTECT(STRING_ELT(start_sxp, 0));
  start->is_na = x == NA_STRING;
  start->is_known = true;
  if (start->is_na) {
    UNPROTECT(1);
    return;
  }
  if (is_absolute(CHAR(x), LENGTH(x))) {
    buf_set(&start->path, CHAR(x), LENGTH(x));
    UNPROTECT(1);
    return;
  }
  if (Rf_xlength(wd_sxp) == 0) {
    start->is_known = false;
    UNPROTECT(1);
    return;
  }
  SEXP wd = PROTECT(STRING_ELT(wd_sxp, 0));
  append(&start->path, CHAR(wd), LENGTH(wd), false);
  append(&start->path, CHAR(x), LENGTH(x), true);
  UNPROTECT(2);
  tidy(&start->path);
  normalize(&start->path, g);
}

// path_abs() of one element, returns false if the result is missing
bool absolute(SEXP x, const Start* start, Buf* b, Segs* g) {
  if (x == NA_STRING) {
    return false;
  }
  if (is_absolute(CHAR(x), LENGTH(x))) {
    buf_set(b, CHAR(x), LENGTH(x));
  } else {
    if (start->is_na) {
      return false;
    }
    if (!start->is_known) {
      Rf_error("Can't determine the current working directory");
    }
    b->n = 0;
    append(b, start->path.s, start->path.n, false);
    append(b, CHAR(x), LENGTH(x), true);
    tidy(b);
  }
  make_absolute(b, g);
  return true;
}

// Splits the normalized path, the components point into `b`.
void normalized_parts(const char* s, size_t n, Buf* b, Segs* g) {
  buf_set(b, s, n);
  if (!is_normal(s, n)) {
    normalize(b, g);
    tidy(b);
  }
  split(b->s, b->n, g, true);
}

// The number of components at the start that are the same
size_t count_common(const Segs* x, const Segs* y) {
  size_t n = 0;
  while (n < x->n && n < y->n && seg_equal(x->v[n], y->v[n])) {
    ++n;
  }
  return n;
}

// path_join() of the first `n` components, which must not point into `b`
void join_segs(const Segs* g, size_t n, Buf* b) {
  buf_set(b, "", 0);
  for (size_t i = 0; i < n; ++i) {
    append(b, g->v[i].s, g->v[i].n, i + 1 == n);
  }
  tidy(b);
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

// Expects a character vector from enc2utf8().
// [[export]]
extern "C" SEXP fs_path_norm_(SEXP path) {
  R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(alloc_fs_path(n));
  Buf b = {};
  Segs g = {};

  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    // Protected as in join_strings()
    SEXP x = PROTECT(STRING_ELT(path, i));
    if (x == NA_STRING || (is_normal(CHAR(x), LENGTH(x)) && is_utf8(x))) {
      SET_STRING_ELT(out, i, x);
      UNPROTECT(1);
      continue;
    }
    buf_set(&b, CHAR(x), LENGTH(x));
    UNPROTECT(1);
    normalize(&b, &g);
    SET_STRING_ELT(out, i, make_char(&b));
  }

  UNPROTECT(1);
  return out;
}

// Expects character vectors from enc2utf8(), `start_sxp` has one element.
// `wd_sxp` is empty if there is no working directory.
// [[export]]
extern "C" SEXP fs_path_abs_(SEXP path, SEXP start_sxp, SEXP wd_sxp) {
  R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(alloc_fs_path(n));
  Buf b = {};
  Segs g = {};
  Start start = {};
  init_start(&start, start_sxp, wd_sxp, &g);

  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    // Protected as in join_strings()
    SEXP x = PROTECT(STRING_ELT(path, i));
    bool found = absolute(x, &start, &b, &g);
    // Returning `x` itself saves the lookup in R's string cache
    const bool is_same = found && b.n == (size_t)LENGTH(x) &&
                         memcmp(b.s, CHAR(x), b.n) == 0 && is_utf8(x);
    UNPROTECT(1);
    SET_STRING_ELT(out, i, !found ? NA_STRING : is_same ? x : make_char(&b));
  }

  UNPROTECT(1);
  return out;
}

// Expects paths from path_expand(), `start_sxp` has one element.
// `wd_sxp` is empty if there is no working directory.
// The result has one element if `start_sxp` is missing.
// [[export]]
extern "C" SEXP fs_path_rel_(SEXP path, SEXP start_sxp, SEXP wd_sxp) {
  if (STRING_ELT(start_sxp, 0) == NA_STRING) {
    SEXP out = PROTECT(alloc_fs_path(1));
    SET_STRING_ELT(out, 0, NA_STRING);
    UNPROTECT(1);
    return out;
  }

  R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(alloc_fs_path(n));
  Buf from = {}, from_norm = {}, b = {}, b_norm = {}, res = {};
  Segs g_from = {}, g_from_norm = {}, g = {}, g_norm = {}, rel = {};
  // Both arguments are relative to the working directory
  Start wd = {};
  init_start(&wd, PROTECT(Rf_mkString(".")), wd_sxp, &g);
  // Protected as in join_strings()
  absolute(PROTECT(STRING_ELT(start_sxp, 0)), &wd, &from, &g);
  UNPROTECT(1);
  // Mixed slashes and backslashes can leave dots in an absolute path, so the
  // common part is that of the normalized paths.
  normalized_parts(from.s, from.n, &from_norm, &g_from_norm);
  tidy(&from);
  split(from.s, from.n, &g_from, false);

  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    bool found = absolute(PROTECT(STRING_ELT(path, i)), &wd, &b, &g);
    UNPROTECT(1);
    if (!found) {
      SET_STRING_ELT(out, i, NA_STRING);
      continue;
    }
    normalized_parts(b.s, b.n, &b_norm, &g_norm);
    tidy(&b);
    split(b.s, b.n, &g, false);

    // Up to the common path, and down from there
    size_t n_common = count_common(&g_from_norm, &g_norm);
    rel.n = 0;
    for (size_t j = n_common; j < g_from.n; ++j) {
      segs_push(&rel, "..", 2);
    }
    for (size_t j = n_common; j < g.n; ++j) {
      segs_push(&rel, g.v[j].s, g.v[j].n);
    }
    if (rel.n == 0) {
      segs_push(&rel, ".", 1);
    }
    join_segs(&rel, rel.n, &res);
    // The second pass, for the vector of all paths
    tidy(&res);
    SET_STRING_ELT(out, i, make_char(&res));
  }

  UNPROTECT(2);
  return out;
}

// Expects a character vector from enc2utf8() with at least one element.
// [[export]]
extern "C" SEXP fs_path_common_(SEXP path) {
  R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(alloc_fs_path(1));
  Buf first = {}, b = {};
  Segs common = {}, g = {};

  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    // Protected as in join_strings()
    SEXP x = PROTECT(STRING_ELT(path, i));
    // is.na() in R does not see a missing level of a factor
    if (x == NA_STRING) {
      SET_STRING_ELT(out, 0, x);
      UNPROTECT(2);
      return out;
    }
    if (i == 0) {
      normalized_parts(CHAR(x), LENGTH(x), &first, &common);
    } else {
      normalized_parts(CHAR(x), LENGTH(x), &b, &g);
      common.n = count_common(&common, &g);
    }
    UNPROTECT(1);
  }

  join_segs(&common, common.n, &b);
  SET_STRING_ELT(out, 0, make_char(&b));
  UNPROTECT(1);
  return out;
}

// Expects paths from path_expand(), both arguments are recycled.
// The result has the length of `path` if `parent` is empty.
// Returns NULL if absolute and relative paths are mixed.
// [[export]]
extern "C" SEXP fs_path_has_parent_(SEXP path, SEXP parent) {
  R_xlen_t n_path = Rf_xlength(path);
  R_xlen_t n_parent = Rf_xlength(parent);
  R_xlen_t n = n_path == 1 && n_parent > 0 ? n_parent : n_path;
  SEXP out = PROTECT(Rf_allocVector(LGLSXP, n));
  int* res = LOGICAL(out);
  Buf bx = {}, by = {}, common = {};
  Segs gx = {}, gy = {};
  // Protected, so that no other string can get the same address
  SEXP prev_x = R_NilValue, prev_y = R_NilValue;
  PROTECT_INDEX ipx, ipy;
  PROTECT_WITH_INDEX(prev_x, &ipx);
  PROTECT_WITH_INDEX(prev_y, &ipy);

  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    if (n_parent == 0) {
      res[i] = FALSE;
      continue;
    }
    // Protected as in join_strings()
    SEXP x = PROTECT(STRING_ELT(path, n_path == 1 ? 0 : i));
    SEXP y = PROTECT(STRING_ELT(parent, n_parent == 1 ? 0 : i));
    if (x == NA_STRING || y == NA_STRING) {
      // The common path is missing as well, and compared with the parent
      res[i] = y == NA_STRING;
      UNPROTECT(2);
      continue;
    }
    // The home directory, and thus an expanded path, can be relative
    if (is_absolute(CHAR(x), LENGTH(x)) != is_absolute(CHAR(y), LENGTH(y))) {
      UNPROTECT(5);
      return R_NilValue;
    }
    // A recycled path is split only once
    if (x != prev_x) {
      normalized_parts(CHAR(x), LENGTH(x), &bx, &gx);
      REPROTECT(prev_x = x, ipx);
    }
    if (y != prev_y) {
      normalized_parts(CHAR(y), LENGTH(y), &by, &gy);
      REPROTECT(prev_y = y, ipy);
    }
    join_segs(&gx, count_common(&gx, &gy), &common);
    res[i] = common.n == (size_t)LENGTH(y) &&
             memcmp(common.s, CHAR(y), common.n) == 0;
    UNPROTECT(2);
  }

  UNPROTECT(3);
  return out;
}

// Whether all strings are ASCII, a missing value counts as ASCII.
// [[export]]
extern "C" SEXP fs_all_ascii_(SEXP x) {
  R_xlen_t n = Rf_xlength(x);
  for (R_xlen_t i = 0; i < n; ++i) {
    SEXP elt = STRING_ELT(x, i);
    if (!is_ascii(CHAR(elt), LENGTH(elt))) {
      return Rf_ScalarLogical(FALSE);
    }
  }
  return Rf_ScalarLogical(TRUE);
}

// Expects tidy paths in valid UTF-8.
// [[export]]
extern "C" SEXP fs_path_split_(SEXP path) {
  R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(Rf_allocVector(VECSXP, n));
  Segs g = {};

  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    SEXP x = STRING_ELT(path, i);
    if (x == NA_STRING) {
      SET_VECTOR_ELT(out, i, Rf_ScalarString(x));
      continue;
    }
    split(CHAR(x), LENGTH(x), &g, false);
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
    check_interrupt(i);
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
