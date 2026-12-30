#pragma once

#include <cstddef>

// Rinternals.h would otherwise define a macro `length()`
#define R_NO_REMAP
#include "R.h"
#include "Rinternals.h"

// A growable character buffer. It lives on the C stack and falls back to
// memory from R_alloc(), so an R error can never leak it.
struct tidy_buffer {
  char stack[1024];
  char* data;
  size_t size;
  tidy_buffer() : data(stack), size(sizeof(stack)) {}
  char* reserve(size_t n);
};

// Whether the path starts with a drive, e.g. "C:".
// Inline, because it runs for every path.
inline bool has_drive(const char* x, size_t n) {
  return n >= 2 &&
         ((x[0] >= 'A' && x[0] <= 'Z') || (x[0] >= 'a' && x[0] <= 'z')) &&
         x[1] == ':';
}

// Whether all bytes are ASCII characters.
bool is_ascii(const char* x, size_t n);

// Whether the encoding mark of `x` is the one Rf_mkCharCE(, CE_UTF8) would set,
// i.e. `x` can be a result as it is.
bool is_utf8(SEXP x);

// Whether tidying the `n` bytes of `in` would leave them unchanged.
bool is_tidy(const char* in, size_t n);

// Tidies the `n` bytes of `in` into `out`, which needs room for `n + 2` bytes
// and can be `in` itself.
// Returns the length of the result, which is NUL terminated.
size_t tidy_path(const char* in, size_t n, char* out);

// Tidies one element of a character vector, and returns `x` itself if there is
// nothing to do. The result is not protected.
SEXP tidy_charsxp(SEXP x, tidy_buffer* buf);

// Allocates an `fs_path` object of length `n`. The result is not protected.
SEXP alloc_fs_path(R_xlen_t n);
