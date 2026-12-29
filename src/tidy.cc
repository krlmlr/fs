#include <cctype>
#include <cstddef>
#include <string>

// Rinternals.h would otherwise define a macro `length()`
#define R_NO_REMAP
#include "R.h"
#include "Rinternals.h"
#include "tidy.h"
#include "utils.h"

char* tidy_buffer::reserve(size_t n) {
  if (n > size) {
    size = n > 2 * size ? n : 2 * size;
    data = R_alloc(size, 1);
  }
  return data;
}

// Whether the path starts with a drive, e.g. "C:".
static bool has_drive(const char* x, size_t n) {
  return n >= 2 &&
         ((x[0] >= 'A' && x[0] <= 'Z') || (x[0] >= 'a' && x[0] <= 'z')) &&
         x[1] == ':';
}

size_t tidy_path(const char* in, size_t n, char* out) {
  size_t len = 0;
  char prev = '\0';
  size_t i = 0;
  while (i < n) {
    char curr = in[i++];

    // convert `\\` to `/`
    if (curr == '\\') {
      curr = '/';
    }

    // convert multiple // to single /, as long as they are not at the start
    // (when they could be UNC paths).
    if (i > 2 && prev == '/' && curr == '/') {
      while (i < n && prev == '/' && curr == '/') {
        prev = curr;
        curr = in[i++];
      }
      if (i == n && curr == '/') {
        break;
      }
    }

    prev = curr;
    out[len++] = prev;
  }

  if (has_drive(out, len)) {
    // Ensure the first letter is capitalized
    out[0] = toupper(out[0]);

    // Append a / if this is a root path
    if (len == 2) {
      out[len++] = '/';
    } else if (len > 3 && out[len - 1] == '/') {
      --len;
    }
  } else if (len > 1 && out[len - 1] == '/') {
    // Remove trailing / from paths (that aren't also the beginning)
    --len;
  }

  out[len] = '\0';
  return len;
}

std::string path_tidy_(const std::string& in) {
  std::string out(in.length() + 2, '\0');
  out.resize(tidy_path(in.data(), in.length(), &out[0]));
  return out;
}

// [[export]]
extern "C" SEXP fs_tidy_(SEXP path) {
  SEXP out = PROTECT(Rf_allocVector(STRSXP, Rf_xlength(path)));
  tidy_buffer buf;

  for (R_xlen_t i = 0; i < Rf_xlength(out); ++i) {
    if (STRING_ELT(path, i) == R_NaString) {
      SET_STRING_ELT(out, i, R_NaString);
    } else {
      SEXP x = STRING_ELT(path, i);
      char* tidied = buf.reserve((size_t)LENGTH(x) + 2);
      size_t len = tidy_path(CHAR(x), LENGTH(x), tidied);
      SET_STRING_ELT(out, i, Rf_mkCharLenCE(tidied, len, CE_UTF8));
    }
  }

  UNPROTECT(1);
  return out;
}
