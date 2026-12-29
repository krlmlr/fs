#include <cctype>
#include <cstddef>
#include <cstdint>
#include <cstring>
#include <string>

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

// The checks below run for every path, so they look at eight bytes at a time.
static const uint64_t EACH_BYTE = 0x0101010101010101ULL;

static uint64_t load_word(const char* p) {
  uint64_t word;
  memcpy(&word, p, sizeof(word));
  return word;
}

// Whether at least one of the eight bytes is zero.
static bool has_zero_byte(uint64_t word) {
  return ((word - EACH_BYTE) & ~word & (EACH_BYTE * 0x80)) != 0;
}

bool is_tidy(const char* in, size_t n) {
  if (has_drive(in, n)) {
    // Root paths need a trailing slash, everything else must not have one
    if (in[0] >= 'a' || n == 2 || (n > 3 && in[n - 1] == '/')) {
      return false;
    }
  } else if (n > 1 && in[n - 1] == '/') {
    return false;
  }

  if ((n > 0 && in[0] == '\\') || (n > 1 && in[1] == '\\')) {
    return false;
  }

  // Double slashes at the start could be UNC paths, so skip these.
  // Compare each byte with the one before it.
  size_t i = 2;
  for (; i + 8 <= n; i += 8) {
    uint64_t curr = load_word(in + i);
    uint64_t prev = load_word(in + i - 1);
    if (has_zero_byte(curr ^ (EACH_BYTE * '\\')) ||
        has_zero_byte(
            (curr ^ (EACH_BYTE * '/')) | (prev ^ (EACH_BYTE * '/')))) {
      return false;
    }
  }
  for (; i < n; ++i) {
    if (in[i] == '\\' || (in[i] == '/' && in[i - 1] == '/')) {
      return false;
    }
  }
  return true;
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

bool is_ascii(const char* x, size_t n) {
  uint64_t all = 0;
  size_t i = 0;
  for (; i + 8 <= n; i += 8) {
    all |= load_word(x + i);
  }
  for (; i < n; ++i) {
    all |= (unsigned char)x[i];
  }
  return (all & (EACH_BYTE * 0x80)) == 0;
}

bool is_utf8(SEXP x) {
  cetype_t enc = Rf_getCharCE(x);
  return enc == CE_UTF8 || (enc == CE_NATIVE && is_ascii(CHAR(x), LENGTH(x)));
}

SEXP tidy_charsxp(SEXP x, tidy_buffer* buf) {
  if (x == R_NaString) {
    return x;
  }
  const char* p = CHAR(x);
  size_t n = LENGTH(x);
  if (is_tidy(p, n)) {
    return is_utf8(x) ? x : Rf_mkCharLenCE(p, n, CE_UTF8);
  }
  char* out = buf->reserve(n + 2);
  size_t len = tidy_path(p, n, out);
  return Rf_mkCharLenCE(out, len, CE_UTF8);
}

SEXP alloc_fs_path(R_xlen_t n) {
  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));
  SEXP cls = PROTECT(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(cls, 0, Rf_mkChar("fs_path"));
  SET_STRING_ELT(cls, 1, Rf_mkChar("character"));
  Rf_classgets(out, cls);
  UNPROTECT(2);
  return out;
}

// [[export]]
extern "C" SEXP fs_tidy_(SEXP path) {
  R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(alloc_fs_path(n));
  tidy_buffer buf;

  for (R_xlen_t i = 0; i < n; ++i) {
    SET_STRING_ELT(out, i, tidy_charsxp(STRING_ELT(path, i), &buf));
  }

  UNPROTECT(1);
  return out;
}

// [[export]]
extern "C" SEXP fs_is_absolute_(SEXP path) {
  R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(Rf_allocVector(LGLSXP, n));
  int* res = LOGICAL(out);

  for (R_xlen_t i = 0; i < n; ++i) {
    SEXP x = STRING_ELT(path, i);
    const char* p = CHAR(x);
    res[i] = x != R_NaString &&
             (p[0] == '~' || p[0] == '/' || has_drive(p, LENGTH(x)));
  }

  UNPROTECT(1);
  return out;
}
