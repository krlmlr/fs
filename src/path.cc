#include <libgen.h>

#include <cstdlib>
#include <cstring>

#include "R.h"
#include "Rinternals.h"
#include "error.h"
#include "tidy.h"

#include "uv.h"

#undef ERROR


// [[export]]
extern "C" SEXP fs_realize_(SEXP path) {
  SEXP out = PROTECT(Rf_allocVector(STRSXP, Rf_xlength(path)));

  for (R_xlen_t i = 0; i < Rf_xlength(out); ++i) {
    check_interrupt(i);
    uv_fs_t req;
    const char* p = CHAR(STRING_ELT(path, i));
    uv_fs_realpath(uv_default_loop(), &req, p, NULL);
    stop_for_error(req, "Failed to realize '%s'", p);
    SET_STRING_ELT(out, i, Rf_mkChar((const char*)req.ptr));
    uv_fs_req_cleanup(&req);
  }

  UNPROTECT(1);
  return out;
}

// Appends `n` bytes to the path of length `len` in `buf`, and updates `len`.
// Fails if the path gets longer than PATH_MAX, the size of `buf`.
static void append_path(char* buf, size_t* len, const char* s, size_t n) {
  if (n > PATH_MAX - *len) {
    Rf_error("Total path length must be less than PATH_MAX: %i", PATH_MAX);
  }
  memcpy(buf + *len, s, n);
  *len += n;
}

// [[export]]
extern "C" SEXP fs_path_(SEXP paths, SEXP ext_sxp) {
  R_xlen_t max_row = 0;
  R_xlen_t max_col = Rf_xlength(paths);
  if (max_col == 0) {
    return Rf_allocVector(STRSXP, 0);
  }
  R_xlen_t* lens = (R_xlen_t*)R_alloc(max_col, sizeof(R_xlen_t));
  for (R_xlen_t c = 0; c < max_col; ++c) {
    lens[c] = Rf_xlength(VECTOR_ELT(paths, c));
    if (lens[c] == 0) {
      return Rf_allocVector(STRSXP, 0);
    }
    if (lens[c] > max_row) {
      max_row = lens[c];
    }
  }

  R_xlen_t ext_len = Rf_xlength(ext_sxp);
  if (ext_len == 0) {
    return Rf_allocVector(STRSXP, 0);
  } else if (ext_len > max_row) {
    max_row = ext_len;
  }

  char buf[PATH_MAX];
  char tidied[PATH_MAX + 2];
  SEXP out = PROTECT(Rf_allocVector(STRSXP, max_row));
  for (R_xlen_t r = 0; r < max_row; ++r) {
    check_interrupt(r);
    bool has_na = false;
    size_t len = 0;
    for (R_xlen_t c = 0; c < max_col; ++c) {
      SEXP str =
          STRING_ELT(VECTOR_ELT(paths, c), lens[c] == 1 ? 0 : r % lens[c]);
      if (str == NA_STRING) {
        has_na = true;
        break;
      }
      append_path(buf, &len, CHAR(str), LENGTH(str));

      bool trailing_slash =
          len > 0 && (buf[len - 1] == '/' || buf[len - 1] == '\\');
      if (!trailing_slash && c < max_col - 1) {
        append_path(buf, &len, "/", 1);
      }
    }
    if (has_na) {
      SET_STRING_ELT(out, r, NA_STRING);
      continue;
    }
    SEXP ext = STRING_ELT(ext_sxp, ext_len == 1 ? 0 : r % ext_len);
    if (LENGTH(ext) > 0) {
      append_path(buf, &len, ".", 1);
      append_path(buf, &len, CHAR(ext), LENGTH(ext));
    }
    // The caller tidies the result, which is cheap if it is tidy already.
    // A few paths change again if tidied twice, so leave these to the caller.
    const char* res = buf;
    if (!is_tidy(buf, len)) {
      size_t tidied_len = tidy_path(buf, len, tidied);
      if (is_tidy(tidied, tidied_len)) {
        res = tidied;
        len = tidied_len;
      }
    }
    SET_STRING_ELT(out, r, Rf_mkCharLenCE(res, len, CE_UTF8));
  }

  UNPROTECT(1);

  return out;
}

// Sets the destination with the source and translates slashes if needed
void set_path(
    char* destination,
    const char* source,
    size_t start = 0,
    size_t size = PATH_MAX) {
  size_t i = 0;
  // Keep room for the terminating NUL
  for (; (i + start) < size - 1 && source[i] != '\0'; ++i) {
    if (source[i] == '\\') {
      destination[start + i] = '/';
    } else {
      destination[start + i] = source[i];
    }
  }
  destination[start + i] = '\0';
}

// Appends `n` characters of `source`, of which the first one becomes a slash
static void
append_component(char (&destination)[PATH_MAX], const char* source, size_t n) {
  size_t start = strlen(destination);
  size_t available = PATH_MAX - 1 - start;
  if (available == 0) {
    return;
  }
  strncat(destination, source, n < available ? n : available);
  destination[start] = '/';
}

// Expands a path starting with `~` into `home`, and returns the result, which
// is `p` itself if there is no home directory.
static const char* expand_windows(const char* p, char (&home)[PATH_MAX]) {
  size_t np = strlen(p);
  size_t i = strcspn(p, "/\\");

  const char* env;
  home[0] = '\0';

  if ((env = getenv("R_FS_HOME"))) {
    set_path(home, env);
  } else if ((env = getenv("USERPROFILE"))) {
    set_path(home, env);
  } else {
    env = getenv("HOMEDRIVE");
    if (env) {
      set_path(home, env);
    }
    env = getenv("HOMEPATH");
    if (!env) {
      return p;
    }
    set_path(home, env, strlen(home), PATH_MAX);
  }

  // # ~user case
  if (i != 1) {
    char home_dir[PATH_MAX];
    strcpy(home_dir, home);
    // dirname() may return a pointer into its argument
    set_path(home, dirname(home_dir));

    // only copy enough characters to i
    append_component(home, p, i);
  }
  if (np > i) {
    append_component(home, p + i, np - i);
  }

  return home;
}

// Whether to look for the home directory like on Windows, which is the case if
// R_FS_HOME is set or if on windows (see also `is_windows()` in R).
static bool use_windows_home() {
#ifdef __WIN32
  return true;
#else
  const char* home = getenv("R_FS_HOME");
  if (home != NULL && home[0] != '\0') {
    return true;
  }
  // mock for tests
  const char* mock = getenv("FS_IS_WINDOWS");
  return mock != NULL && strcmp(mock, "TRUE") == 0;
#endif
}

// Expands and tidies paths. `windows_sxp` is `NA` to choose the definition of
// the home directory from the environment.
// [[export]]
extern "C" SEXP fs_expand_(SEXP path_sxp, SEXP windows_sxp) {
  R_xlen_t n = Rf_xlength(path_sxp);
  SEXP out = PROTECT(alloc_fs_path(n));
  tidy_buffer buf;
  char home[PATH_MAX];

  int windows = LOGICAL(windows_sxp)[0];

  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    SEXP path = STRING_ELT(path_sxp, i);
    if (CHAR(path)[0] != '~') {
      SET_STRING_ELT(out, i, tidy_charsxp(path, &buf));
      continue;
    }
    // Only paths with `~` need the environment, read it once per call
    if (windows == NA_LOGICAL) {
      windows = use_windows_home();
    }
    // This can point to a static buffer, so finish with it before the next one
    const char* p = windows ? expand_windows(CHAR(path), home)
                            : R_ExpandFileName(CHAR(path));
    size_t len = strlen(p);
    char* tidied = buf.reserve(len + 2);
    len = tidy_path(p, len, tidied);
    SET_STRING_ELT(out, i, Rf_mkCharLenCE(tidied, len, CE_UTF8));
  }

  UNPROTECT(1);
  return out;
}
