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

static void check_path_length(size_t len) {
  if (len > PATH_MAX) {
    Rf_error("Total path length must be less than PATH_MAX: %i", PATH_MAX);
  }
}

// [[export]]
extern "C" SEXP fs_path_(SEXP paths, SEXP ext_sxp) {
  R_xlen_t max_row = 0;
  R_xlen_t max_col = Rf_xlength(paths);
  char buf[PATH_MAX + 1]; // room for the terminating null
  char* b = buf;
  if (max_col == 0) {
    return Rf_allocVector(STRSXP, 0);
  }
  for (R_xlen_t c = 0; c < max_col; ++c) {
    R_xlen_t len = Rf_xlength(VECTOR_ELT(paths, c));
    if (len == 0) {
      return Rf_allocVector(STRSXP, 0);
    }
    if (len > max_row) {
      max_row = len;
    }
  }

  R_xlen_t ext_len = Rf_xlength(ext_sxp);
  if (ext_len == 0) {
    return Rf_allocVector(STRSXP, 0);
  } else if (ext_len > max_row) {
    max_row = ext_len;
  }

  SEXP out = PROTECT(Rf_allocVector(STRSXP, max_row));
  for (R_xlen_t r = 0; r < max_row; ++r) {
    check_interrupt(r);
    bool has_na = false;
    b = buf;
    for (R_xlen_t c = 0; c < max_col; ++c) {
      R_xlen_t k = Rf_xlength(VECTOR_ELT(paths, c));
      if (k > 0) {
        SEXP str = STRING_ELT(VECTOR_ELT(paths, c), r % k);
        if (str == NA_STRING) {
          has_na = true;
          break;
        }
        int str_len = LENGTH(str);
        check_path_length(b - buf + str_len);

        const char* s = CHAR(str);
        strncpy(b, s, str_len);
        b += str_len;

        bool trailing_slash =
            (b > buf) && (*(b - 1) == '/' || *(b - 1) == '\\');
        if (!(trailing_slash || c == (max_col - 1))) {
          check_path_length(b - buf + 1);
          *b++ = '/';
        }
      }
    }
    if (has_na) {
      SET_STRING_ELT(out, r, NA_STRING);
    } else {
      const char* ext = CHAR(STRING_ELT(ext_sxp, r % ext_len));
      size_t ext_size = strlen(ext);
      if (ext_size > 0) {
        check_path_length(b - buf + 1 + ext_size);
        *b++ = '.';
        memcpy(b, ext, ext_size);
        b += ext_size;
      }
      *b = '\0';
      SET_STRING_ELT(out, r, Rf_mkCharCE(buf, CE_UTF8));
    }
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
