#include <cstring>
#include <sys/stat.h>

#include "error.h"
#include "utils.h"
#include "uv.h"

#undef ERROR

static bool is_dir_or_link(const char* p) {
  uv_dirent_type_t t = get_dirent_type(p);
  return t == UV_DIRENT_DIR || t == UV_DIRENT_LINK;
}

// mkdir() applies the umask, so the mode has to be set explicitly.
static void set_dir_mode(const char* p, mode_t mode) {
  uv_fs_t req;
  uv_fs_chmod(uv_default_loop(), &req, p, mode, NULL);
  stop_for_error(req, "Failed to set permissions for directory '%s'", p);
  uv_fs_req_cleanup(&req);
}

static void make_dir(const char* p, mode_t mode, bool is_last) {
  uv_fs_t req;
  int res = uv_fs_mkdir(uv_default_loop(), &req, p, mode, NULL);
  // This keeps the result
  uv_fs_req_cleanup(&req);

  if (res == UV_EEXIST && is_dir_or_link(p)) {
    // Succeed silently if the directory already exists
    return;
  }

  if (res == UV_EPERM && !is_last) {
    // Succeed silently if we do not have permissions to create the directory
    // and it is not the last directory we are trying to create. (In this case
    // we assume the directory already exists).
    return;
  }

  stop_for_error(req, "Failed to make directory '%s'", p);
  set_dir_mode(p, mode);
}

// [[export]]
extern "C" SEXP fs_mkdir_(SEXP path, SEXP mode_sxp) {
  mode_t mode = INTEGER(mode_sxp)[0];

  R_xlen_t n = Rf_xlength(path);
  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    make_dir(CHAR(STRING_ELT(path, i)), mode, i == n - 1);
  }

  return R_NilValue;
}

// The part of a tidy path that is never created if more components follow:
// the root, a drive, the server of an UNC path, or an unknown `~user`.
static size_t root_length(const char* p) {
  char first = p[0] | 0x20; // Lower case
  bool is_drive = first >= 'a' && first <= 'z' && p[1] == ':';
  bool is_unc = p[0] == '/' && p[1] == '/';

  if (is_drive || is_unc || p[0] == '~') {
    size_t start = is_unc ? 2 : 0;
    return start + strcspn(p + start, "/");
  }
  return 0;
}

static bool has_parent_component(const char* p) {
  for (const char* s = strstr(p, ".."); s != NULL; s = strstr(s + 1, "..")) {
    if ((s == p || s[-1] == '/') && (s[2] == '/' || s[2] == '\0')) {
      return true;
    }
  }
  return false;
}

// Creates directories including their parents, `path` must be tidy.
// [[export]]
extern "C" SEXP fs_dir_create_(SEXP path, SEXP mode_sxp) {
  mode_t mode = INTEGER(mode_sxp)[0];

  for (R_xlen_t i = 0; i < Rf_xlength(path); ++i) {
    check_interrupt(i);

    const void* vmax = vmaxget();
    size_t len = LENGTH(STRING_ELT(path, i));
    char* p = R_alloc(len + 1, sizeof(char));
    memcpy(p, CHAR(STRING_ELT(path, i)), len + 1);
    if (len == 3 && p[1] == ':' && p[2] == '/') {
      // Only the root of a drive has a trailing slash
      p[2] = '\0';
    }

    // Usually only the last component is missing, or nothing at all. Do not try
    // with `..`: Windows ignores the component before it, but it is created
    // too.
    int res = UV_ENOENT;
    if (!has_parent_component(p)) {
      uv_fs_t req;
      res = uv_fs_mkdir(uv_default_loop(), &req, p, mode, NULL);
      uv_fs_req_cleanup(&req);
    }
    if (res == 0) {
      set_dir_mode(p, mode);
    } else if (res != UV_EEXIST || !is_dir_or_link(p)) {
      // Otherwise start from the top. This also finds the component to blame.
      size_t root = root_length(p);
      for (char* sep = strchr(p + (root > 0 ? root : p[0] == '/'), '/');
           sep != NULL;
           sep = strchr(sep + 1, '/')) {
        if (sep == p + root && root > 0) {
          continue;
        }
        *sep = '\0';
        make_dir(p, mode, false);
        *sep = '/';
      }
      make_dir(p, mode, true);
    }

    vmaxset(vmax);
  }

  return R_NilValue;
}

static bool all_octal(SEXP x) {
  if (TYPEOF(x) != STRSXP) {
    return false;
  }
  for (R_xlen_t i = 0; i < Rf_xlength(x); ++i) {
    size_t len = LENGTH(STRING_ELT(x, i));
    if (len == 0 || len > 4 ||
        strspn(CHAR(STRING_ELT(x, i)), "01234567") != len) {
      return false;
    }
  }
  return true;
}

// Queries the file that uv_fs_chmod() changes: the target of a link, but the
// link itself on Windows.
static int stat_for_chmod(uv_fs_t* req, const char* p) {
#ifdef __WIN32
  return uv_fs_lstat(uv_default_loop(), req, p, NULL);
#else
  int res = uv_fs_stat(uv_default_loop(), req, p, NULL);
  if (res == UV_ELOOP) {
    // For a loop of links, uv_fs_chmod() fails for the same reason. Leave the
    // error to it, as for a link to a missing file. This is not safe for other
    // errors: changing an earlier file can give access to the target.
    uv_fs_req_cleanup(req);
    res = uv_fs_lstat(uv_default_loop(), req, p, NULL);
    if (res >= 0) {
      return UV_ENOENT;
    }
  }
  return res;
#endif
}

// The current modes that `new_mode` is applied to, NA for missing files. Octal
// modes replace the current mode, there is no need to know it.
// [[export]]
extern "C" SEXP fs_modes_(SEXP path, SEXP new_mode) {
  R_xlen_t n = Rf_xlength(path);
  SEXP out = PROTECT(Rf_allocVector(INTSXP, n));
  int* modes = INTEGER(out);

  if (all_octal(new_mode)) {
    if (n > 0) {
      memset(modes, 0, n * sizeof(int));
    }
    UNPROTECT(1);
    return out;
  }

  for (R_xlen_t i = 0; i < n; ++i) {
    check_interrupt(i);
    uv_fs_t req;
    const char* p = CHAR(STRING_ELT(path, i));
    int res = stat_for_chmod(&req, p);
    if (res == UV_ENOENT || res == UV_ENOTDIR) {
      modes[i] = NA_INTEGER;
    } else {
      stop_for_error(req, "Failed to stat '%s'", p);
      modes[i] = req.statbuf.st_mode;
    }
    uv_fs_req_cleanup(&req);
  }

  UNPROTECT(1);
  return out;
}
