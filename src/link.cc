
#include <cstring>

#ifndef __WIN32
#include <unistd.h>
#endif

#include "R.h"
#include "Rinternals.h"
#include "error.h"
#include "utils.h"

#include "uv.h"

#undef ERROR

// [[export]]
extern "C" SEXP fs_link_create_hard_(SEXP path, SEXP new_path) {
  for (R_xlen_t i = 0; i < Rf_xlength(new_path); ++i) {
    check_interrupt(i);
    uv_fs_t req;
    const char* p = CHAR(STRING_ELT(path, i));
    const char* n = CHAR(STRING_ELT(new_path, i));
    uv_fs_link(uv_default_loop(), &req, p, n, NULL);
    stop_for_error2(req, "Failed to link '%s' to '%s'", p, n);
    uv_fs_req_cleanup(&req);
  }

  return R_NilValue;
}

// [[export]]
extern "C" SEXP fs_link_create_symbolic_(SEXP path, SEXP new_path) {
  for (R_xlen_t i = 0; i < Rf_xlength(new_path); ++i) {
    check_interrupt(i);
    uv_fs_t req;
    const char* p = CHAR(STRING_ELT(path, i));
    const char* n = CHAR(STRING_ELT(new_path, i));

    int flags = 0;
// windows 10 sort of supports file links for non-elevated users, and libuv
// will try the flag, https://github.com/libuv/libuv/issues/1157. But most
// users do not _yet_ have this enabled. In the meantime we will always use
// the directory symlinks instead.
#ifdef __WIN32
    flags = UV_FS_SYMLINK_JUNCTION;
#endif
    uv_fs_symlink(uv_default_loop(), &req, p, n, flags, NULL);
    // This keeps the result
    uv_fs_req_cleanup(&req);
    if (req.result == UV_EEXIST && get_dirent_type(n) == UV_DIRENT_LINK) {
      // check that the link points to where we want to point to
      uv_fs_t l_req;
      uv_fs_readlink(uv_default_loop(), &l_req, n, NULL);
      stop_for_error(l_req, "Failed to read link '%s'", n);
      if (strcmp(path_tidy_((const char*)l_req.ptr).c_str(), p) == 0) {
        uv_fs_req_cleanup(&l_req);
        continue;
      }
      uv_fs_req_cleanup(&l_req);
    }
    stop_for_error2(req, "Failed to link '%s' to '%s'", p, n);
  }

  return R_NilValue;
}

// [[export]]
extern "C" SEXP fs_readlink_(SEXP path) {
  SEXP out = PROTECT(Rf_allocVector(STRSXP, Rf_xlength(path)));
  Rf_setAttrib(out, R_NamesSymbol, path);
#ifndef __WIN32
  size_t size = 1024;
  char* buf = R_alloc(size, 1);
#endif
  for (R_xlen_t i = 0; i < Rf_xlength(path); ++i) {
    check_interrupt(i);
    const char* p = CHAR(STRING_ELT(path, i));
#ifndef __WIN32
    // libuv also calls lstat() or pathconf() for each link, which is slow on
    // macOS.
    ssize_t len = readlink(p, buf, size);
    // A full buffer can mean that the target is truncated
    while (len == (ssize_t)size) {
      // Do not grow without end if a broken file system always fills the buffer
      if (size >= 1024 * 1024) {
        uv_fs_t long_req = {};
        long_req.result = UV_ENAMETOOLONG;
        stop_for_error(long_req, "Failed to read link '%s'", p);
      }
      size *= 2;
      buf = R_alloc(size, 1);
      len = readlink(p, buf, size);
    }
    if (len >= 0) {
      SET_STRING_ELT(out, i, Rf_mkCharLenCE(buf, len, CE_UTF8));
      continue;
    }
    // libuv tries again and reports the error
#endif
    uv_fs_t req;
    uv_fs_readlink(uv_default_loop(), &req, p, NULL);
    stop_for_error(req, "Failed to read link '%s'", p);
    SET_STRING_ELT(out, i, Rf_mkCharCE((const char*)req.ptr, CE_UTF8));
    uv_fs_req_cleanup(&req);
  }

  UNPROTECT(1);
  return out;
}
