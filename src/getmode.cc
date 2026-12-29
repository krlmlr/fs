#include "getmode.h"

#include <cstring>
#include <string>

unsigned short getmode__(const char* mode_str, unsigned short mode);

std::string strmode__(unsigned short mode);

std::string file_code__(const std::string& path, unsigned short mode);

// Translates modes as displayed by `ls`, e.g. "rwxr-xr--", to the symbolic
// notation, e.g. "u=rwx,g=r-x,o=r--". Other modes are returned as they are.
static const char* symbolic_mode(const char* mode, int groups, char* buf) {
  size_t n = 3 * groups;
  if (strlen(mode) != n || strspn(mode, "rwxXst-") != n) {
    return mode;
  }
  char* out = buf;
  for (int i = 0; i < groups; ++i) {
    if (i > 0) {
      *out++ = ',';
    }
    *out++ = "ugo"[i];
    *out++ = '=';
    memcpy(out, mode + 3 * i, 3);
    out += 3;
  }
  *out = '\0';
  return buf;
}

// `display_groups_sxp` is the number of groups in a displayed mode: 3 (user,
// group and other), or 1 on Windows. Both vectors are recycled.
extern "C" SEXP
fs_getmode_(SEXP mode_str_sxp, SEXP mode_sxp, SEXP display_groups_sxp) {
  R_xlen_t n_str = Rf_xlength(mode_str_sxp);
  R_xlen_t n_mode = Rf_xlength(mode_sxp);
  R_xlen_t n = n_str > n_mode ? n_str : n_mode;
  int groups = INTEGER(display_groups_sxp)[0];
  const int* modes = INTEGER(mode_sxp);
  char buf[3 * 6];

  SEXP out = PROTECT(Rf_allocVector(INTSXP, n));
  int* res = INTEGER(out);

  for (R_xlen_t i = 0; i < n; ++i) {
    if (i % 1024 == 1023) {
      R_CheckUserInterrupt();
    }
    SEXP str = STRING_ELT(mode_str_sxp, i % n_str);
    unsigned short mode = modes[i % n_mode];
    // Runs of the same mode are common, and parsing it is slow
    if (i > 0 && str == STRING_ELT(mode_str_sxp, (i - 1) % n_str) &&
        mode == (unsigned short)modes[(i - 1) % n_mode]) {
      res[i] = res[i - 1];
      continue;
    }
    res[i] = getmode__(symbolic_mode(CHAR(str), groups, buf), mode);
  }

  UNPROTECT(1);
  return out;
}

extern "C" SEXP fs_strmode_(SEXP mode_sxp) {
  R_xlen_t n = Rf_xlength(mode_sxp);
  const int* modes = INTEGER(mode_sxp);
  char buf[16];

  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));

  for (R_xlen_t i = 0; i < n; ++i) {
    if (i % 1024 == 1023) {
      R_CheckUserInterrupt();
    }

    // No C++ object may be alive when R allocates
    BEGIN_CPP
    std::string mode = strmode__(modes[i]);
    buf[mode.copy(buf, sizeof(buf) - 1)] = '\0';
    END_CPP

    SET_STRING_ELT(out, i, Rf_mkChar(buf));
  }

  UNPROTECT(1);
  return out;
}

extern "C" SEXP fs_file_code_(SEXP path_sxp, SEXP mode_sxp) {
  R_xlen_t n = Rf_xlength(path_sxp);
  SEXP out = PROTECT(Rf_allocVector(STRSXP, n));

  for (R_xlen_t i = 0; i < n; ++i) {
    char code[8];

    BEGIN_CPP

    std::string path(CHAR(STRING_ELT(path_sxp, i)));
    unsigned short mode = INTEGER(mode_sxp)[i];
    strncpy(code, file_code__(path, mode).c_str(), sizeof(code) - 1);
    code[sizeof(code) - 1] = '\0';

    END_CPP

    // Allocates, so the strings above must be gone by now
    SET_STRING_ELT(out, i, Rf_mkChar(code));
  }

  UNPROTECT(1);
  return out;
}
