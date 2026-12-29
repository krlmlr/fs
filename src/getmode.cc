#include "getmode.h"

#include <cstring>
#include <string>

unsigned short getmode__(const char* mode_str, unsigned short mode);

std::string strmode__(unsigned short mode);

std::string file_code__(const std::string& path, unsigned short mode);

// Is this a mode as displayed by `ls`, e.g. "rwxr-sr-T"? On Windows, modes have
// one group and no special bits.
static bool is_displayed_mode(const char* mode, int groups) {
  if (strlen(mode) != (size_t)(3 * groups)) {
    return false;
  }
  for (int i = 0; i < groups; ++i, mode += 3) {
    const char* exec = groups == 1 ? "x-" : i < 2 ? "xsS-" : "xtT-";
    if (!strchr("r-", mode[0]) || !strchr("w-", mode[1]) ||
        !strchr(exec, mode[2])) {
      return false;
    }
  }
  return true;
}

// Translates displayed modes to a notation that getmode__() understands. There,
// a dash removes permissions, and "t" is ignored for "o". Other modes are
// returned as they are.
static const char* parseable_mode(const char* mode, int groups, char* buf) {
  size_t n = 3 * groups;

  if (is_displayed_mode(mode, groups)) {
    if (groups == 1) {
      // Not octal, to change nothing but the permissions of the user
      char* out = buf;
      *out++ = 'u';
      *out++ = '=';
      for (; *mode; ++mode) {
        if (*mode != '-') {
          *out++ = *mode;
        }
      }
      *out = '\0';
      return buf;
    }

    int special = 0;
    for (int i = 0; i < groups; ++i, mode += 3) {
      bool is_exec = mode[2] == 'x' || mode[2] == 's' || mode[2] == 't';
      bool is_special = mode[2] != 'x' && mode[2] != '-';
      buf[i + 1] = '0' + 4 * (mode[0] == 'r') + 2 * (mode[1] == 'w') + is_exec;
      special = 2 * special + is_special;
    }
    buf[0] = '0' + special;
    buf[groups + 1] = '\0';
    return buf;
  }

  if (strlen(mode) != n || strspn(mode, "rwxXst-") != n) {
    return mode;
  }

  // Similar to a displayed mode, e.g. "rwXrwXrwX"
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
    res[i] = getmode__(parseable_mode(CHAR(str), groups, buf), mode);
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
