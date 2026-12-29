#ifndef __STDC_FORMAT_MACROS
#define __STDC_FORMAT_MACROS 1
#endif

#include <cstdio>
#include <inttypes.h>
#include <sys/stat.h>

#include "error.h"

#ifndef __WIN32
#include <grp.h>
#include <pwd.h>
#endif

#undef ERROR

#define INTERRUPT_EVERY 1000

// The values of `file_types` in R/file.R
#define TYPE_LINK 4

static int file_type(uint64_t mode) {
  switch (mode & S_IFMT) {
  case S_IFBLK:
    return 0;
  case S_IFCHR:
    return 1;
  case S_IFDIR:
    return 2;
  case S_IFIFO:
    return 3;
  case S_IFLNK:
    return TYPE_LINK;
  case S_IFREG:
    return 5;
#ifndef __WIN32
  case S_IFSOCK:
    return 6;
#endif
  default:
    return NA_INTEGER;
  }
}

static bool is_missing_file(int res) {
  return res == UV_ENOENT || res == UV_ENOTDIR;
}

// Returns the libuv status, for callers that signal no conditions.
static int quiet_stat(const char* path, bool follow, uv_stat_t* st) {
  uv_fs_t req;
  int res = follow ? uv_fs_stat(uv_default_loop(), &req, path, NULL)
                   : uv_fs_lstat(uv_default_loop(), &req, path, NULL);
  *st = req.statbuf;
  uv_fs_req_cleanup(&req);
  return res;
}

// Returns false if there is nothing to report for this path, i.e. it is
// missing, or it cannot be queried and `fail` is false (this is a warning).
// The request is always released, also if this throws an R error.
static bool try_lstat(SEXP path, bool fail, uv_stat_t* st) {
  if (path == NA_STRING) {
    return false;
  }
  const char* p = CHAR(path);
  uv_fs_t req;
  int res = uv_fs_lstat(uv_default_loop(), &req, p, NULL);
  if (res < 0 && !is_missing_file(res)) {
    // These release the request
    if (fail) {
      stop_for_error(req, "Failed to stat '%s'", p);
    } else {
      warn_for_error(req, "Failed to stat '%s'", p);
    }
    return false;
  }
  *st = req.statbuf;
  uv_fs_req_cleanup(&req);
  return res >= 0;
}

#ifndef __WIN32
// getpwuid() and getgrgid() read a file (or worse) on every call, so remember
// for the last ids seen which row has the name already. Ids that share a slot
// replace each other.
#define ID_SLOTS 64

struct id_cache {
  uint64_t id[ID_SLOTS];
  R_xlen_t row[ID_SLOTS];
};

static void id_cache_init(id_cache* cache) {
  for (int i = 0; i < ID_SLOTS; ++i) {
    cache->row[i] = -1;
  }
}

static const char* user_name(uint64_t id) {
  passwd* pwd = getpwuid(id);
  return pwd == NULL ? NULL : pwd->pw_name;
}

static const char* group_name(uint64_t id) {
  group* grp = getgrgid(id);
  return grp == NULL ? NULL : grp->gr_name;
}

// Without `lookup` this sets the id itself
static void set_id_name(
    SEXP column,
    R_xlen_t row,
    uint64_t id,
    id_cache* cache,
    const char* (*lookup)(uint64_t)) {
  int slot = id % ID_SLOTS;
  if (cache->row[slot] >= 0 && cache->id[slot] == id) {
    SET_STRING_ELT(column, row, STRING_ELT(column, cache->row[slot]));
    return;
  }

  char buf[21];
  const char* name = lookup == NULL ? NULL : lookup(id);
  if (name == NULL) {
    snprintf(buf, sizeof(buf), "%" PRIu64, id);
    name = buf;
  }
  SET_STRING_ELT(column, row, Rf_mkCharCE(name, CE_UTF8));
  cache->id[slot] = id;
  cache->row[slot] = row;
}
#endif

static SEXP new_column(SEXP df, int i, SEXPTYPE type) {
  SEXP column = Rf_allocVector(type, Rf_xlength(VECTOR_ELT(df, 0)));
  SET_VECTOR_ELT(df, i, column);
  return column;
}

static double* new_double(SEXP df, int i) {
  return REAL(new_column(df, i, REALSXP));
}

static void set_class2(SEXP x, const char* first, const char* second) {
  SEXP cls = PROTECT(Rf_allocVector(STRSXP, 2));
  SET_STRING_ELT(cls, 0, Rf_mkChar(first));
  SET_STRING_ELT(cls, 1, Rf_mkChar(second));
  Rf_classgets(x, cls);
  UNPROTECT(1);
}

static double* new_time(SEXP df, int i) {
  SEXP column = new_column(df, i, REALSXP);
  set_class2(column, "POSIXct", "POSIXt");
  return REAL(column);
}

static double as_seconds(uv_timespec_t time) {
  return time.tv_sec + 1e-9 * time.tv_nsec;
}

// The data frame of file_info(), links are not followed. `path_sxp` has the
// paths to query and `column_sxp` the `path` column. If `names_sxp` is false,
// the `user` and `group` columns have the ids, as for ids without a name.
// [[export]]
extern "C" SEXP
fs_stat_(SEXP path_sxp, SEXP column_sxp, SEXP fail_sxp, SEXP names_sxp) {
  bool fail = LOGICAL(fail_sxp)[0];
  R_xlen_t n = Rf_xlength(path_sxp);

  const char* names[] = {
      "path",
      "type",
      "size",
      "permissions",
      "modification_time",
      "user",
      "group",
      "device_id",
      "hard_links",
      "special_device_id",
      "inode",
      "block_size",
      "blocks",
      "flags",
      "generation",
      "access_time",
      "change_time",
      "birth_time",
      ""};
  SEXP out = PROTECT(Rf_mkNamed(VECSXP, names));
  SET_VECTOR_ELT(out, 0, column_sxp);

  SEXP type_sxp = new_column(out, 1, INTSXP);
  int* type = INTEGER(type_sxp);
  const char* types[] = {
      "any",
      "block_device",
      "character_device",
      "directory",
      "FIFO",
      "symlink",
      "file",
      "socket"};
  SEXP levels = PROTECT(Rf_allocVector(STRSXP, 8));
  for (int i = 0; i < 8; ++i) {
    SET_STRING_ELT(levels, i, Rf_mkChar(types[i]));
  }
  Rf_setAttrib(type_sxp, R_LevelsSymbol, levels);
  UNPROTECT(1);
  SEXP factor = PROTECT(Rf_mkString("factor"));
  Rf_classgets(type_sxp, factor);
  UNPROTECT(1);

  double* size = new_double(out, 2);
  set_class2(VECTOR_ELT(out, 2), "fs_bytes", "numeric");
  int* permissions = INTEGER(new_column(out, 3, INTSXP));
  set_class2(VECTOR_ELT(out, 3), "fs_perms", "integer");
  double* mtime = new_time(out, 4);
  SEXP user = new_column(out, 5, STRSXP);
  SEXP group = new_column(out, 6, STRSXP);
  double* device_id = new_double(out, 7);
  double* hard_links = new_double(out, 8);
  double* special_device_id = new_double(out, 9);
  double* inode = new_double(out, 10);
  double* block_size = new_double(out, 11);
  double* blocks = new_double(out, 12);
  int* flags = INTEGER(new_column(out, 13, INTSXP));
  double* generation = new_double(out, 14);
  double* atime = new_time(out, 15);
  double* ctime = new_time(out, 16);
  double* birthtime = new_time(out, 17);

#ifndef __WIN32
  id_cache users, groups;
  id_cache_init(&users);
  id_cache_init(&groups);
  bool owner_names = LOGICAL(names_sxp)[0];
#endif

  for (R_xlen_t i = 0; i < n; ++i) {
    if ((i + 1) % INTERRUPT_EVERY == 0) {
      R_CheckUserInterrupt();
    }

    uv_stat_t st;
    if (!try_lstat(STRING_ELT(path_sxp, i), fail, &st)) {
      type[i] = permissions[i] = flags[i] = NA_INTEGER;
      size[i] = mtime[i] = device_id[i] = hard_links[i] = NA_REAL;
      special_device_id[i] = inode[i] = block_size[i] = blocks[i] = NA_REAL;
      generation[i] = atime[i] = ctime[i] = birthtime[i] = NA_REAL;
      SET_STRING_ELT(user, i, NA_STRING);
      SET_STRING_ELT(group, i, NA_STRING);
      continue;
    }

    // The first level is "any", which has the value -1
    int code = file_type(st.st_mode);
    type[i] = code == NA_INTEGER ? NA_INTEGER : code + 2;
    size[i] = st.st_size;
    permissions[i] = st.st_mode;
    mtime[i] = as_seconds(st.st_mtim);
#ifdef __WIN32
    SET_STRING_ELT(user, i, NA_STRING);
    SET_STRING_ELT(group, i, NA_STRING);
#else
    set_id_name(user, i, st.st_uid, &users, owner_names ? user_name : NULL);
    set_id_name(group, i, st.st_gid, &groups, owner_names ? group_name : NULL);
#endif
    device_id[i] = st.st_dev;
    hard_links[i] = st.st_nlink;
    special_device_id[i] = st.st_rdev;
    inode[i] = st.st_ino;
    block_size[i] = st.st_blksize;
    blocks[i] = st.st_blocks;
    flags[i] = st.st_flags;
    generation[i] = st.st_gen;
    atime[i] = as_seconds(st.st_atim);
    ctime[i] = as_seconds(st.st_ctim);
    birthtime[i] = as_seconds(st.st_birthtim);
  }

  SEXP cls = PROTECT(Rf_mkString("data.frame"));
  Rf_setAttrib(out, R_ClassSymbol, cls);
  SEXP row_names = PROTECT(Rf_allocVector(INTSXP, 2));
  INTEGER(row_names)[0] = NA_INTEGER;
  INTEGER(row_names)[1] = -static_cast<int>(n);
  Rf_setAttrib(out, R_RowNamesSymbol, row_names);

  UNPROTECT(3);
  return out;
}

// Sizes only, for file_size()
// [[export]]
extern "C" SEXP fs_size_(SEXP path_sxp, SEXP names_sxp, SEXP fail_sxp) {
  bool fail = LOGICAL(fail_sxp)[0];
  R_xlen_t n = Rf_xlength(path_sxp);
  SEXP out = PROTECT(Rf_allocVector(REALSXP, n));
  double* size = REAL(out);

  for (R_xlen_t i = 0; i < n; ++i) {
    if ((i + 1) % INTERRUPT_EVERY == 0) {
      R_CheckUserInterrupt();
    }
    uv_stat_t st;
    size[i] = try_lstat(STRING_ELT(path_sxp, i), fail, &st)
                  ? static_cast<double>(st.st_size)
                  : NA_REAL;
  }

  set_class2(out, "fs_bytes", "numeric");
  Rf_setAttrib(out, R_NamesSymbol, names_sxp);
  UNPROTECT(1);
  return out;
}

// NA if this is not a flag, then the caller leaves the decision to R code
static int as_flag(SEXP x) {
  return Rf_xlength(x) == 1 && !Rf_isString(x) ? Rf_asLogical(x) : NA_LOGICAL;
}

// Do the paths have this type? Missing files have none, and a loop of links
// does not lead to any file. NA if there is another error, and NULL if `follow`
// is not a flag, then the caller takes the slow path to signal the condition.
// [[export]]
extern "C" SEXP
fs_is_type_(SEXP path_sxp, SEXP names_sxp, SEXP type_sxp, SEXP follow_sxp) {
  int type = Rf_asInteger(type_sxp);
  int follow = as_flag(follow_sxp);
  if (follow == NA_LOGICAL) {
    return R_NilValue;
  }
  R_xlen_t n = Rf_xlength(path_sxp);
  SEXP out = PROTECT(Rf_allocVector(LGLSXP, n));
  int* is_type = LOGICAL(out);

  for (R_xlen_t i = 0; i < n; ++i) {
    if ((i + 1) % INTERRUPT_EVERY == 0) {
      R_CheckUserInterrupt();
    }
    SEXP path = STRING_ELT(path_sxp, i);
    if (path == NA_STRING) {
      is_type[i] = FALSE;
      continue;
    }
    uv_stat_t st;
    int res = quiet_stat(CHAR(path), follow, &st);
    if (res < 0 && !is_missing_file(res) && !(follow && res == UV_ELOOP)) {
      is_type[i] = NA_LOGICAL;
    } else {
      is_type[i] = res >= 0 && file_type(st.st_mode) == type;
    }
  }

  Rf_setAttrib(out, R_NamesSymbol, names_sxp);
  UNPROTECT(1);
  return out;
}

// Are the files empty? Like fs_is_type_(), and also NA for a link to follow,
// because the caller needs the path of its target.
// [[export]]
extern "C" SEXP fs_is_empty_(SEXP path_sxp, SEXP names_sxp, SEXP follow_sxp) {
  int follow = as_flag(follow_sxp);
  if (follow == NA_LOGICAL) {
    return R_NilValue;
  }
  R_xlen_t n = Rf_xlength(path_sxp);
  SEXP out = PROTECT(Rf_allocVector(LGLSXP, n));
  int* is_empty = LOGICAL(out);

  for (R_xlen_t i = 0; i < n; ++i) {
    if ((i + 1) % INTERRUPT_EVERY == 0) {
      R_CheckUserInterrupt();
    }
    SEXP path = STRING_ELT(path_sxp, i);
    if (path == NA_STRING) {
      is_empty[i] = FALSE;
      continue;
    }
    uv_stat_t st;
    int res = quiet_stat(CHAR(path), false, &st);
    if (follow && res >= 0 && file_type(st.st_mode) == TYPE_LINK) {
      res = quiet_stat(CHAR(path), true, &st);
      is_empty[i] = res == UV_ELOOP ? FALSE : NA_LOGICAL;
    } else if (
        res < 0 && !is_missing_file(res) && !(follow && res == UV_ELOOP)) {
      is_empty[i] = NA_LOGICAL;
    } else {
      is_empty[i] = res >= 0 && st.st_size == 0;
    }
  }

  Rf_setAttrib(out, R_NamesSymbol, names_sxp);
  UNPROTECT(1);
  return out;
}

// Which links never lead to a file? They are errors, or warnings if `fail` is
// false. All else is left to the caller, unless `all` says that it knows
// better.
// [[export]]
extern "C" SEXP fs_is_loop_(SEXP path_sxp, SEXP fail_sxp, SEXP all_sxp) {
  bool fail = LOGICAL(fail_sxp)[0];
  bool all = LOGICAL(all_sxp)[0];
  R_xlen_t n = Rf_xlength(path_sxp);
  SEXP out = PROTECT(Rf_allocVector(LGLSXP, n));
  int* is_loop = LOGICAL(out);

  for (R_xlen_t i = 0; i < n; ++i) {
    const char* p = CHAR(STRING_ELT(path_sxp, i));
    uv_fs_t req;
    uv_fs_stat(uv_default_loop(), &req, p, NULL);
    if (all) {
      req.result = UV_ELOOP;
    }
    is_loop[i] = req.result == UV_ELOOP;
    if (!is_loop[i]) {
      uv_fs_req_cleanup(&req);
    } else if (fail) {
      stop_for_error(req, "Failed to stat '%s'", p);
    } else {
      warn_for_error(req, "Failed to stat '%s'", p);
    }
  }

  UNPROTECT(1);
  return out;
}
