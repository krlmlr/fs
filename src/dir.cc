#include <cstdlib>
#include <cstring>
#include <limits>
#include <sys/stat.h>

#include "getmode.h"
#include "uv.h"

#undef ERROR

#include "R.h"
#include "Rinternals.h"
#include "error.h"
#include "tidy.h"
#include "utils.h"

static bool is_dir_or_link(const char* p) {
  uv_dirent_type_t t = get_dirent_type(p);
  return t == UV_DIRENT_DIR || t == UV_DIRENT_LINK;
}

// The umask may have removed bits from the mode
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
  bool is_unc = p[0] == '/' && p[1] == '/';

  if (has_drive(p, strlen(p)) || is_unc || p[0] == '~') {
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

// [[export]]
extern "C" SEXP fs_rmdir_(SEXP path) {
  for (R_xlen_t i = 0; i < Rf_xlength(path); ++i) {
    check_interrupt(i);
    uv_fs_t req;
    const char* p = CHAR(STRING_ELT(path, i));
    uv_fs_rmdir(uv_default_loop(), &req, p, NULL);
    stop_for_error(req, "Failed to remove '%s'", p);

    uv_fs_req_cleanup(&req);
  }

  return R_NilValue;
}

// Entries in the order of the system
struct dir_entries {
  char* data; // For each entry its type in a byte, and its name
  size_t size;
  size_t end;
  size_t pos;
};

// A directory that is being listed, one per level of the recursion
struct dir_frame {
  uv_fs_t req;         // Has the entries if walk->sort
  dir_entries entries; // Has them otherwise
  size_t prefix; // Length of the part of walk->name to keep for the entries
  int recurse;
  dir_frame* parent;
};

// The walk runs R code (the callback, conditions, interrupts) and allocates,
// so a longjmp may leave it at any time.
// Hence close_walk() releases the open directories, and R owns the rest.
struct dir_walk {
  SEXP paths;
  SEXP fun; // NULL to collect the names in a character vector
  bool all;
  int file_type;
  int recurse;
  bool fail;
  bool sort;

  dir_frame* top;

  char* name; // Path of the current entry
  size_t name_size;

  SEXP out;
  PROTECT_INDEX out_index;
  R_xlen_t n;
};

static void close_dir(dir_walk* walk) {
  dir_frame* frame = walk->top;
  walk->top = frame->parent;
  uv_fs_req_cleanup(&frame->req);
  free(frame->entries.data);
  free(frame);
}

static void close_walk(void* data) {
  dir_walk* walk = (dir_walk*)data;
  while (walk->top != NULL) {
    close_dir(walk);
  }
}

// Replaces everything in walk->name from position `at`
static void set_name(dir_walk* walk, size_t at, const char* str) {
  size_t len = strlen(str);
  // Leave room for a separator
  size_t needed = at + len + 2;
  if (needed > walk->name_size) {
    char* name = R_alloc(needed * 2, sizeof(char));
    if (at > 0) {
      memcpy(name, walk->name, at);
    }
    walk->name = name;
    walk->name_size = needed * 2;
  }
  memcpy(walk->name + at, str, len + 1);
}

static bool add_to_entries(dir_entries* entries, const uv_dirent_t* e) {
  size_t len = strlen(e->name) + 1;
  size_t needed = entries->end + 1 + len;
  if (needed > entries->size) {
    char* data = (char*)realloc(entries->data, needed * 2);
    if (data == NULL) {
      return false;
    }
    entries->data = data;
    entries->size = needed * 2;
  }
  entries->data[entries->end] = (char)e->type;
  memcpy(entries->data + entries->end + 1, e->name, len);
  entries->end = needed;
  return true;
}

// Like uv_fs_scandir(), which always sorts, but in the order of the system.
// This also reads the whole directory at once, so that deep trees do not use up
// the file descriptors, and callbacks can change the directory.
// It does not call R, so a longjmp cannot leave the directory open.
// Returns 0, or the error and no entries.
static int read_entries(const char* path, dir_entries* entries) {
  uv_fs_t req;
  int res = uv_fs_opendir(uv_default_loop(), &req, path, NULL);
  uv_dir_t* dir = (uv_dir_t*)req.ptr;
  uv_fs_req_cleanup(&req);
  if (res < 0) {
    return res;
  }

  // Read one entry at a time: if a signal interrupts readdir(), libuv drops the
  // entries that it has read in the same call, and continues after them.
  uv_dirent_t e;
  dir->dirents = &e;
  dir->nentries = 1;
  do {
    res = uv_fs_readdir(uv_default_loop(), &req, dir, NULL);
    if (res > 0 && !add_to_entries(entries, &e)) {
      res = UV_ENOMEM;
    }
    // This frees the name
    uv_fs_req_cleanup(&req);
  } while (res > 0);

  uv_fs_closedir(uv_default_loop(), &req, dir, NULL);
  uv_fs_req_cleanup(&req);

  if (res < 0) {
    free(entries->data);
    entries->data = NULL;
  }
  return res;
}

// Returns false if there are no more entries.
// The name is valid until the directory is closed.
static bool next_entry(dir_walk* walk, dir_frame* frame, uv_dirent_t* e) {
  if (walk->sort) {
    return uv_fs_scandir_next(&frame->req, e) == 0;
  }
  dir_entries* entries = &frame->entries;
  if (entries->pos == entries->end) {
    return false;
  }
  const char* entry = entries->data + entries->pos;
  e->type = (uv_dirent_type_t)entry[0];
  e->name = entry + 1;
  entries->pos += strlen(e->name) + 2;
  return true;
}

// Opens the directory in walk->name
static void open_dir(dir_walk* walk, int recurse) {
  const char* path = walk->name;
  uv_fs_t req = {};
  dir_entries entries = {};
  if (walk->sort) {
    uv_fs_scandir(uv_default_loop(), &req, path, 0, NULL);
  } else {
    req.result = read_entries(path, &entries);
  }

  // These release the request if there is an error
  if (!walk->fail &&
      warn_for_error(req, "Failed to search directory '%s'", path)) {
    return;
  }
  stop_for_error(req, "Failed to search directory '%s'", path);

  dir_frame* frame = (dir_frame*)malloc(sizeof(dir_frame));
  if (frame == NULL) {
    uv_fs_req_cleanup(&req);
    free(entries.data);
    Rf_error("Failed to allocate memory");
  }
  frame->req = req;
  frame->entries = entries;
  frame->recurse = recurse;
  frame->parent = walk->top;
  walk->top = frame;

  size_t len = strlen(path);
  if (strcmp(path, ".") == 0) {
    // If path is '.', just return the name
    frame->prefix = 0;
  } else if (len > 0 && path[len - 1] == '/') {
    // If path already ends with '/' just concatenate them.
    frame->prefix = len;
  } else {
    walk->name[len] = '/';
    frame->prefix = len + 1;
  }
}

static void add_entry(dir_walk* walk) {
  if (walk->n == Rf_xlength(walk->out)) {
    walk->out = Rf_xlengthgets(walk->out, walk->n * 2);
    REPROTECT(walk->out, walk->out_index);
  }

  if (walk->fun == NULL) {
    SET_STRING_ELT(walk->out, walk->n++, Rf_mkChar(walk->name));
    return;
  }

  SEXP name = PROTECT(Rf_mkString(walk->name));
  SEXP call = PROTECT(Rf_lang2(walk->fun, name));
  SET_VECTOR_ELT(walk->out, walk->n++, Rf_eval(call, R_GlobalEnv));
  UNPROTECT(2);
}

static SEXP run_walk(void* data) {
  dir_walk* walk = (dir_walk*)data;

  walk->out = Rf_allocVector(walk->fun == NULL ? STRSXP : VECSXP, 32);
  PROTECT_WITH_INDEX(walk->out, &walk->out_index);

  unsigned int visited = 0;
  for (R_xlen_t i = 0; i < Rf_xlength(walk->paths); ++i) {
    set_name(walk, 0, CHAR(STRING_ELT(walk->paths, i)));
    open_dir(walk, walk->recurse);

    while (walk->top != NULL) {
      if (++visited % 1024 == 0) {
        R_CheckUserInterrupt();
      }

      dir_frame* frame = walk->top;
      uv_dirent_t e;
      if (!next_entry(walk, frame, &e)) {
        close_dir(walk);
        continue;
      }
      if (!walk->all && e.name[0] == '.') {
        continue;
      }

      set_name(walk, frame->prefix, e.name);
      uv_dirent_type_t entry_type =
          get_dirent_type(walk->name, e.type, walk->fail);
      if (walk->file_type == -1 || ((1 << entry_type) & walk->file_type) > 0) {
        add_entry(walk);
      }
      if (frame->recurse > 0 && entry_type == UV_DIRENT_DIR) {
        open_dir(walk, frame->recurse - 1);
      }
    }
  }

  if (walk->n < Rf_xlength(walk->out)) {
    walk->out = Rf_xlengthgets(walk->out, walk->n);
  }
  UNPROTECT(1);
  return walk->out;
}

static SEXP walk_dirs(
    SEXP path_sxp,
    SEXP fun_sxp,
    SEXP all_sxp,
    SEXP type_sxp,
    SEXP recurse_sxp,
    SEXP fail_sxp,
    SEXP sort_sxp) {

  dir_walk walk = {};
  walk.paths = path_sxp;
  walk.fun = fun_sxp;
  walk.all = LOGICAL(all_sxp)[0];
  walk.file_type = INTEGER(type_sxp)[0];
  walk.recurse = INTEGER(recurse_sxp)[0];
  if (walk.recurse < 0) {
    walk.recurse = std::numeric_limits<int>::max();
  }
  walk.fail = LOGICAL(fail_sxp)[0];
#ifdef __WIN32
  // uv_fs_scandir() does not sort here
  walk.sort = true;
#else
  walk.sort = LOGICAL(sort_sxp)[0];
#endif

  return R_ExecWithCleanup(run_walk, &walk, close_walk, &walk);
}

// [[export]]
extern "C" SEXP fs_dir_map_(
    SEXP path_sxp,
    SEXP fun_sxp,
    SEXP all_sxp,
    SEXP type_sxp,
    SEXP recurse_sxp,
    SEXP fail_sxp,
    SEXP sort_sxp) {
  return walk_dirs(
      path_sxp, fun_sxp, all_sxp, type_sxp, recurse_sxp, fail_sxp, sort_sxp);
}

// The same as fs_dir_map_() with identity(), as a character vector
// [[export]]
extern "C" SEXP fs_dir_ls_(
    SEXP path_sxp,
    SEXP all_sxp,
    SEXP type_sxp,
    SEXP recurse_sxp,
    SEXP fail_sxp,
    SEXP sort_sxp) {
  return walk_dirs(
      path_sxp, NULL, all_sxp, type_sxp, recurse_sxp, fail_sxp, sort_sxp);
}
