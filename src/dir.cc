#include <cstring>
#include <limits>
#include <sys/stat.h>

#include "getmode.h"
#include "uv.h"

#undef ERROR

#include "R.h"
#include "Rinternals.h"
#include "error.h"
#include "utils.h"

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

// A directory that is being listed, one per level of the recursion.
// Closed frames stay linked below their parent, to be reused.
struct dir_frame {
  uv_fs_t req; // Has the entries if walk->sort
#ifndef __WIN32
  // Otherwise they are here: for each one its type in a byte, and its name
  char* entries;
  size_t entries_size;
  size_t entries_end;
  size_t entries_pos;
#endif
  size_t prefix; // Length of the part of walk->name to keep for the entries
  int recurse;
  dir_frame* parent;
  dir_frame* child;
};

// Entries to read at once if they are not sorted
#define DIR_BATCH 64

// The walk runs R code (the callback, conditions, interrupts) and allocates,
// so a longjmp may leave it at any time. Hence all its memory belongs to R, and
// close_walk() releases the libuv requests.
struct dir_walk {
  SEXP paths;
  SEXP fun; // NULL to collect the paths themselves
  bool all;
  int file_type;
  int recurse;
  bool fail;
  bool sort;

  dir_frame* root;
  dir_frame* top;

  char* name; // Path of the current entry
  size_t name_size;

  SEXP out;
  PROTECT_INDEX out_index;
  R_xlen_t n;

#ifndef __WIN32
  // The directory that read_entries() reads, NULL if there is none
  uv_dir_t* dir;
  uv_fs_t batch_req;
  uv_dirent_t batch[DIR_BATCH];
#endif
};

static void close_dir(dir_walk* walk) {
  dir_frame* frame = walk->top;
  walk->top = frame->parent;
  if (walk->sort) {
    uv_fs_req_cleanup(&frame->req);
  }
}

#ifndef __WIN32
static void close_reader(dir_walk* walk) {
  if (walk->dir == NULL) {
    return;
  }
  uv_fs_req_cleanup(&walk->batch_req);
  uv_fs_t req;
  uv_fs_closedir(uv_default_loop(), &req, walk->dir, NULL);
  uv_fs_req_cleanup(&req);
  walk->dir = NULL;
}

static void add_to_entries(dir_frame* frame, const uv_dirent_t* e) {
  size_t len = strlen(e->name) + 1;
  size_t needed = frame->entries_end + 1 + len;
  if (needed > frame->entries_size) {
    char* entries = R_alloc(needed * 2, sizeof(char));
    if (frame->entries_end > 0) {
      memcpy(entries, frame->entries, frame->entries_end);
    }
    frame->entries = entries;
    frame->entries_size = needed * 2;
  }
  frame->entries[frame->entries_end] = (char)e->type;
  memcpy(frame->entries + frame->entries_end + 1, e->name, len);
  frame->entries_end = needed;
}

// Like uv_fs_scandir(), which always sorts, but in the order of the system.
// This also reads the whole directory at once, so that deep trees do not use up
// the file descriptors, and callbacks can change the directory.
// Returns the request with the result, which needs no cleanup.
static uv_fs_t read_entries(dir_walk* walk, dir_frame* frame) {
  frame->entries_end = 0;
  frame->entries_pos = 0;

  uv_fs_t req;
  uv_fs_opendir(uv_default_loop(), &req, walk->name, NULL);
  if (req.result < 0) {
    uv_fs_req_cleanup(&req);
    return req;
  }
  walk->dir = (uv_dir_t*)req.ptr;
  uv_fs_req_cleanup(&req);

  walk->dir->dirents = walk->batch;
  walk->dir->nentries = DIR_BATCH;
  for (;;) {
    int n = uv_fs_readdir(uv_default_loop(), &walk->batch_req, walk->dir, NULL);
    for (int i = 0; i < n; ++i) {
      add_to_entries(frame, &walk->batch[i]);
    }
    if (n <= 0) {
      req.result = n;
      break;
    }
    uv_fs_req_cleanup(&walk->batch_req);
  }
  close_reader(walk);
  return req;
}
#endif

// Returns false if there are no more entries. The name is valid until the
// directory is closed.
static bool next_entry(dir_walk* walk, dir_frame* frame, uv_dirent_t* e) {
#ifndef __WIN32
  if (!walk->sort) {
    if (frame->entries_pos == frame->entries_end) {
      return false;
    }
    const char* entry = frame->entries + frame->entries_pos;
    e->type = (uv_dirent_type_t)entry[0];
    e->name = entry + 1;
    frame->entries_pos += strlen(e->name) + 2;
    return true;
  }
#endif
  return uv_fs_scandir_next(&frame->req, e) == 0;
}

static void close_walk(void* data) {
  dir_walk* walk = (dir_walk*)data;
#ifndef __WIN32
  close_reader(walk);
#endif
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

// Opens the directory in walk->name
static void open_dir(dir_walk* walk, int recurse) {
  dir_frame* frame = walk->top == NULL ? walk->root : walk->top->child;
  if (frame == NULL) {
    frame = (dir_frame*)R_alloc(1, sizeof(dir_frame));
    frame->parent = walk->top;
    frame->child = NULL;
#ifndef __WIN32
    frame->entries_size = 0;
#endif
    if (walk->top == NULL) {
      walk->root = frame;
    } else {
      walk->top->child = frame;
    }
  }

  const char* path = walk->name;
#ifndef __WIN32
  if (!walk->sort) {
    frame->req = read_entries(walk, frame);
  } else
#endif
  {
    uv_fs_scandir(uv_default_loop(), &frame->req, path, 0, NULL);
  }

  // These release the request if there is an error
  if (!walk->fail &&
      warn_for_error(frame->req, "Failed to search directory '%s'", path)) {
    return;
  }
  stop_for_error(frame->req, "Failed to search directory '%s'", path);

  walk->top = frame;
  frame->recurse = recurse;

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
  } else {
    SEXP call = PROTECT(Rf_lang2(walk->fun, Rf_mkString(walk->name)));
    SET_VECTOR_ELT(walk->out, walk->n++, Rf_eval(call, R_GlobalEnv));
    UNPROTECT(1);
  }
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
  // libuv does not sort here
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
