# Usage: Rscript cases.R <lib> <label> <round> <out.csv> [n = 5000]
#
# Times fs functions, the base R functions that do the same work, and the bare
# `.Call()` into the native routine of fs. Times are seconds per evaluation;
# cases with n = 1 are repeated in a batch and divided by the batch size.
args <- commandArgs(TRUE)
lib <- normalizePath(args[[1]])
label <- args[[2]]
round <- as.integer(args[[3]])
out <- args[[4]]
n <- if (length(args) > 4) as.integer(args[[5]]) else 5000L

started <- Sys.time()
elapsed <- function() as.numeric(Sys.time() - started, units = "secs")
library(fs, lib.loc = lib)
stopifnot(dirname(getNamespaceInfo("fs", "path")) != "")
invisible(requireNamespace("tibble", quietly = TRUE))
ns <- asNamespace("fs")
windows <- .Platform$OS.type == "windows"

# Budget: seconds of timing per implementation and case; after `soft` seconds
# in this process, each implementation runs only once more per case.
budget <- 0.2
soft <- 60
max_iter <- 15L

# Fixtures -----------------------------------------------------------------
root <- tempfile("fsb")
dir.create(root)
root <- normalizePath(root, winslash = "/")
sub <- file.path(root, sprintf("d%03d", 1:100))
invisible(lapply(sub, dir.create))
f <- file.path(rep(sub, length.out = n), sprintf("file_%05d.txt", seq_len(n)))
invisible(file.create(f))
one <- f[[1]]
flat <- sub[[1]]
m <- min(n, 1000L) # number of files in cases that change the file system
fm <- f[seq_len(m)]
new <- file.path(root, sprintf("new%05d", seq_len(m)))
new2 <- paste0(new, "b")
k <- 50L # batch for cases that change one path at a time
newk <- new[seq_len(min(k, m))]
k <- length(newk)
nd <- min(m, 500L)
newd <- new[seq_len(nd)]
deep <- file.path(root, "deep", seq_len(k), "q/r/s")
rel <- f[seq_len(min(n, 500L))]
nrel <- length(rel)
chr <- function(x) as.character(x)

link_dir <- file.path(root, "links")
dir.create(link_dir)
lnk <- file.path(link_dir, sprintf("l%05d.lnk", seq_len(m)))
link_reason <- tryCatch(
  if (all(file.symlink(fm, lnk))) NULL else "symlinks cannot be created",
  error = conditionMessage,
  warning = conditionMessage
)
readlink_reason <- link_reason
if (is.null(link_reason) && !nzchar(Sys.readlink(lnk[[1]]))) {
  readlink_reason <- "Sys.readlink() returns an empty string for a symlink here"
}

src <- file.path(root, "src")
dir.create(src)
invisible(file.copy(sub[1:10], src, recursive = TRUE))
n_src <- length(list.files(src, recursive = TRUE, include.dirs = TRUE))
cp <- file.path(root, "cp")
n_all <- length(list.files(root, recursive = TRUE, include.dirs = TRUE))

cat(sprintf("%6.0f s  fixtures ready\n", elapsed()))

# Regular expression for the cases to run, empty for all
only <- Sys.getenv("FS_BENCH_ONLY")

# Number of arguments that a direct `.Call()` in `e` passes wrongly, or NULL
wrong_arity <- function(e) {
  if (!is.call(e)) {
    return(NULL)
  }
  if (identical(e[[1]], quote(.Call))) {
    want <- get(as.character(e[[2]]), envir = ns)$numParameters
    if (want != length(e) - 2L) {
      return(paste(as.character(e[[2]]), "takes", want, "arguments"))
    }
  }
  for (i in seq_along(e)[-1]) {
    why <- wrong_arity(e[[i]])
    if (!is.null(why)) return(why)
  }
  NULL
}

# Measuring ----------------------------------------------------------------
rows <- list()
add <- function(case, n, impl, iter, seconds, status = "ok", reason = "") {
  rows[[length(rows) + 1L]] <<- data.frame(
    label,
    round,
    case,
    n,
    impl,
    iter,
    seconds,
    status,
    reason = substr(gsub("[\r\n]+", " ", reason), 1, 200)
  )
}

# `skip` is a named list: implementation (or "all") -> reason.
# `div` is the number of single operations in one evaluation, used where a
# case changes the file system and therefore cannot be repeated in place.
case <- function(
  name,
  n,
  fs,
  base,
  call,
  setup = NULL,
  div = 1L,
  skip = list()
) {
  # Report the wall time, setup included, and save the rows so far, so that a
  # slow or killed process still shows where its time went.
  before <- elapsed()
  first <- length(rows) + 1L
  on.exit({
    cat(sprintf(
      "%6.0f s  %6.1f s  %s, n = %d\n",
      elapsed(),
      elapsed() - before,
      name,
      n
    ))
    flush(stdout())
    write.table(
      do.call(rbind, rows[first:length(rows)]),
      out,
      append = first > 1L,
      sep = ",",
      row.names = FALSE,
      col.names = first == 1L,
      qmethod = "double"
    )
  })
  if (nzchar(only) && !grepl(only, name)) {
    return(invisible())
  }
  given <- c(
    fs = !missing(fs),
    base = !missing(base),
    call = !missing(call)
  )
  exprs <- list(
    fs = if (given[["fs"]]) substitute(fs),
    base = if (given[["base"]]) substitute(base),
    call = if (given[["call"]]) substitute(call)
  )[given]
  setup <- substitute(setup)
  env <- globalenv()

  impls <- names(exprs)
  for (i in impls) {
    why <- skip[["all"]]
    if (is.null(why)) {
      why <- skip[[i]]
    }
    if (is.null(why) && i == "call") {
      need <- grep("^fs_.*_$", all.names(exprs[[i]]), value = TRUE)
      gone <- need[!vapply(need, exists, NA, envir = ns, inherits = FALSE)]
      if (length(gone)) {
        why <- paste("no native routine", gone[[1]])
      } else {
        why <- wrong_arity(exprs[[i]])
      }
    }
    if (!is.null(why)) {
      add(name, n, i, NA, NA, "skipped", why)
      impls <- setdiff(impls, i)
    }
  }

  repeatable <- is.null(setup) && div == 1L
  reps <- setNames(rep(1L, length(exprs)), names(exprs))
  spent <- setNames(numeric(length(exprs)), names(exprs))
  fun <- lapply(names(exprs), function(i) {
    body <- if (repeatable) {
      bquote(
        for (.i in seq_len(reps)) {
          .(exprs[[i]])
        }
      )
    } else {
      exprs[[i]]
    }
    compiler::cmpfun(eval(
      as.function(c(alist(reps = ), body), envir = env),
      env
    ))
  })
  names(fun) <- names(exprs)

  once <- function(i) {
    if (!is.null(setup)) {
      suppressWarnings(eval(setup, env))
    }
    a <- Sys.time()
    suppressWarnings(fun[[i]](reps[[i]]))
    as.numeric(Sys.time() - a, units = "secs")
  }

  # Warm up and calibrate the batch; a case with a setup needs no calibration.
  for (i in sample(impls)) {
    t <- tryCatch(once(i), error = identity)
    if (inherits(t, "error")) {
      add(name, n, i, NA, NA, "error", conditionMessage(t))
      impls <- setdiff(impls, i)
      next
    }
    if (repeatable && t < 0.01) {
      reps[[i]] <- 20L
      t <- once(i) / 20
      reps[[i]] <- as.integer(min(20000, max(1, ceiling(0.01 / max(t, 1e-7)))))
    }
  }
  iter <- 0L
  # A setup costs time outside the budget, so it runs less often.
  most <- if (is.null(setup)) max_iter else 5L
  while (length(impls) && iter < most) {
    iter <- iter + 1L
    for (i in impls[sample.int(length(impls))]) {
      t <- tryCatch(once(i), error = identity)
      if (inherits(t, "error")) {
        add(name, n, i, iter, NA, "error", conditionMessage(t))
        impls <- setdiff(impls, i)
        next
      }
      spent[[i]] <- spent[[i]] + t
      add(name, n, i, iter, t / reps[[i]] / div)
    }
    if (iter >= 2L || elapsed() > soft) {
      impls <- impls[spent[impls] < budget & elapsed() < soft]
    }
  }
}

nat <- function(sym) get(sym, envir = ns, inherits = FALSE)
for (s in grep("^fs_.*_$", ls(ns, all.names = TRUE), value = TRUE)) {
  assign(s, nat(s))
}
# The signatures differ between refs, and the compiled calls here did not fail
# on a wrong number of arguments, so never call an unknown signature.
by_arity <- function(routine, ...) {
  f <- list(...)[[as.character(routine$numParameters)]]
  if (is.null(f)) {
    f <- function(...) {
      stop("unknown signature with ", routine$numParameters, " arguments")
    }
  }
  f
}
native_stat <- by_arity(
  fs_stat_,
  "2" = function(p) .Call(fs_stat_, p, TRUE),
  "3" = function(p) .Call(fs_stat_, p, p, TRUE),
  "4" = function(p) .Call(fs_stat_, p, p, TRUE, TRUE)
)
native_chmod <- by_arity(
  fs_chmod_,
  "2" = function(p, m) .Call(fs_chmod_, p, m),
  "3" = function(p, m) .Call(fs_chmod_, p, m, FALSE)
)
native_dir_map <- by_arity(
  fs_dir_map_,
  "6" = function(p) .Call(fs_dir_map_, p, identity, TRUE, types_all, -1L, TRUE),
  "7" = function(p) {
    .Call(fs_dir_map_, p, identity, TRUE, types_all, -1L, TRUE, TRUE)
  }
)
types_all <- ns$directory_entry_types[["any"]]

# Listing ------------------------------------------------------------------
case(
  "dir_ls recurse",
  n_all,
  dir_ls(root, recurse = TRUE, all = TRUE),
  list.files(
    root,
    recursive = TRUE,
    full.names = TRUE,
    include.dirs = TRUE,
    all.files = TRUE
  ),
  native_dir_map(root)
)
case(
  "dir_ls flat",
  length(list.files(flat)),
  dir_ls(flat),
  list.files(flat, full.names = TRUE)
)
case(
  "dir_ls type=directory",
  100L,
  dir_ls(root, recurse = TRUE, type = "directory"),
  list.dirs(root)
)
case(
  "dir_info",
  n_all,
  dir_info(root, recurse = TRUE),
  file.info(list.files(
    root,
    recursive = TRUE,
    full.names = TRUE,
    include.dirs = TRUE
  ))
)

# Queries, for many paths and for one --------------------------------------
readmode <- 4L
query <- function(p, np) {
  assign("p", p, globalenv())
  # fs_chmod_ reads one mode per path and does not recycle.
  assign("modes", rep(420L, length(p)), globalenv())
  case("file_info", np, file_info(p), file.info(p), native_stat(p))
  case("file_size", np, file_size(p), file.size(p))
  case(
    "file_exists",
    np,
    file_exists(p),
    file.exists(p),
    .Call(fs_exists_, p, p)
  )
  case("dir_exists (files)", np, dir_exists(p), dir.exists(p))
  case("is_file", np, is_file(p), utils::file_test("-f", p))
  case("is_dir", np, is_dir(p), utils::file_test("-d", p))
  case(
    "is_link",
    np,
    is_link(p),
    nzchar(Sys.readlink(p)),
    skip = list(base = readlink_reason)
  )
  case(
    "file_access",
    np,
    file_access(p, "read"),
    file.access(p, 4),
    .Call(fs_access_, p, readmode)
  )
  case("path_real", np, path_real(p), normalizePath(p), .Call(fs_realize_, p))
  case(
    "path",
    np,
    path(root, "a", p),
    file.path(root, "a", p),
    .Call(fs_path_, list(root, "a", p), "")
  )
  case("path_file", np, path_file(p), basename(p))
  case("path_dir", np, path_dir(p), dirname(p))
  case("path_ext", np, path_ext(p), tools::file_ext(p))
  case("path_ext_remove", np, path_ext_remove(p), tools::file_path_sans_ext(p))
  case(
    "path_expand",
    np,
    path_expand(p),
    path.expand(p),
    .Call(fs_expand_, p, windows)
  )
  case("path_abs", np, path_abs(p), normalizePath(p))
  case("path_norm", np, path_norm(p), normalizePath(p))
  case("path_split", np, path_split(p), strsplit(p, "/"))
  case(
    "file_chmod",
    np,
    file_chmod(p, "644"),
    Sys.chmod(p, "644"),
    native_chmod(p, modes)
  )
  case("diag: path_tidy", np, path_tidy(p), call = .Call(fs_tidy_, p))
  case(
    "diag: file.info without user and group",
    np,
    base = file.info(p, extra_cols = FALSE)
  )
}
query(f, n)
query(one, 1L)
case("dir_exists (a directory)", 1L, dir_exists(root), dir.exists(root))
case("path_rel", nrel, path_rel(rel, root), substring(rel, nchar(root) + 2L))

case(
  "link_path",
  m,
  link_path(lnk),
  Sys.readlink(lnk),
  .Call(fs_readlink_, lnk),
  skip = list(all = link_reason, base = readlink_reason)
)
case(
  "dir_exists (links to files)",
  m,
  dir_exists(lnk),
  dir.exists(lnk),
  skip = list(all = link_reason)
)

# Changes ------------------------------------------------------------------
case(
  "file_create",
  m,
  file_create(new),
  file.create(new),
  .Call(fs_create_, new, 420L),
  setup = unlink(new)
)
case(
  "file_create",
  1L,
  for (x in newk) {
    file_create(x)
  },
  for (x in newk) {
    file.create(x)
  },
  for (x in newk) {
    .Call(fs_create_, x, 420L)
  },
  setup = unlink(newk),
  div = k
)
invisible(file.create(new))
case("file_touch", m, file_touch(new), Sys.setFileTime(new, Sys.time()))
case(
  "file_delete",
  m,
  file_delete(new),
  unlink(new),
  .Call(fs_unlink_, new),
  setup = file.create(new)
)
case(
  "file_delete",
  1L,
  for (x in newk) {
    file_delete(x)
  },
  for (x in newk) {
    unlink(x)
  },
  for (x in newk) {
    .Call(fs_unlink_, x)
  },
  setup = file.create(newk),
  div = k
)
case(
  "file_copy",
  m,
  file_copy(fm, new),
  file.copy(fm, new),
  .Call(fs_copyfile_, fm, new, FALSE),
  setup = unlink(new)
)
case(
  "file_move",
  m,
  file_move(new, new2),
  file.rename(new, new2),
  .Call(fs_move_, new, new2),
  setup = {
    unlink(new2)
    file.create(new)
  }
)
unlink(c(new, new2))
case(
  "dir_create",
  nd,
  dir_create(newd),
  for (x in newd) {
    dir.create(x)
  },
  .Call(fs_mkdir_, newd, 493L),
  setup = unlink(newd, recursive = TRUE)
)
case(
  "dir_create",
  1L,
  for (x in newk) {
    dir_create(x)
  },
  for (x in newk) {
    dir.create(x)
  },
  for (x in newk) {
    .Call(fs_mkdir_, x, 493L)
  },
  setup = unlink(newk, recursive = TRUE),
  div = k
)
unlink(newk, recursive = TRUE)
case(
  "dir_create deep",
  1L,
  for (x in deep) {
    dir_create(x)
  },
  for (x in deep) {
    dir.create(x, recursive = TRUE)
  },
  setup = unlink(file.path(root, "deep"), recursive = TRUE),
  div = k
)
unlink(c(newd, file.path(root, "deep")), recursive = TRUE)
case(
  "dir_create existing",
  1L,
  dir_create(root),
  dir.create(root, showWarnings = FALSE),
  .Call(fs_mkdir_, root, 493L)
)
case(
  "link_create",
  m,
  link_create(fm, new),
  file.symlink(fm, new),
  .Call(fs_link_create_symbolic_, fm, new),
  setup = unlink(new),
  skip = list(all = link_reason)
)
unlink(new)
case(
  "dir_copy",
  n_src,
  dir_copy(src, cp),
  {
    dir.create(cp)
    file.copy(src, cp, recursive = TRUE)
  },
  setup = unlink(cp, recursive = TRUE)
)
case(
  "dir_delete",
  n_src,
  dir_delete(cp),
  unlink(cp, recursive = TRUE),
  setup = {
    dir.create(cp, showWarnings = FALSE)
    file.copy(src, cp, recursive = TRUE)
  }
)
case("file_temp", 1L, file_temp(), tempfile())

# Diagnostics --------------------------------------------------------------
for (np in unique(c(n, 1L))) {
  fp <- fs_path(f[seq_len(np)])
  case("path of fs_path", np, path(fp, "a"), file.path(fp, "a"))
  case("path_tidy of fs_path", np, path_tidy(fp))
}
case("diag: is_windows()", 1L, ns$is_windows())
case("diag: Sys.info()", 1L, base = Sys.info())
case("diag: Sys.getenv()", 1L, base = Sys.getenv("R_FS_HOME"))
user <- Sys.info()[["user"]]
case(
  "diag: look up one user name",
  1L,
  call = .Call(fs_getpwnam_, user),
  skip = list(all = if (windows) "no user database on Windows")
)
x <- list.files(root, recursive = TRUE, full.names = TRUE, include.dirs = TRUE)
x <- x[sample.int(length(x))]
case(
  "diag: list.files recurse",
  length(x),
  base = list.files(
    root,
    recursive = TRUE,
    full.names = TRUE,
    include.dirs = TRUE
  )
)
case("diag: sort paths", length(x), base = sort(x))
old <- Sys.getlocale("LC_COLLATE")
invisible(Sys.setlocale("LC_COLLATE", "C"))
case(
  "diag: list.files recurse, C collation",
  length(x),
  base = list.files(
    root,
    recursive = TRUE,
    full.names = TRUE,
    include.dirs = TRUE
  )
)
case("diag: sort paths, C collation", length(x), base = sort(x))
invisible(Sys.setlocale("LC_COLLATE", old))

unlink(root, recursive = TRUE)
cat(sprintf(
  "%s, round %d: %d rows in %.0f s\n",
  label,
  round,
  length(rows),
  elapsed()
))
