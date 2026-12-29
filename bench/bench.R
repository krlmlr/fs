# Usage: Rscript bench.R <lib> [n]; prints fs ms, base ms, ratio
args <- commandArgs(TRUE)
library(fs, lib.loc = args[1])
n <- if (length(args) > 1) as.integer(args[2]) else 5000L
invisible(loadNamespace("tibble"))
root <- tempfile("fsb")
dir.create(root)
root <- normalizePath(root)
sub <- file.path(root, sprintf("d%03d", 1:100))
invisible(lapply(sub, dir.create))
f <- file.path(rep(sub, length.out = n), sprintf("file_%05d.txt", seq_len(n)))
invisible(file.create(f))
lnk <- sub("txt$", "lnk", head(f, 1000))
invisible(file.symlink(head(f, 1000), lnk))
flat <- file.path(root, "d001")
one <- f[1]
tm <- function(e, setup = NULL, min_t = 0.15, max_it = 200L) {
  ts <- numeric()
  env <- globalenv()
  t0 <- proc.time()[[3]]
  repeat {
    eval(setup, env)
    a <- bench::hires_time()
    eval(e, env)
    ts <- c(ts, bench::hires_time() - a)
    if (
      length(ts) >= 3 && (proc.time()[[3]] - t0 > min_t || length(ts) >= max_it)
    ) {
      break
    }
  }
  median(ts) * 1000
}
cmp <- function(name, fs, base, setup = NULL) {
  fs <- substitute(fs)
  base <- substitute(base)
  setup <- substitute(setup)
  eval(setup, globalenv())
  eval(fs, globalenv())
  eval(setup, globalenv())
  eval(base, globalenv())
  a <- tm(fs, setup)
  b <- tm(base, setup)
  cat(sprintf("%-28s %10.3f %10.3f %7.1fx\n", name, a, b, a / b))
}
cmp(
  "dir_ls recurse",
  dir_ls(root, recurse = TRUE),
  list.files(root, recursive = TRUE, full.names = TRUE, include.dirs = TRUE)
)
cmp("dir_ls flat", dir_ls(flat), list.files(flat, full.names = TRUE))
cmp(
  "dir_ls glob",
  dir_ls(root, recurse = TRUE, glob = "*1.txt"),
  list.files(root, "1[.]txt$", recursive = TRUE, full.names = TRUE)
)
cmp(
  "dir_ls type=directory",
  dir_ls(root, recurse = TRUE, type = "directory"),
  list.dirs(root)
)
cmp(
  "dir_info",
  dir_info(root, recurse = TRUE),
  file.info(list.files(
    root,
    recursive = TRUE,
    full.names = TRUE,
    include.dirs = TRUE
  ))
)
cmp("file_info", file_info(f), file.info(f))
cmp("file_size", file_size(f), file.size(f))
cmp("file_exists", file_exists(f), file.exists(f))
cmp("file_exists 1", file_exists(one), file.exists(one))
cmp("dir_exists", dir_exists(f), dir.exists(f))
cmp("dir_exists 1", dir_exists(root), dir.exists(root))
cmp("is_file", is_file(f), utils::file_test("-f", f))
cmp("is_dir", is_dir(f), utils::file_test("-d", f))
cmp("is_link", is_link(f), nzchar(Sys.readlink(f)))
cmp("file_access", file_access(f, "read"), file.access(f, 4))
cmp("link_path", link_path(lnk), Sys.readlink(lnk))
cmp("path_real", path_real(f), normalizePath(f))
cmp("path", path(root, "a", f), file.path(root, "a", f))
cmp("path 1", path(root, "a"), file.path(root, "a"))
cmp("path_file", path_file(f), basename(f))
cmp("path_dir", path_dir(f), dirname(f))
cmp("path_ext", path_ext(f), tools::file_ext(f))
cmp("path_ext_remove", path_ext_remove(f), tools::file_path_sans_ext(f))
cmp("path_expand", path_expand(f), path.expand(f))
cmp("path_abs", path_abs(f), normalizePath(f))
cmp("path_norm", path_norm(f), normalizePath(f))
cmp(
  "path_rel (500)",
  path_rel(head(f, 500), root),
  substring(head(f, 500), nchar(root) + 2)
)
cmp("path_split", path_split(f), strsplit(f, "/"))
new <- file.path(root, sprintf("new%05d", seq_len(n)))
new2 <- paste0(new, "b")
cmp("file_create", file_create(new), file.create(new), unlink(new))
cmp("file_create 1", file_create(new[1]), file.create(new[1]), unlink(new[1]))
cmp(
  "file_touch",
  file_touch(new),
  Sys.setFileTime(new, Sys.time()),
  file.create(new)
)
cmp("file_delete", file_delete(new), unlink(new), file.create(new))
cmp("file_delete 1", file_delete(new[1]), unlink(new[1]), file.create(new[1]))
cmp("file_copy", file_copy(f, new), file.copy(f, new), unlink(new))
cmp("file_move", file_move(new, new2), file.rename(new, new2), {
  file.create(new)
  unlink(new2)
})
cmp("file_chmod", file_chmod(f, "644"), Sys.chmod(f, "644"))
cmp(
  "dir_create",
  dir_create(head(new, 500)),
  for (p in head(new, 500)) {
    dir.create(p)
  },
  unlink(head(new, 500), recursive = TRUE)
)
cmp(
  "dir_create deep 1",
  dir_create(file.path(root, "p/q/r/s")),
  dir.create(file.path(root, "p/q/r/s"), recursive = TRUE),
  unlink(file.path(root, "p"), recursive = TRUE)
)
cmp(
  "dir_create exists",
  dir_create(root),
  dir.create(root, showWarnings = FALSE)
)
unlink(new, recursive = TRUE)
unlink(new2)
cmp("link_create", link_create(f, new), file.symlink(f, new), unlink(new))
cp <- file.path(root, "cp")
cp2 <- file.path(root, "cp2")
dir.create(cp)
src <- file.path(cp, "src")
dir.create(src)
invisible(file.copy(sub[1:20], src, recursive = TRUE))
cmp("dir_delete", dir_delete(cp2), unlink(cp2, recursive = TRUE), {
  dir.create(cp2)
  file.copy(src, cp2, recursive = TRUE)
})
cmp(
  "dir_copy",
  dir_copy(src, cp2),
  {
    dir.create(cp2)
    file.copy(src, cp2, recursive = TRUE)
  },
  unlink(cp2, recursive = TRUE)
)
cmp("file_temp", file_temp(), tempfile())
unlink(root, recursive = TRUE)
