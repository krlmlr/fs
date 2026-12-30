# The benchmark set, see README.md for the format.
# Each R process that measures sources this file once, with fs attached.
#
# The set should run as much of the package as is practical, coverage.R shows what is missing.
# The names identify the rows of the table, so keep them short and stable.
# An input that hangs on the base would block the job.
# So there are no chains or loops of links with `follow = TRUE` yet, add them once the base handles them.

# Fixtures --------------------------------------------------------------------

top <- tempfile("fs-bench-")
dir.create(top)
top <- normalizePath(top)

# 200 files in 10 directories, never changed
root <- file.path(top, "root")
dirs <- file.path(root, sprintf("dir-%02d", 1:10))
files <- file.path(rep(dirs, each = 20), sprintf("file-%02d.txt", 1:20))
for (dir in dirs) {
  dir.create(dir, recursive = TRUE)
}
invisible(file.create(files))
missing_files <- paste0(files, "-missing")

# 200 links, never changed: absolute, relative, dangling, and to another link
link_dir <- file.path(top, "links")
dir.create(link_dir)
make_links <- function(name, to) {
  links <- file.path(link_dir, sprintf("%s-%02d", name, 1:50))
  file.symlink(rep_len(to, 50), links)
  links
}
file_links <- make_links("file", files)
dir_links <- make_links("dir", file.path("..", "root", basename(dirs)))
dangling_links <- make_links("dangling", "missing")
chained_links <- make_links("chained", basename(file_links))

# One file of each kind that has a color of its own, never changed
special_dir <- file.path(top, "special")
dir.create(special_dir)
special_modes <- c(
  plain = "644",
  exec = "755",
  setuid = "4755",
  setgid = "2755"
)
special_dir_modes <- c(normal = "755", writable = "757", sticky = "1777")
special <- file.path(special_dir, names(special_modes))
special_dirs <- file.path(special_dir, names(special_dir_modes))
special_fifo <- file.path(special_dir, "fifo")
invisible(file.create(special))
invisible(lapply(special_dirs, dir.create))
Sys.chmod(c(special, special_dirs), c(special_modes, special_dir_modes), FALSE)
system2("mkfifo", shQuote(special_fifo))
special <- c(special, special_dirs, special_fifo, "/dev/null", file_links[[1]])

# A small project with nested directories, a hidden file and a link
make_project <- function(path) {
  dir.create(file.path(path, "tests", "testthat"), recursive = TRUE)
  dir.create(file.path(path, "R"))
  file.create(
    file.path(path, c("DESCRIPTION", "NAMESPACE", ".Rbuildignore")),
    file.path(path, "R", sprintf("code-%d.R", 1:8)),
    file.path(path, "tests", "testthat", sprintf("test-%d.R", 1:8))
  )
  file.symlink("DESCRIPTION", file.path(path, "link"))
}
project <- file.path(top, "project")
invisible(make_project(project))

# The benchmarks that change files do it here, reset() is their setup.
work <- file.path(top, "work")
new <- file.path(work, sprintf("new-%03d", 1:100))
new2 <- file.path(work, sprintf("other-%03d", 1:100))
new_project <- file.path(work, "project")
# In another file system on most Linux systems
other <- tempfile(
  rep("fs-bench-", 100),
  if (dir.exists("/dev/shm")) "/dev/shm" else top
)
reset <- function(create = character()) {
  unlink(work, recursive = TRUE)
  dir.create(work)
  file.create(create)
}
invisible(reset())

# Paths that need not exist
paths <- sprintf("/home/user/project-%d/data/file-%04d.csv", 1:10, 1:1000)
relative <- sprintf("project-%d/data/file-%04d.csv", 1:10, 1:1000)
untidy <- sprintf("a//b\\c/%d%s", 1:1000, c("/", "//"))
dots <- sprintf("/home/./user/../project-%d/../file-%d.csv", 1:100, 1:100)
unc <- sprintf("\\\\server\\share\\file-%d.csv", 1:1000)
drives <- sprintf("c:\\users\\dir-%d%s", 1:1000, c("", "\\"))
drives[[1]] <- "c:"
home <- sprintf("~/data/file-%d.csv", 1:1000)
with_na <- replace(paths, c(FALSE, TRUE), NA)
fs_paths <- fs_path(paths)

modes_octal <- rep(c("644", "755", "600", "777"), 25)
modes_symbolic <- rep(c("u=rw,go=r", "a+x", "go-w", "u=rwx,g=rx,o="), 25)
modes_display <- rep(c("rw-r--r--", "rwxr-xr-x", "rw-------", "rwxrwxrwx"), 25)
perms <- fs_perms(modes_octal)
bytes <- fs_bytes(1.5^(0:99))

user <- file.info(files[[1]])

# Helpers ---------------------------------------------------------------------

null <- file(nullfile(), "w")
quietly <- function(expr, colors = FALSE) {
  old <- options(crayon.enabled = colors)
  sink(null)
  on.exit({
    sink()
    options(old)
  })
  expr
}

# The variable selects the expansion of `~` that is the default on Windows.
with_fs_home <- function(expr) {
  Sys.setenv(R_FS_HOME = "/home/user")
  on.exit(Sys.unsetenv("R_FS_HOME"))
  expr
}

# Relative paths need a known working directory.
setwd(root)

# Benchmarks ------------------------------------------------------------------

benchmarks <- list(
  # Build and clean paths
  "path(), 1000 paths" = benchmark(
    path("/home", "user", relative),
    base_r = file.path("/home", "user", relative)
  ),
  "path(), 1 path" = benchmark(
    path("/home", "user"),
    base_r = file.path("/home", "user")
  ),
  "path(ext), 1000 paths" = benchmark(
    path("/home/", relative, ext = "gz"),
    base_r = paste0("/home/", relative, ".gz")
  ),
  "path(), half NA, 1000 paths" = benchmark(path("/home", with_na)),
  "path_tidy(), 1000 paths" = benchmark(
    path_tidy(untidy),
    base_r = sub("/$", "", gsub("[/\\\\]+", "/", untidy))
  ),
  "path_tidy(), tidy, 1000 paths" = benchmark(path_tidy(paths)),
  "path_tidy(), UNC, 1000 paths" = benchmark(path_tidy(unc)),
  "path_tidy(), drives, 1000 paths" = benchmark(path_tidy(drives)),
  "path_tidy(), half NA, 1000 paths" = benchmark(path_tidy(with_na)),
  "path_tidy(), 1 path" = benchmark(path_tidy("a//b")),
  "path_expand(), 1000 paths" = benchmark(
    path_expand(home),
    base_r = path.expand(home)
  ),
  "path_expand(), without ~, 1000 paths" = benchmark(
    path_expand(paths),
    base_r = path.expand(paths)
  ),
  "path_expand(), R_FS_HOME, 1000 paths" = benchmark(
    with_fs_home(path_expand(c(home[1:500], paths[1:499], "~other/data")))
  ),
  "path_expand_r(), 1000 paths" = benchmark(
    path_expand_r(home),
    base_r = path.expand(home)
  ),
  "path_home()" = benchmark(path_home("data"), base_r = path.expand("~/data")),
  "path_home_r()" = benchmark(path_home_r("data")),
  "path_wd()" = benchmark(path_wd("data"), base_r = file.path(getwd(), "data")),
  "path_temp()" = benchmark(
    path_temp("data"),
    base_r = file.path(tempdir(), "data")
  ),
  "path_package()" = benchmark(
    path_package("stats", "DESCRIPTION"),
    base_r = system.file("DESCRIPTION", package = "stats")
  ),
  "path_sanitize(), 1000 names" = benchmark(path_sanitize(untidy)),
  "path_sanitize(replacement), 1000 names" = benchmark(
    path_sanitize(untidy, "_")
  ),

  # Take paths apart
  "path_file(), 1000 paths" = benchmark(
    path_file(paths),
    base_r = basename(paths)
  ),
  "path_dir(), 1000 paths" = benchmark(
    path_dir(paths),
    base_r = dirname(paths)
  ),
  "path_ext(), 1000 paths" = benchmark(
    path_ext(paths),
    base_r = tools::file_ext(paths)
  ),
  "path_ext(), 1 path" = benchmark(
    path_ext(paths[[1]]),
    base_r = tools::file_ext(paths[[1]])
  ),
  "path_ext(), empty" = benchmark(path_ext(character())),
  "path_ext_remove(), 1000 paths" = benchmark(
    path_ext_remove(paths),
    base_r = tools::file_path_sans_ext(paths)
  ),
  "path_ext_set(), 1000 paths" = benchmark(
    path_ext_set(paths, "tsv"),
    base_r = paste0(tools::file_path_sans_ext(paths), ".tsv")
  ),
  "path_ext_set(), 1000 extensions" = benchmark(
    path_ext_set(paths, rep(c("tsv", ".txt"), 500))
  ),
  "path_ext_set(), half NA, 1000 paths" = benchmark(
    path_ext_set(with_na, "tsv")
  ),
  "path_ext<-, 1000 paths" = benchmark({
    x <- paths
    path_ext(x) <- "tsv"
  }),
  "path_split(), 1000 paths" = benchmark(
    path_split(paths),
    base_r = strsplit(paths, "/")
  ),
  "path_join(), 1000 paths" = benchmark(
    path_join(parts),
    base_r = vapply(parts, paste, collapse = "/", ""),
    setup = parts <- strsplit(relative, "/")
  ),
  "path_join(), 1 path" = benchmark(
    path_join(c("home", "user", "data")),
    base_r = paste(c("home", "user", "data"), collapse = "/")
  ),
  "path_select_components(), 100 paths" = benchmark(
    path_select_components(paths[1:100], 1:2)
  ),
  "path_select_components(from = end), 100 paths" = benchmark(
    path_select_components(paths[1:100], 1:2, from = "end")
  ),

  # Compare and resolve paths
  "is_absolute_path(), 1000 paths" = benchmark(
    is_absolute_path(paths),
    base_r = startsWith(paths, "/")
  ),
  "path_norm(), 100 paths" = benchmark(path_norm(dots)),
  "path_norm(), without dots, 100 paths" = benchmark(path_norm(paths[1:100])),
  "path_norm(), relative dots, 100 paths" = benchmark(
    path_norm(c(paste0("../../a/../", 1:98), "a/../..", "."))
  ),
  "path_abs(), 100 paths" = benchmark(path_abs(paths[1:100])),
  "path_abs(), relative, 100 paths" = benchmark(path_abs(relative[1:100])),
  "path_rel(), 100 paths" = benchmark(
    path_rel(paths[1:100], "/home/user"),
    base_r = substring(paths[1:100], nchar("/home/user") + 2)
  ),
  "path_rel(), up, 100 paths" = benchmark(
    path_rel(c(paths[1:98], "/home/other/data", NA), "/home/other/data")
  ),
  "path_common(), 1000 paths" = benchmark(path_common(paths)),
  "path_common(), nothing, 1000 paths" = benchmark(
    path_common(c("other", relative[-1]))
  ),
  "path_has_parent(), 100 paths" = benchmark(
    path_has_parent(paths[1:100], "/home/user"),
    base_r = startsWith(paths[1:100], "/home/user/")
  ),
  "path_has_parent(), 100 parents" = benchmark(
    path_has_parent(paths[[1]], dirname(paths[1:100]))
  ),
  "path_filter(glob), 1000 paths" = benchmark(
    path_filter(paths, glob = "*1.csv"),
    base_r = grep(glob2rx("*1.csv"), paths, value = TRUE)
  ),
  "path_filter(regexp, invert), 1000 paths" = benchmark(
    path_filter(paths, regexp = "1[.]csv$", invert = TRUE),
    base_r = grep("1[.]csv$", paths, value = TRUE, invert = TRUE)
  ),
  "path_real(), 200 files" = benchmark(
    path_real(files),
    base_r = normalizePath(files)
  ),
  "path_real(), 50 chained links" = benchmark(
    path_real(chained_links),
    base_r = normalizePath(chained_links)
  ),
  "path_real(), 1 file" = benchmark(
    path_real(files[[1]]),
    base_r = normalizePath(files[[1]])
  ),

  # fs_path, fs_perms and fs_bytes objects
  "fs_path(), 1000 paths" = benchmark(fs_path(paths)),
  "fs_path(NULL)" = benchmark(fs_path(NULL)),
  "fs_path[], 1000 paths" = benchmark(fs_paths[1:500], base_r = paths[1:500]),
  "fs_path[[]]" = benchmark(fs_paths[[500]], base_r = paths[[500]]),
  "fs_path /, 1000 paths" = benchmark(fs_paths / "data"),
  "fs_path +, 1000 paths" = benchmark(
    fs_paths + ".gz",
    base_r = paste0(paths, ".gz")
  ),
  "fs_path sort(), 1000 paths" = benchmark(
    sort(fs_paths),
    base_r = sort(paths)
  ),
  "fs_path print(), 200 paths" = benchmark(
    quietly(print(fs_path(files))),
    base_r = quietly(print(files))
  ),
  "fs_path print(), short, 200 paths" = benchmark(
    quietly(print(fs_path(basename(files))))
  ),
  "fs_path print(), colors, 200 paths" = benchmark(
    quietly(print(fs_path(files)), colors = TRUE)
  ),
  "fs_path print(), colors, 10 kinds" = benchmark(
    quietly(print(fs_path(special)), colors = TRUE)
  ),
  "fs_path print(), empty" = benchmark(quietly(print(fs_path(NULL)))),
  "fs_perms(), octal, 100 modes" = benchmark(
    fs_perms(modes_octal),
    base_r = as.octmode(modes_octal)
  ),
  "fs_perms(), symbolic, 100 modes" = benchmark(fs_perms(modes_symbolic)),
  "fs_perms(), displayed, 100 modes" = benchmark(fs_perms(modes_display)),
  "fs_perms(mode), 100 modes" = benchmark(fs_perms("a+x", mode = perms)),
  "fs_perms(), 1 mode" = benchmark(
    fs_perms("u=rw,go=r"),
    base_r = as.octmode("644")
  ),
  "fs_perms(), other types" = benchmark({
    fs_perms(NULL)
    fs_perms(420L)
    fs_perms(420)
    fs_perms(as.octmode("644"))
    fs_perms(perms)
  }),
  "fs_perms format(), 100 modes" = benchmark(
    format(perms),
    base_r = format(as.octmode(modes_octal))
  ),
  "fs_perms print(), 100 modes" = benchmark(quietly(print(perms))),
  "fs_perms operators, 100 modes" = benchmark({
    perms & "644"
    perms | "u+x"
    !perms
    perms == "644"
  }),
  "fs_perms [] [[]], 100 modes" = benchmark({
    perms[1:50]
    perms[[50]]
  }),
  "fs_bytes(), 100 strings" = benchmark(fs_bytes(paste0(
    1:100,
    c("", "K", "MB", " GiB")
  ))),
  "fs_bytes(), other types" = benchmark({
    fs_bytes(NULL)
    fs_bytes(100)
    fs_bytes(bytes)
  }),
  "fs_bytes format(), 100 sizes" = benchmark(format(bytes)),
  "fs_bytes print(), 100 sizes" = benchmark(quietly(print(bytes))),
  "fs_bytes arithmetic, 100 sizes" = benchmark({
    bytes + bytes
    bytes - 1
    bytes * 2
    bytes / 2
    bytes^2
  }),
  "fs_bytes comparison, 100 sizes" = benchmark({
    bytes == bytes
    bytes != 1024
    bytes < "1K"
    bytes > "1MB"
    bytes <= 1024
    bytes >= 1024
  }),
  "fs_bytes sum() min() max(), 100 sizes" = benchmark({
    sum(bytes)
    min(bytes)
    max(bytes)
  }),
  "fs_bytes [] [[]], 100 sizes" = benchmark({
    bytes[1:50]
    bytes[[50]]
  }),

  # The same in tibbles and data frames of the tidyverse
  "vctrs, fs_path" = benchmark({
    vctrs::vec_c(fs_paths, fs_paths)
    vctrs::vec_c(fs_paths, "a")
    vctrs::vec_c("a", fs_paths)
    vctrs::vec_cast(fs_paths, character())
  }),
  "vctrs, fs_perms" = benchmark({
    vctrs::vec_c(perms, perms)
    vctrs::vec_c(perms, 420L)
    vctrs::vec_c(420L, perms)
    vctrs::vec_c(perms, 420)
    vctrs::vec_c(420, perms)
    vctrs::vec_c(perms, "644")
    vctrs::vec_c("644", perms)
    vctrs::vec_cast(perms, integer())
    vctrs::vec_cast(perms, double())
    vctrs::vec_cast(perms, character())
  }),
  "vctrs, fs_bytes" = benchmark({
    vctrs::vec_c(bytes, bytes)
    vctrs::vec_c(bytes, 1)
    vctrs::vec_c(1, bytes)
    vctrs::vec_cast(bytes, double())
    vctrs::vec_c(fs_bytes(1:100), 1L)
    vctrs::vec_c(1L, fs_bytes(1:100))
    vctrs::vec_cast(fs_bytes(1:100), integer())
  }),
  "pillar, 3 types, 100 rows" = benchmark({
    for (x in list(fs_paths[1:100], perms, bytes)) {
      pillar::type_sum(x)
      pillar::pillar_shaft(x)
    }
  }),

  # Ask about files
  "file_info(), 200 files" = benchmark(
    file_info(files),
    base_r = file.info(files)
  ),
  "file_info(), 1 file" = benchmark(
    file_info(files[[1]]),
    base_r = file.info(files[[1]])
  ),
  "file_info(), 200 missing" = benchmark(
    file_info(missing_files),
    base_r = file.info(missing_files)
  ),
  "file_info(), 10 kinds" = benchmark(file_info(special)),
  "file_info(), 50 links" = benchmark(file_info(file_links)),
  "file_info(follow), 50 links" = benchmark(
    file_info(file_links, follow = TRUE),
    base_r = file.info(file_links)
  ),
  "file_info(follow), 50 relative links" = benchmark(
    file_info(dir_links, follow = TRUE),
    base_r = file.info(dir_links)
  ),
  # The name is too long, this is an error and not a missing file.
  "file_info(fail = FALSE), 1 error" = benchmark(
    suppressWarnings(file_info(strrep("a", 1000), fail = FALSE))
  ),
  "file_size(), 200 files" = benchmark(
    file_size(files),
    base_r = file.size(files)
  ),
  "file_exists(), 200 files" = benchmark(
    file_exists(files),
    base_r = file.exists(files)
  ),
  "file_exists(), 1 file" = benchmark(
    file_exists(files[[1]]),
    base_r = file.exists(files[[1]])
  ),
  "file_exists(), 200 missing" = benchmark(
    file_exists(missing_files),
    base_r = file.exists(missing_files)
  ),
  "file_exists(), 50 chained links" = benchmark(
    file_exists(chained_links),
    base_r = file.exists(chained_links)
  ),
  "file_access(), 200 files" = benchmark(
    file_access(files),
    base_r = file.access(files)
  ),
  "file_access(read, write), 200 files" = benchmark(
    file_access(files, c("read", "write")),
    base_r = file.access(files, 6)
  ),
  "dir_exists(), 200 files" = benchmark(
    dir_exists(files),
    base_r = dir.exists(files)
  ),
  "dir_exists(), 50 links" = benchmark(
    dir_exists(dir_links),
    base_r = dir.exists(dir_links)
  ),
  "dir_exists(), 1 directory" = benchmark(
    dir_exists(root),
    base_r = dir.exists(root)
  ),
  "link_exists(), 200 files" = benchmark(link_exists(files)),
  "link_exists(), 50 dangling links" = benchmark(link_exists(dangling_links)),
  "is_file(), 200 files" = benchmark(
    is_file(files),
    base_r = utils::file_test("-f", files)
  ),
  "is_dir(), 200 files" = benchmark(
    is_dir(files),
    base_r = utils::file_test("-d", files)
  ),
  "is_dir(), 50 links" = benchmark(
    is_dir(dir_links),
    base_r = utils::file_test("-d", dir_links)
  ),
  "is_dir(), 50 dangling links" = benchmark(
    is_dir(dangling_links),
    base_r = utils::file_test("-d", dangling_links)
  ),
  "is_link(), 200 files" = benchmark(
    is_link(files),
    base_r = nzchar(Sys.readlink(files))
  ),
  "is_file_empty(), 200 files" = benchmark(
    is_file_empty(files),
    base_r = file.size(files) == 0
  ),
  "is_dir_empty(), 1 directory" = benchmark(
    is_dir_empty(dirs[[1]]),
    base_r = length(list.files(dirs[[1]])) == 0
  ),
  "link_path(), 50 links" = benchmark(
    link_path(file_links),
    base_r = Sys.readlink(file_links)
  ),
  "user_ids()" = benchmark(user_ids()),
  "group_ids()" = benchmark(group_ids()),

  # List directories
  "dir_ls(), 20 files" = benchmark(
    dir_ls(dirs[[1]]),
    base_r = list.files(dirs[[1]], full.names = TRUE)
  ),
  "dir_ls(), working directory" = benchmark(dir_ls(), base_r = list.files()),
  "dir_ls(), 10 directories" = benchmark(
    dir_ls(dirs),
    base_r = list.files(dirs, full.names = TRUE)
  ),
  "dir_ls(recurse = TRUE), 200 files" = benchmark(
    dir_ls(root, recurse = TRUE),
    base_r = list.files(
      root,
      all.files = TRUE,
      full.names = TRUE,
      recursive = TRUE,
      include.dirs = TRUE
    )
  ),
  "dir_ls(sort = FALSE), 200 files" = benchmark(
    dir_ls(root, recurse = TRUE, sort = FALSE),
    base_r = list.files(
      root,
      all.files = TRUE,
      full.names = TRUE,
      recursive = TRUE,
      include.dirs = TRUE
    )
  ),
  "dir_ls(recurse = 1), 200 files" = benchmark(dir_ls(root, recurse = 1)),
  "dir_ls(all), project" = benchmark(
    dir_ls(project, all = TRUE, recurse = TRUE)
  ),
  "dir_ls(glob), 200 files" = benchmark(
    dir_ls(root, recurse = TRUE, glob = "*1.txt"),
    base_r = list.files(
      root,
      glob2rx("*1.txt"),
      full.names = TRUE,
      recursive = TRUE
    )
  ),
  "dir_ls(regexp, invert), 200 files" = benchmark(
    dir_ls(root, recurse = TRUE, regexp = "1[.]txt$", invert = TRUE)
  ),
  "dir_ls(type = directory), 200 files" = benchmark(
    dir_ls(root, recurse = TRUE, type = "directory"),
    base_r = list.dirs(root)
  ),
  "dir_ls(type = symlink), 200 links" = benchmark(
    dir_ls(link_dir, type = "symlink")
  ),
  "dir_ls(fail = FALSE), 1 error" = benchmark(
    suppressWarnings(dir_ls(missing_files[[1]], fail = FALSE))
  ),
  "dir_map(), 200 files" = benchmark(
    dir_map(root, identity, recurse = TRUE),
    base_r = lapply(
      list.files(root, full.names = TRUE, recursive = TRUE),
      identity
    )
  ),
  "dir_walk(), 200 files" = benchmark(dir_walk(root, identity, recurse = TRUE)),
  "dir_info(recurse = TRUE), 200 files" = benchmark(
    dir_info(root, recurse = TRUE),
    base_r = file.info(list.files(
      root,
      full.names = TRUE,
      recursive = TRUE,
      include.dirs = TRUE
    ))
  ),
  "dir_tree(), project" = benchmark(quietly(dir_tree(project))),
  "dir_tree(), colors, project" = benchmark(
    quietly(dir_tree(project), colors = TRUE)
  ),

  # Create
  "file_create(), 100 files" = benchmark(
    file_create(new),
    base_r = file.create(new),
    setup = reset()
  ),
  "file_create(), 1 file" = benchmark(
    file_create(new[[1]]),
    base_r = file.create(new[[1]]),
    setup = reset()
  ),
  "file_touch(), 100 files" = benchmark(
    file_touch(new),
    base_r = Sys.setFileTime(new, Sys.time()),
    setup = reset(new)
  ),
  "file_touch(), 100 new files" = benchmark(file_touch(new), setup = reset()),
  "dir_create(), 100 directories" = benchmark(
    dir_create(new),
    base_r = for (path in new) {
      dir.create(path)
    },
    setup = reset()
  ),
  "dir_create(recurse = FALSE), 100 directories" = benchmark(
    dir_create(new, recurse = FALSE),
    base_r = for (path in new) {
      dir.create(path)
    },
    setup = reset()
  ),
  "dir_create(), nested" = benchmark(
    dir_create(work, "a", "b", "c", "d"),
    base_r = dir.create(file.path(work, "a", "b", "c", "d"), recursive = TRUE),
    setup = reset()
  ),
  "dir_create(), existing" = benchmark(
    dir_create(root),
    base_r = dir.create(root, showWarnings = FALSE)
  ),
  "dir_create(), 50 existing links" = benchmark(dir_create(dir_links)),
  "dir_create(), working directory" = benchmark(
    dir_create("."),
    base_r = dir.create(".", showWarnings = FALSE)
  ),
  "link_create(), 100 links" = benchmark(
    link_create(files[1:100], new),
    base_r = file.symlink(files[1:100], new),
    setup = reset()
  ),
  "link_create(), 50 existing" = benchmark(
    link_create(files[1:50], file_links)
  ),
  "link_create(symbolic = FALSE), 100 links" = benchmark(
    link_create(files[1:100], new, symbolic = FALSE),
    base_r = file.link(files[1:100], new),
    setup = reset()
  ),
  "file_temp()" = benchmark(file_temp(), base_r = tempfile()),
  "file_temp(ext)" = benchmark(
    file_temp(ext = "txt"),
    base_r = tempfile(fileext = ".txt")
  ),
  "file_temp_push(), file_temp_pop()" = benchmark({
    file_temp_push(c("/tmp/a", "/tmp/b"))
    file_temp_pop()
    file_temp()
  }),

  # Change
  "file_chmod(), octal, 100 files" = benchmark(
    file_chmod(new, "600"),
    base_r = Sys.chmod(new, "600"),
    setup = reset(new)
  ),
  "file_chmod(), symbolic, 100 files" = benchmark(
    file_chmod(new, "a+x"),
    setup = reset(new)
  ),
  "file_chown(), 100 files" = benchmark(
    file_chown(new, user$uid, user$gid),
    setup = reset(new)
  ),
  "file_chown(), names, 100 files" = benchmark(
    file_chown(new, user$uname, user$grname),
    setup = reset(new)
  ),
  "file_chown(), defaults, 1 file" = benchmark(
    file_chown(new[[1]]),
    setup = reset(new[[1]])
  ),
  "file_show()" = benchmark(file_show(files[[1]], browser = identity)),

  # Copy and move
  "file_copy(), 100 files" = benchmark(
    file_copy(files[1:100], new),
    base_r = file.copy(files[1:100], new),
    setup = reset()
  ),
  "file_copy(), 1 file" = benchmark(
    file_copy(files[[1]], new[[1]]),
    base_r = file.copy(files[[1]], new[[1]]),
    setup = reset()
  ),
  "file_copy(overwrite), 100 files" = benchmark(
    file_copy(files[1:100], new, overwrite = TRUE),
    base_r = file.copy(files[1:100], new, overwrite = TRUE),
    setup = reset(new)
  ),
  "file_copy(), into directory, 20 files" = benchmark(
    file_copy(files[1:20], work),
    base_r = file.copy(files[1:20], work),
    setup = reset()
  ),
  "file_move(), 100 files" = benchmark(
    file_move(new, new2),
    base_r = file.rename(new, new2),
    setup = reset(new)
  ),
  "file_move(), into directory, 100 files" = benchmark(
    file_move(new, new_project),
    setup = {
      reset(new)
      dir.create(new_project)
    }
  ),
  "file_move(), other file system, 100 files" = benchmark(
    file_move(other, new),
    setup = {
      reset()
      file.create(other)
    }
  ),
  "link_copy(), 50 links" = benchmark(
    link_copy(file_links, new[1:50]),
    base_r = file.symlink(Sys.readlink(file_links), new[1:50]),
    setup = reset()
  ),
  "link_copy(overwrite), 50 links" = benchmark(
    link_copy(file_links, new[1:50], overwrite = TRUE),
    setup = {
      reset()
      file.symlink("other", new[1:50])
    }
  ),
  "dir_copy(), project" = benchmark(
    dir_copy(project, new_project),
    base_r = file.copy(project, work, recursive = TRUE),
    setup = reset()
  ),
  "dir_copy(), into directory, project" = benchmark(
    dir_copy(project, work),
    base_r = file.copy(project, work, recursive = TRUE),
    setup = reset()
  ),

  # Delete
  "file_delete(), 100 files" = benchmark(
    file_delete(new),
    base_r = unlink(new),
    setup = reset(new)
  ),
  "file_delete(), 1 file" = benchmark(
    file_delete(new[[1]]),
    base_r = unlink(new[[1]]),
    setup = reset(new[[1]])
  ),
  "link_delete(), 50 links" = benchmark(
    link_delete(new[1:50]),
    base_r = unlink(new[1:50]),
    setup = {
      reset()
      file.symlink("other", new[1:50])
    }
  ),
  "dir_delete(), project" = benchmark(
    dir_delete(new_project),
    base_r = unlink(new_project, recursive = TRUE),
    setup = {
      reset()
      make_project(new_project)
    }
  )
)
