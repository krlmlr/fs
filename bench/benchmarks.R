# The benchmark set, see README.md for the format.
# Each R process that measures sources this file once, with fs attached.

# Fixtures --------------------------------------------------------------------

root <- tempfile("fs-bench-")
dirs <- file.path(root, sprintf("dir-%02d", 1:10))
files <- file.path(rep(dirs, each = 20), sprintf("file-%02d.txt", 1:20))
for (dir in dirs) {
  dir.create(dir, recursive = TRUE)
}
invisible(file.create(files))

untidy <- sprintf("a//b\\c/%d/", 1:1000)

# Benchmarks ------------------------------------------------------------------

benchmarks <- list(
  "path_tidy(), 1000 paths" = benchmark(
    path_tidy(untidy),
    base_r = sub("/$", "", gsub("[/\\\\]+", "/", untidy))
  ),
  "file_info(), 200 files" = benchmark(
    file_info(files),
    base_r = file.info(files)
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
  )
)
