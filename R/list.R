#' List files
#'
#' @description
#' `dir_ls()` is equivalent to the `ls` command. It returns filenames as a
#' named `fs_path` character vector. The names are equivalent to the values,
#' which is useful for passing onto functions like `purrr::map_dfr()`.
#'
#' `dir_info()` is equivalent to `ls -l` and a shortcut for
#' `file_info(dir_ls())`.
#'
#' `dir_map()` applies a function `fun()` to each entry in the path and returns
#' the result in a list.
#'
#' `dir_walk()` calls `fun` for its side-effect and returns the input `path`.
#'
#' @param type File type(s) to return, one or more of "any", "file", "directory",
#'   "symlink", "FIFO", "socket", "character_device" or "block_device".
#' @param recurse If `TRUE` recurse fully, if a positive number the number of levels
#'   to recurse.
#' @param recursive (Deprecated) If `TRUE` recurse fully.
#' @inheritParams path_filter
#' @param all If `TRUE` hidden files are also returned.
#' @param fail Should the call fail (the default) or warn if a file cannot be
#'   accessed.
#' @param sort If `FALSE`, the entries of each directory are in the order in
#'   which the system returns them. This is faster and needs less memory, in
#'   particular for large directories. Has no effect on Windows, where the order
#'   is always that of the system.
#' @template fs
#' @export
#' @examples
#' \dontshow{.old_wd <- setwd(tempdir())}
#' dir_ls(R.home("share"), type = "directory")
#'
#' # Create a shorter link
#' link_create(system.file(package = "base"), "base")
#'
#' dir_ls("base", recurse = TRUE, glob = "*.R")
#'
#' # If you need the full paths input an absolute path
#' dir_ls(path_abs("base"))
#'
#' dir_map("base", identity)
#'
#' dir_walk("base", str)
#'
#' dir_info("base")
#'
#' # Cleanup
#' link_delete("base")
#' \dontshow{setwd(.old_wd)}
dir_ls <- function(
  path = ".",
  all = FALSE,
  recurse = FALSE,
  type = "any",
  glob = NULL,
  regexp = NULL,
  invert = FALSE,
  fail = TRUE,
  ...,
  recursive,
  sort = TRUE
) {
  assert_no_missing(path)
  assert_flag(sort)

  if (!missing(recursive)) {
    recurse <- recursive
    warning(
      "`recursive` is deprecated, please use `recurse` instead",
      immediate. = TRUE,
      call. = FALSE
    )
  }

  old <- path_expand(path)

  recurse <- recurse_levels(recurse)
  type <- directory_entry_mask(type)

  files <- .Call(fs_dir_ls_, old, all, type, as.integer(recurse), fail, sort)

  path_filter(files, glob, regexp, invert = invert, ...)
}

directory_entry_types <- c(
  "any" = -1L,
  "unknown" = 1L,
  "file" = 2L,
  "directory" = 4L,
  "symlink" = 8L,
  "FIFO" = 16L,
  "socket" = 32L,
  "character_device" = 64L,
  "block_device" = 128L
)

directory_entry_mask <- function(type) {
  # The default, avoid the cost of `match.arg()`
  if (identical(type, "any")) {
    return(-1L)
  }
  type <- match.arg(type, names(directory_entry_types), several.ok = TRUE)
  sum(directory_entry_types[type])
}

recurse_levels <- function(recurse) {
  if (is.logical(recurse)) {
    return(if (isTRUE(recurse)) -1L else 0L)
  }
  # The C++ code reads the first element
  assert("`recurse` must not be empty", length(recurse) > 0)
  recurse
}

#' @rdname dir_ls
#' @param fun A function, taking one parameter, the current path entry.
#' @export
dir_map <- function(
  path = ".",
  fun,
  all = FALSE,
  recurse = FALSE,
  type = "any",
  fail = TRUE,
  sort = TRUE
) {
  assert_no_missing(path)
  assert_flag(sort)

  recurse <- recurse_levels(recurse)
  type <- directory_entry_mask(type)

  old <- path_expand(path)

  .Call(
    fs_dir_map_,
    old,
    fun,
    all,
    type,
    as.integer(recurse),
    fail,
    sort
  )
}

#' @rdname dir_ls
#' @export
dir_walk <- function(
  path = ".",
  fun,
  all = FALSE,
  recurse = FALSE,
  type = "any",
  fail = TRUE,
  sort = TRUE
) {
  assert_no_missing(path)
  assert_flag(sort)

  old <- path_expand(path)

  dir_map(old, fun, all, recurse, type, fail, sort)
  invisible(path_tidy(path))
}

#' @rdname dir_ls
#' @inheritParams file_info
#' @export
dir_info <- function(
  path = ".",
  all = FALSE,
  recurse = FALSE,
  type = "any",
  regexp = NULL,
  glob = NULL,
  fail = TRUE,
  ...,
  sort = TRUE,
  owner_names = TRUE
) {
  assert_no_missing(path)
  assert_flag(owner_names)

  file_info(
    dir_ls(
      path = path,
      all = all,
      recurse = recurse,
      type = type,
      regexp = regexp,
      glob = glob,
      fail = fail,
      ...,
      sort = sort
    ),
    fail = fail,
    owner_names = owner_names
  )
}
