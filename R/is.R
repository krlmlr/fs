#' Functions to test for file types
#'
#' @return A named logical vector, where the names give the paths. If the given
#'   object does not exist, `NA` is returned.
#' @seealso [file_exists()], [dir_exists()] and [link_exists()] if you want
#'   to ensure that the path also exists.
#' @template fs
#' @importFrom stats setNames
#' @inheritParams file_info
#' @export
#' @examples
#' \dontshow{.old_wd <- setwd(tempdir())}
#' dir_create("d")
#'
#' file_create("d/file.txt")
#' dir_create("d/dir")
#' link_create(path(path_abs("d"), "file.txt"), "d/link")
#'
#' paths <- dir_ls("d")
#' is_file(paths)
#' is_dir(paths)
#' is_link(paths)
#'
#' # Cleanup
#' dir_delete("d")
#' \dontshow{setwd(.old_wd)}
is_file <- function(path, follow = TRUE) {
  is_type(path, "file", follow = follow)
}

#' @rdname is_file
#' @export
is_dir <- function(path, follow = TRUE) {
  is_type(path, "directory", follow = follow)
}

#' @rdname is_file
#' @export
is_link <- function(path) {
  is_type(path, "symlink", follow = FALSE)
}

#' @rdname is_file
#' @export
is_file_empty <- function(path, follow = TRUE) {
  res <- .Call(
    fs_is_empty_,
    path_expand(path),
    as.character(path_tidy(path)),
    follow
  )
  if (is.null(res)) {
    info <- file_info_or_loop(path, follow = follow)
    return(setNames(!is.na(info$size) & info$size == 0, info$path))
  }

  # Links to follow, their names are the paths of the targets, or errors
  rows <- which(is.na(res))
  if (length(rows) > 0) {
    info <- file_info_or_loop(path[rows], follow = follow)
    res[rows] <- !is.na(info$size) & info$size == 0
    names(res)[rows] <- as.character(info$path)
  }
  res
}

is_type <- function(path, type, follow) {
  names <- if (is.object(path)) unclass_fs_path(path) else path
  res <- .Call(
    fs_is_type_,
    path_expand(path),
    as.character(names),
    file_types[[type]],
    follow
  )
  if (is.null(res)) {
    # `file_info()` signals the right condition
    info <- file_info_or_loop(path, follow = follow)
    res <- setNames(!is.na(info$type) & info$type == type, path)
  }
  res
}

# Like `file_info()`, but a loop of links to follow is not an error.
# It does not lead to any file, so it has missing values like a missing file.
file_info_or_loop <- function(path, follow) {
  withCallingHandlers(
    file_info(path, fail = FALSE, follow = follow),
    fs_error = function(cnd) {
      if (!inherits(cnd, "warning")) {
        return()
      }
      if (follow && inherits(cnd, "ELOOP")) {
        invokeRestart("muffleWarning")
      }
      # All else is an error, as with `fail = TRUE`
      class(cnd)[class(cnd) == "warning"] <- "error"
      stop(cnd)
    }
  )
}

#' Test if a path is an absolute path
#'
#' @template fs
#' @export
#' @examples
#' is_absolute_path("/foo")
#' is_absolute_path("C:\\foo")
#' is_absolute_path("\\\\myserver\\foo\\bar")
#'
#' is_absolute_path("foo/bar")
is_absolute_path <- function(path) {
  .Call(fs_is_absolute_, path_tidy(path))
}

#' Check if a directory is empty
#'
#' This function checks whether a given directory is empty or not.
#'
#' @param path A character string specifying the path to the directory to check.
#'
#' @return A logical value. Returns \code{TRUE} if the directory is empty,
#'         \code{FALSE} otherwise.
#'
#' @examples
#' \dontrun{
#' is_dir_empty("path/to/empty/directory")  # Returns TRUE
#' is_dir_empty("path/to/non-empty/directory")  # Returns FALSE
#' }
#'
#' @export
is_dir_empty <- function(path) {
  length(dir_ls(path)) == 0
}
