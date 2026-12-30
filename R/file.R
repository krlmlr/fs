#' Query file metadata
#'
#' Compared to [file.info()] the full results of a `stat(2)` system call are
#' returned and some columns are returned as S3 classes to make manipulation
#' more natural. On systems which do not support all metadata (such as Windows)
#' default values are used.
#' @template fs
#' @param follow If `TRUE`, symbolic links will be followed (recursively) and
#'   the results will be that of the final file rather than the link.
#' @param owner_names If `FALSE`, the `user` and `group` columns contain the
#'   numeric ids (as character vectors, like `ls -n`) instead of the names. This
#'   avoids the lookup of the names, which can be slow if there are many owners
#'   or if the system queries a directory service such as LDAP. Has no effect on
#'   Windows, where these columns are always missing. In `dir_info()`, this
#'   argument must be given by its full name.
#' @inheritParams dir_ls
#' @return A data.frame with metadata for each file. This is a tibble if the
#'   tibble package is installed, unless `options(fs.use_tibble = FALSE)` is
#'   set. Columns returned are as follows.
#'  \item{path}{The input path, as a [fs_path()] character vector.}
#'  \item{type}{The file type, as a factor of file types.}
#'  \item{size}{The file size, as a [fs_bytes()] numeric vector.}
#'  \item{permissions}{The file permissions, as a [fs_perms()] integer vector.}
#'  \item{modification_time}{The time of last data modification, as a [POSIXct] datetime.}
#'  \item{user}{The file owner name, or the id as a string with
#'    `owner_names = FALSE` - as a character vector.}
#'  \item{group}{The file group name, or the id as a string with
#'    `owner_names = FALSE` - as a character vector.}
#'  \item{device_id}{The file device id - as a numeric vector.}
#'  \item{hard_links}{The number of hard links to the file - as a numeric vector.}
#'  \item{special_device_id}{The special device id of the file - as a numeric vector.}
#'  \item{inode}{The inode of the file - as a numeric vector.}
#'  \item{block_size}{The optimal block for the file - as a numeric vector.}
#'  \item{blocks}{The number of blocks allocated for the file - as a numeric vector.}
#'  \item{flags}{The user defined flags for the file - as an integer vector.}
#'  \item{generation}{The generation number for the file - as a numeric vector.}
#'  \item{access_time}{The time of last access - as a [POSIXct] datetime.}
#'  \item{change_time}{The time of last file status change - as a [POSIXct] datetime.}
#'  \item{birth_time}{The time when the inode was created - as a [POSIXct] datetime.}
#' @seealso [dir_info()] to display file information for files in a given
#'   directory.
#' @examples
#' \dontshow{.old_wd <- setwd(tempdir())}
#' write.csv(mtcars, "mtcars.csv")
#' file_info("mtcars.csv")
#'
#' # Files in the working directory modified more than 20 days ago
#' files <- file_info(dir_ls())
#' files$path[difftime(Sys.time(), files$modification_time, units = "days") > 20]
#'
#' # Cleanup
#' file_delete("mtcars.csv")
#' \dontshow{setwd(.old_wd)}
#' @export
file_info <- function(path, fail = TRUE, follow = FALSE, owner_names = TRUE) {
  assert_flag(owner_names)

  res <- .Call(fs_stat_, path_expand(path), path_tidy(path), fail, owner_names)

  if (follow && any(res$type == "symlink", na.rm = TRUE)) {
    res <- follow_links(res, path, fail, owner_names)
  }

  as_tibble(res)
}

# Replace the rows of links with those of the files they finally point to
follow_links <- function(res, path, fail, owner_names) {
  start <- res$path
  rows <- which(res$type == "symlink")

  # No system follows more links than this. It is a safeguard for targets that
  # mean something else to the system, e.g. with a backslash in a file name
  max_hops <- 64L
  hops <- 0L

  while (length(rows) > 0) {
    path[rows] <- link_target(path[rows])
    res <- replace_rows(
      res,
      rows,
      .Call(
        fs_stat_,
        path_expand(path[rows]),
        path_tidy(path[rows]),
        fail,
        owner_names
      )
    )
    rows <- rows[which(res$type[rows] == "symlink")]
    hops <- hops + 1L

    # What still is a link is part of a chain or of a loop. The system tells
    # which, once is enough
    if (hops == 1L || hops == max_hops) {
      is_loop <- .Call(
        fs_is_loop_,
        path_expand(start[rows]),
        fail,
        hops == max_hops
      )
      # Loops have no metadata, and the path is that of the first link
      loops <- rows[is_loop]
      res[loops, ] <- NA
      res$path[loops] <- start[loops]
      rows <- rows[!is_loop]
    }
  }

  res
}

# `x[rows, ] <- value` for data frames with the same columns, without the
# overhead of the data frame method
replace_rows <- function(x, rows, value) {
  class <- class(x)
  x <- unclass(x)
  value <- unclass(value)
  for (i in seq_along(x)) {
    x[[i]][rows] <- value[[i]]
  }
  class(x) <- class
  x
}

# The path a link points to, relative to where `path` is relative to
link_target <- function(path) {
  target <- as.character(link_path(path))

  # Here a leading `~` is part of a file name
  is_relative <- !is_absolute_path(target) | startsWith(target, "~")

  # `path_dir()` expands a tilde like R, which can be another home directory
  has_tilde <- startsWith(path, "~")
  path[has_tilde] <- path_expand(path[has_tilde])

  target[is_relative] <- path(path_dir(path[is_relative]), target[is_relative])
  target
}

#' @export
#' @rdname file_info
file_size <- function(path, fail = TRUE) {
  .Call(fs_size_, path_expand(path), as.character(path), fail)
}

file_types <- c(
  "any" = -1,
  "block_device" = 0L,
  "character_device" = 1L,
  "directory" = 2L,
  "FIFO" = 3L,
  "symlink" = 4L,
  "file" = 5L,
  "socket" = 6L
)

#' Change file permissions
#' @template fs
#' @param mode A character representation of the mode, in either hexidecimal or symbolic format.
#' @details **Cross-compatibility warning:** File permissions differ on Windows
#'   from POSIX systems. Windows does not use an executable bit, so attempting
#'   to change this will have no effect. Windows also does not have user
#'   groups, so only the user permissions (`u`) are relevant.
#' @export
#' @examples
#' \dontshow{.old_wd <- setwd(tempdir())}
#' file_create("foo", mode = "000")
#' file_chmod("foo", "777")
#' file_info("foo")$permissions
#'
#' file_chmod("foo", "u-x")
#' file_info("foo")$permissions
#'
#' file_chmod("foo", "a-wrx")
#' file_info("foo")$permissions
#'
#' file_chmod("foo", "u+wr")
#' file_info("foo")$permissions
#'
#' # It is also vectorized
#' files <- c("foo", file_create("bar", mode = "000"))
#' file_chmod(files, "a+rwx")
#' file_info(files)$permissions
#'
#' file_chmod(files, c("644", "600"))
#' file_info(files)$permissions
#' \dontshow{setwd(.old_wd)}
file_chmod <- function(path, mode) {
  assert_no_missing(path)

  old <- path_expand(path)

  if (length(old) == 0) {
    return(invisible(path_tidy(path)))
  }

  mode <- as_fs_perms(mode, mode = .Call(fs_modes_, old, mode))
  assert(
    "`mode` must have length one or the same length as `path`",
    length(mode) == 1 || length(mode) >= length(old)
  )

  .Call(fs_chmod_, old, as.integer(mode))

  invisible(path_tidy(path))
}

#' Change owner or group of a file
#' @template fs
#' @param user_id The user id of the new owner, specified as a numeric ID or
#'   name. The R process must be privileged to change this.
#' @param group_id The group id of the new owner, specified as a numeric ID or
#'   name.
#' @export
file_chown <- function(path, user_id = NULL, group_id = NULL) {
  assert_no_missing(path)

  old <- path_expand(path)

  if (is.null(user_id)) {
    user_id <- -1
  }

  if (is.null(group_id)) {
    group_id <- -1
  }

  if (is.character(user_id)) {
    user_id <- .Call(fs_getpwnam_, user_id)
  }

  if (is.character(group_id)) {
    group_id <- .Call(fs_getgrnam_, group_id)
  }

  .Call(fs_chown_, old, as.integer(user_id), as.integer(group_id))

  invisible(path_tidy(path))
}

#' Open files or directories
#'
#' @template fs
#' @return The directories that were opened (invisibly).
#' @importFrom utils browseURL
#' @inheritParams utils::browseURL
#' @export
file_show <- function(path = ".", browser = getOption("browser")) {
  assert_no_missing(path)

  old <- path_expand(path)

  for (p in path) {
    browseURL(p, browser = browser)
  }

  invisible(path_tidy(path))
}


#' Move or rename files
#'
#' Compared to [file.rename] `file_move()` always fails if it is unable to move
#' a file, rather than signaling a Warning and returning an error code.
#' @template fs
#' @param new_path New file path. If `new_path` is existing directory, the file
#'   will be moved into that directory; otherwise it will be moved/renamed to
#'   the full path.
#'
#'   Should either be the same length as `path`, or a single directory.
#' @return The new path (invisibly).
#' @examples
#' \dontshow{.old_wd <- setwd(tempdir())}
#' file_create("foo")
#' file_move("foo", "bar")
#' file_exists(c("foo", "bar"))
#' file_delete("bar")
#' \dontshow{setwd(.old_wd)}
#' @export
file_move <- function(path, new_path) {
  assert_no_missing(path)
  assert_no_missing(new_path)

  old <- path_expand(path)
  new <- path_expand(new_path)

  is_directory <- is_dir(new)
  if (any(is_directory)) {
    # `is_dir()` also finds the directory if the system refuses to follow a link
    is_directory[is_directory] <- file_exists(new[is_directory])
  }

  if (length(new) == 1 && is_directory[[1]]) {
    new <- rep(new, length(path))
    is_directory <- rep(is_directory, length(path))
  }
  assert(
    "Length of `path` must equal length of `new_path`",
    length(old) == length(new)
  )

  if (any(is_directory)) {
    new[is_directory] <- path(new[is_directory], basename(old[is_directory]))
  }

  .Call(fs_move_, old, new)

  invisible(path_tidy(new))
}

#' Change file access and modification times
#'
#' Like the touch POSIX utility this will create the file if it does not
#' exist.
#'
#' @template fs
#'
#' @param access_time,modification_time The times to set, inputs will be
#'   coerced to [POSIXct] objects.
#' @param create If `FALSE`, files that do not exist are an error instead of
#'   being created. This is faster, because existing files are not opened, and
#'   also works for directories.
#' @examples
#' \dontshow{.old_wd <- setwd(tempdir())}
#' file_touch("foo", "2018-01-01")
#' file_info("foo")[c("access_time", "modification_time", "change_time", "birth_time")]
#' \dontshow{setwd(.old_wd)}
#' @export
file_touch <- function(
  path,
  access_time = Sys.time(),
  modification_time = access_time,
  create = TRUE
) {
  assert_no_missing(path)
  assert_flag(create)

  # Convert both before the next step, one can be the default of the other
  access_time <- as.POSIXct(access_time)
  modification_time <- as.POSIXct(modification_time)

  # The native code needs doubles, a `POSIXct` can also be an integer
  access_time <- as.double(access_time)
  modification_time <- as.double(modification_time)
  assert(
    "`access_time` and `modification_time` must not be empty",
    length(access_time) > 0,
    length(modification_time) > 0
  )

  path <- path_expand(path)

  if (create) {
    .Call(fs_create_, path, 420L)
  }
  .Call(fs_touch_, path, access_time, modification_time)

  invisible(path_tidy(path))
}
