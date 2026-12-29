test_that("file_create works with new and existing files", {
  x1 <- file_create(tempfile())

  expect_true(file_exists(x1))
  expect_error(file_create(x1), NA)
  expect_error(file_create(NA), class = "invalid_argument")

  unlink(x1)
})

test_that("dir_create works with new and existing files", {
  x1 <- dir_create(tempfile())

  expect_true(file_exists(x1))
  expect_error(dir_create(x1), NA)
  expect_error(dir_create(NA), class = "invalid_argument")

  unlink(x1, recursive = TRUE)
})

test_that("file_create works with multiple path arguments", {
  mkdirp(tmp <- tempfile())
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  x1 <- file_create(tmp, "foo")

  expect_equal(x1, path(tmp, "foo"))
  expect_true(file_exists(x1))
})

test_that("dir_create works with multiple path arguments", {
  x1 <- dir_create(tempdir(), "foo", "bar")
  x2 <- dir_create(tempdir(), "foo", "baz", recurse = FALSE)

  expect_equal(x1, path(tempdir(), "foo", "bar"))
  expect_equal(x2, path(tempdir(), "foo", "baz"))
  expect_true(dir_exists(x1))
  expect_true(dir_exists(x2))

  unlink(x1)
  unlink(x2)
})

test_that("dir_create sets the mode properly", {
  skip_on_cran()
  skip_on_os("windows")
  x1 <- dir_create(tempfile(), mode = "775")

  expect_true(file_exists(x1))
  expect_equal(as.character(file_info(x1)$permissions), "rwxrwxr-x")

  unlink(x1, recursive = TRUE)
})

test_that("dir_create sets the mode of all new directories for any umask", {
  skip_on_cran()
  skip_on_os("windows")
  old <- Sys.umask()
  on.exit(Sys.umask(old), add = TRUE)

  modes <- c("700" = "rwx------", "755" = "rwxr-xr-x", "777" = "rwxrwxrwx")
  for (umask in c("000", "022", "077")) {
    Sys.umask(umask)
    for (mode in names(modes)) {
      tmp <- tempfile()
      x <- dir_create(tmp, "a", mode = mode)

      perms <- file_info(c(tmp, x))$permissions
      expect_equal(as.character(perms), rep(modes[[mode]], 2))

      unlink(tmp, recursive = TRUE)
    }
  }
})

test_that("dir_create works with absolute paths and recurse = FALSE (#204)", {
  x1 <- dir_create(path_abs(tempfile()), recurse = FALSE)

  expect_true(file_exists(x1))

  unlink(x1, recursive = TRUE)
})

test_that("dir_create fails silently if the directory or link exists and fails if a file exists", {
  with_dir_tree(c("foo/bar" = ""), {
    expect_error_free(dir_create("foo"))
    expect_error(dir_create("foo/bar"), class = "EEXIST")
  })
})

test_that("dir_create fails with EACCES if it cannot create the directory", {
  skip_on_os("windows")
  skip_on_cran()
  if (Sys.info()[["effective_user"]] == "root") skip("root user")

  with_dir_tree("foo", {
    # Set current directly as read-only
    file_chmod(".", "u-w")
    expect_error(dir_create("bar"), class = "EACCES")
  })
})

test_that("link_create does not modify existing links", {
  # Windows does not currently support file based symlinks
  skip_on_os("windows")

  x <- dir_create(tempfile())

  dir_create(path(x, "dir1"))
  dir_create(path(x, "dir2"))

  link_create(path(x, "dir1"), path(x, "link"))
  expect_error(
    link_create(path(x, "dir2"), path(x, "link")),
    "file already exists",
    class = "EEXIST"
  )
  expect_equal(link_path(path(x, "link")), path(x, "dir1"))

  expect_error(link_create(NA), class = "invalid_argument")
  expect_error(link_create(path(x, "dir2"), NA), class = "invalid_argument")
})

test_that("dir_create() creates all parents with the same mode", {
  skip_on_os("windows")
  with_dir_tree("dir", {
    file_chmod("dir", "755")
    expect_identical(
      dir_create(c("dir/a//b/", "c/d"), mode = "700"),
      fs_path(c("dir/a/b", "c/d"))
    )
    expect_equal(
      as.character(
        file_info(c("dir", "dir/a", "dir/a/b", "c", "c/d"))$permissions
      ),
      c("rwxr-xr-x", rep("rwx------", 4))
    )
    # Existing directories keep their mode
    dir_create(c("dir", "c/d"), mode = "777")
    expect_equal(
      as.character(file_info(c("dir", "c/d"))$permissions),
      c("rwxr-xr-x", "rwx------")
    )
  })
})

test_that("dir_create() creates directories that `..` steps over", {
  with_dir_tree("dir", {
    dir_create("a/../b")
    expect_equal(unname(dir_exists(c("a", "b"))), c(TRUE, TRUE))
  })
})

test_that("dir_create() works through links", {
  skip_on_os("windows")
  with_dir_tree("dir", {
    link_create("dir", "link")
    dir_create("link")
    dir_create("link/a/b")
    expect_true(dir_exists("dir/a/b"))
  })
})

test_that("dir_create() reports the component that fails", {
  skip_on_os("windows")
  with_dir_tree(list("dir/file" = "", "dir"), {
    expect_error(
      dir_create("dir/file/a/b"),
      "Failed to make directory 'dir/file'",
      class = "EEXIST"
    )
    link_create("missing", "dangling")
    expect_error(
      dir_create("dangling/a/b"),
      "Failed to make directory 'dangling/a'",
      class = "ENOENT"
    )
  })
})

test_that("dir_create() fails for an empty path", {
  skip_on_os("windows")
  expect_error(dir_create(""), class = "ENOENT")
})

test_that("dir_create() works for names that are not valid UTF-8", {
  skip_on_os("windows")
  with_dir_tree("dir", {
    # Some file systems refuse such names, e.g. on macOS
    skip_if_not(suppressWarnings(dir.create("probe\xff")))
    # enc2utf8() in old R turns the byte into "<ff>" without this mark
    name <- "dir/bad\xff/k"
    Encoding(name) <- "UTF-8"
    expect_warning(dir_create(name), NA)
    created <- list.files("dir", recursive = TRUE, include.dirs = TRUE)
    expect_identical(
      lapply(created, charToRaw),
      list(charToRaw("bad\xff"), charToRaw("bad\xff/k"))
    )
    expect_false(dir.exists("NA"))
  })
})

test_that("the default modes are the ones that `as_fs_perms()` parses", {
  file_mode <- formals(file_create)$mode
  dir_mode <- formals(dir_create)$mode
  old <- Sys.umask()
  withr::defer(Sys.umask(old))

  for (fs_is_windows in c("FALSE", "TRUE")) {
    withr::local_envvar(FS_IS_WINDOWS = fs_is_windows)
    for (umask in c("000", "022", "077", "777")) {
      Sys.umask(umask)
      expect_identical(default_modes$file, as.integer(as_fs_perms(file_mode)))
      expect_identical(default_modes$dir, as.integer(as_fs_perms(dir_mode)))
    }
  }
})

test_that("the default mode is the same if it is passed or spelled differently", {
  skip_on_os("windows")
  old <- Sys.umask("000")
  withr::defer(Sys.umask(old))
  with_dir_tree("dir", {
    file_create("a")
    file_create("b", mode = "u=rw,go=r")
    file_create("c", mode = "644")
    expect_equal(
      as.character(file_info(c("a", "b", "c"))$permissions),
      rep("rw-r--r--", 3)
    )
    dir_create("d")
    dir_create("e", mode = "u=rwx,go=rx", recurse = FALSE)
    dir_create("f", mode = "755")
    expect_equal(
      as.character(file_info(c("d", "e", "f"))$permissions),
      rep("rwxr-xr-x", 3)
    )
  })
})

test_that("paths without `...` are the same as with `path()`", {
  # Tidying once more can change some of these
  x <- c("~\\a", "~//b/", "a//\\b", "a//\\//\\b", "c:", "", "\u00e4/", NA)
  latin1 <- iconv("\u00e4/b", "UTF-8", "latin1")
  paths <- list(x, c(n = "a/"), factor(c("b", "a")), fs_path("a"), latin1, 1L)
  for (path in c(paths, list(NULL, character()))) {
    expect_identical(expand_components(path), path_expand(path(path)))
  }
  expect_identical(expand_components("a", ext = "b"), fs_path("a.b"))
  expect_error(file_create(strrep("a", 1e5)), "must be less than PATH_MAX")
})

test_that("file_create() and dir_create() return tidy paths", {
  skip_on_os("windows")
  with_dir_tree("a", {
    # The first two passes of tidying leave a backslash
    expect_identical(file_create("a//\\//\\b"), fs_path("a/b"))
    expect_identical(dir_create("a//\\//\\c"), fs_path("a/c"))
  })
})

test_that("names in `...` do not change the order of the components", {
  with_dir_tree("dir", {
    expect_equal(dir_create(path = "a", pa = "b"), fs_path("a/b"))
    expect_equal(dir_create(path = "c", p = "d", pa = "e"), fs_path("c/d/e"))
    expect_equal(file_create(path = "a", p = "f"), fs_path("a/f"))
    expect_true(all(file_exists(c("a/b", "c/d/e", "a/f"))))
  })
})
