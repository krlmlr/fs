describe("file_info", {
  with_dir_tree(
    list(
      "foo/bar" = "test",
      "NA" = ""
    ),
    {
      link_create(path_abs("foo"), "foo2")

      it("returns a correct tibble", {
        x <- file_info(c("foo", "foo/bar", "foo2", "NA"))
        expect_s3_class(x, c("tbl", "tbl_df", "data.frame"))
        expect_length(x, 18)
        expect_equal(nrow(x), 4)
        expect_equal(as.character(x$path), c("foo", "foo/bar", "foo2", "NA"))
        expect_equal(
          as.character(x$type),
          c("directory", "file", "symlink", "file")
        )
      })

      it("returns NA if a file does not exist", {
        x <- file_info("missing")
        expect_s3_class(x, c("tbl", "tbl_df", "data.frame"))
        expect_length(x, 18)
        expect_equal(nrow(x), 1)
        expect_equal(as.character(x$path), "missing")
        expect_equal(sum(is.na(x)), 17)
      })
      it("returns NA on NA input", {
        x <- file_info(NA_character_)
        expect_s3_class(x, c("tbl", "tbl_df", "data.frame"))
        expect_length(x, 18)
        expect_equal(nrow(x), 1)
        expect_equal(as.character(x$path), NA_character_)
        expect_equal(sum(is.na(x)), 18)
      })
      it("can be subset as a data.frame", {
        x <- file_info("foo/bar")
        class(x) <- "data.frame"
        for (col in seq_along(x)) {
          expect_true(length(x[[1, col]]) == 1)
        }
      })
      it("can be subset as a tibble", {
        x <- file_info("foo/bar")
        expect_s3_class(x, "tbl_df")
        for (col in seq_along(x)) {
          expect_true(length(x[[1, col]]) == 1)
        }
      })
    }
  )
})

describe("file_size", {
  with_dir_tree(
    list(
      "foo" = "test",
      "bar" = "test2"
    ),
    {
      it("returns the correct file size", {
        expect_equal(
          file_size("foo"),
          stats::setNames(file_info("foo")$size, "foo")
        )
        expect_equal(
          file_size("bar"),
          stats::setNames(file_info("bar")$size, "bar")
        )
      })
      it("returns an object of class fs_bytes, numeric (#239)", {
        expect_equal(class(file_size("foo")), c("fs_bytes", "numeric"))
        expect_equal(class(file_size("foo")[]), c("fs_bytes", "numeric"))
      })
    }
  )
})

# Windows permissions only really allow setting read only, so we will skip
# the more thorough tests
if (!is_windows()) {
  describe("file_chmod", {
    with_dir_tree(list("foo/bar" = "test"), {
      it("returns the input path and changes permissions with symbolic input", {
        expect_equal(file_chmod("foo/bar", "u=rw,go=r"), fs_path("foo/bar"))
        expect_equal(
          as.character(file_info("foo/bar")$permissions),
          as.character(fs_perms("644"))
        )
        expect_equal(file_chmod("foo/bar", "u+x"), fs_path("foo/bar"))
        expect_equal(
          as.character(file_info("foo/bar")$permissions),
          as.character(fs_perms("744"))
        )
        expect_equal(file_chmod("foo/bar", "g-r"), fs_path("foo/bar"))
        expect_equal(
          as.character(file_info("foo/bar")$permissions),
          as.character(fs_perms("704"))
        )
        expect_equal(file_chmod("foo/bar", "o-r"), fs_path("foo/bar"))
        expect_equal(
          as.character(file_info("foo/bar")$permissions),
          as.character(fs_perms("700"))
        )
      })

      it("returns the input path and changes permissions with octal input", {
        expect_equal(file_chmod("foo/bar", "644"), fs_path("foo/bar"))
        expect_equal(
          as.character(file_info("foo/bar")$permissions),
          as.character(fs_perms("644"))
        )
        expect_equal(file_chmod("foo/bar", "744"), fs_path("foo/bar"))
        expect_equal(
          as.character(file_info("foo/bar")$permissions),
          as.character(fs_perms("744"))
        )
        expect_equal(file_chmod("foo/bar", "704"), fs_path("foo/bar"))
        expect_equal(
          as.character(file_info("foo/bar")$permissions),
          as.character(fs_perms("704"))
        )
        expect_equal(file_chmod("foo/bar", "700"), fs_path("foo/bar"))
        expect_equal(
          as.character(file_info("foo/bar")$permissions),
          as.character(fs_perms("700"))
        )
      })

      it("returns the input path and changes permissions with display input", {
        expect_equal(file_chmod("foo/bar", "rw-r--r--"), fs_path("foo/bar"))
        expect_true(file_info("foo/bar")$permissions == "644")
        expect_equal(file_chmod("foo/bar", "rwxr--r--"), fs_path("foo/bar"))
        expect_equal(
          as.character(file_info("foo/bar")$permissions),
          as.character(fs_perms("744"))
        )
        expect_equal(file_chmod("foo/bar", "rwx---r--"), fs_path("foo/bar"))
        expect_equal(
          as.character(file_info("foo/bar")$permissions),
          as.character(fs_perms("704"))
        )
        expect_equal(file_chmod("foo/bar", "rwx------"), fs_path("foo/bar"))
        expect_equal(
          as.character(file_info("foo/bar")$permissions),
          as.character(fs_perms("700"))
        )
      })

      it("errors if given an invalid mode", {
        expect_snapshot(
          error = TRUE,
          file_chmod("foo", "g+S"),
          transform = transform_error
        )
      })
      it("errors on missing input", {
        expect_error(file_chmod(NA, "u+x"), class = "invalid_argument")
      })

      it("is vectorized over files and permissions", {
        file_create("foo/baz")
        files <- c("foo/bar", "foo/baz")
        expect_equal(file_chmod(files, "000"), fs_path(files))
        expect_true(all(file_info(files)$permissions == c("000", "000")))

        expect_equal(file_chmod(files, "644"), fs_path(files))
        expect_true(all(file_info(files)$permissions == c("644", "644")))

        expect_equal(file_chmod(files, c("u+x", "o+x")), fs_path(files))
        expect_true(all(file_info(files)$permissions == c("744", "645")))

        expect_error(
          file_chmod(files, c("u+x", "o+x", "g+x")),
          class = "invalid_argument"
        )
      })
    })
  })
}

describe("file_chown", {
  with_dir_tree(list("foo/bar" = "test"), {
    it("changes the ownership of a file, returns the input path", {
      skip("need elevated permissions to change uid")

      # Make everyone have write access, so we can delete this after changing ownership
      file_chmod("foo/bar", "a+w")

      # Change ownership to root
      expect_equal(file_chown("foo/bar", user_id = 0), "foo/bar")
      expect_true(file_info("foo/bar")$user == "root")
    })
    it("errors on missing input", {
      expect_error(file_chown(NA, user_id = 0), class = "invalid_argument")
    })
  })
})

describe("file_move", {
  it("renames files in the same directory", {
    with_dir_tree(list("foo" = "test"), {
      expect_true(file_exists("foo"))
      expect_equal(file_move("foo", "bar"), fs_path("bar"))
      expect_false(file_exists("foo"))
      expect_true(file_exists("bar"))
    })
  })

  it("renames files in different directories", {
    with_dir_tree(list("foo/bar" = "test", "foo2"), {
      expect_true(file_exists("foo/bar"))
      expect_true(file_exists("foo2"))
      expect_equal(file_move("foo/bar", "foo2"), fs_path("foo2/bar"))
      expect_false(file_exists("foo/bar"))
      expect_true(file_exists("foo2/bar"))

      expect_error(file_move("foo/bar", c("foo2", "foo3")), class = "fs_error")
    })
  })
  it("errors on missing input", {
    expect_error(file_move(NA, "foo2"), class = "invalid_argument")
    expect_error(file_move("foo", NA), class = "invalid_argument")
  })
})

describe("file_touch", {
  it("updates modification_time and access_time", {
    with_dir_tree("dir", {
      file_create("foo")
      now <- Sys.time()

      file_touch("foo", now)
      old <- file_info("foo")

      file_touch("foo", now + 10, now + 20)

      new <- file_info("foo")
      expect_true(old$modification_time < new$modification_time)
      expect_true(old$access_time < new$access_time)

      file_touch("foo", now - 10, now - 20)
      new2 <- file_info("foo")
      expect_true(old$modification_time > new2$modification_time)
      expect_true(old$access_time > new2$access_time)
    })
  })

  it("errors on missing input", {
    expect_error(file_touch(NA), class = "invalid_argument")
  })

  it("creates the file if it doesn't exist", {
    with_dir_tree("dir", {
      file_touch("foo")
      expect_true(file_exists("foo"))
    })
  })
})

test_that("file_size() warns about errors if `fail = FALSE`", {
  skip_on_os("windows")
  with_dir_tree(list("file" = "test"), {
    link_create("loop", "loop")
    path <- c("file", "loop/x", NA, "missing")
    expect_error(file_size(path), "'loop/x'", class = "ELOOP")
    expect_warning(x <- file_size(path, fail = FALSE), class = "ELOOP")
    expect_equal(as.numeric(x), c(5, NA, NA, NA))
    expect_named(x, path)
  })
})

test_that("file_chmod() applies each mode to its file", {
  skip_on_os("windows")
  with_dir_tree(list("a" = "", "b" = "", "c" = ""), {
    files <- c("a", "b", "c")
    file_chmod(files, c("644", "600", "400"))
    expect_equal(
      as.character(file_info(files)$permissions),
      c("rw-r--r--", "rw-------", "r--------")
    )
    file_chmod(files, "u+x")
    expect_equal(
      as.character(file_info(files)$permissions),
      c("rwxr--r--", "rwx------", "r-x------")
    )
  })
})

test_that("file_chmod() does nothing without files", {
  expect_identical(file_chmod(character(), "644"), fs_path(character()))
  expect_identical(file_chmod(character(), "u+x"), fs_path(character()))
  expect_invisible(file_chmod(character(), "644"))
})

test_that("file_chmod() recycles a single integer mode", {
  skip_on_os("windows")
  with_dir_tree(list("a" = "", "b" = "", "c" = ""), {
    files <- c("a", "b", "c")
    file_chmod(files, 384L)
    expect_equal(
      as.character(file_info(files)$permissions),
      rep("rw-------", 3)
    )
    expect_error(file_chmod(files, c(384L, 420L)), class = "invalid_argument")
    expect_error(file_chmod(files, NULL), class = "invalid_argument")
  })
})

test_that("file_chmod() starts from the permissions of a link's target", {
  skip_on_os("windows")
  with_dir_tree(list("d/a" = "", "e/f" = "", "b" = ""), {
    perms <- function(path) as.character(file_info(path)$permissions)
    file_chmod(c("d/a", "b", "e"), c("600", "640", "700"))
    link_create("a", "d/link")
    link_create("../d/link", "e/chain")
    link_create("e", "dir")

    file_chmod("d/link", "u+x")
    expect_equal(perms("d/a"), "rwx------")
    file_chmod("e/chain", "g+r")
    expect_equal(perms("d/a"), "rwxr-----")
    file_chmod("dir", "g+rX")
    expect_equal(perms("e"), "rwxr-x---")

    file_chmod(c("b", "e/chain", "dir"), c("o+r", "u-x", "g-x"))
    expect_equal(
      perms(c("b", "d/a", "e")),
      c("rw-r--r--", "rw-r-----", "rwxr-----")
    )
  })
})

test_that("file_chmod() fails for links that lead nowhere", {
  skip_on_os("windows")
  with_dir_tree(list("a" = ""), {
    file_chmod("a", "600")
    link_create("missing", "dangling")
    link_create("loop2", "loop1")
    link_create("loop1", "loop2")

    expect_error(
      file_chmod(c("a", "dangling"), "u+x"),
      "Failed to chmod 'dangling'",
      class = "ENOENT"
    )
    expect_equal(as.character(file_info("a")$permissions), "rwx------")
    expect_error(
      file_chmod("loop1", "u+x"),
      "Failed to chmod 'loop1'",
      class = "ELOOP"
    )
    expect_error(
      file_chmod("loop1", "700"),
      "Failed to chmod 'loop1'",
      class = "ELOOP"
    )
  })
})

test_that("file_chmod() blames the first file that fails", {
  skip_on_os("windows")
  skip_on_cran()
  if (Sys.info()[["effective_user"]] == "root") {
    skip("root user")
  }
  with_dir_tree(list("dir/file" = ""), {
    # `dir/file` is not accessible once the mode of `dir` has changed
    for (mode in c("644", "a=r,u+w")) {
      file_chmod("dir", "755")
      # EPERM on Linux, EROFS on macOS
      expect_error(
        file_chmod(c("dir", "/", "dir/file"), mode),
        "Failed to chmod '/'",
        class = "fs_error"
      )
    }
  })
})

test_that("file_chmod() changes nothing if a link's target is out of reach", {
  skip_on_os("windows")
  with_dir_tree(list("d/a" = ""), {
    file_chmod("d/a", "644")
    link_create("d/a", "link")
    file_chmod("d", "000")
    is_root <- file_access("d", "execute")
    err <- tryCatch(
      if (!is_root) file_chmod(c("d", "link"), c("700", "go-w")),
      error = identity
    )
    perms <- as.character(file_info("d")$permissions)
    # Otherwise the directory cannot be deleted
    file_chmod("d", "700")
    skip_if(is_root, "Permissions do not apply to root")

    expect_s3_class(err, "EACCES")
    expect_match(conditionMessage(err), "Failed to stat 'link'")
    expect_equal(perms, "---------")
    expect_equal(as.character(file_info("d/a")$permissions), "rw-r--r--")
  })
})

test_that("file_chmod() applies octal and integer modes in order", {
  skip_on_os("windows")
  with_dir_tree(list("d/a" = ""), {
    link_create("d/a", "link")
    for (mode in list(c("700", "600"), c(448L, 384L))) {
      Sys.chmod("d/a", "644")
      file_chmod("d", "000")
      # The target is only accessible once the mode of `d` has changed
      file_chmod(c("d", "link"), mode)
      expect_equal(
        as.character(file_info(c("d", "d/a"))$permissions),
        c("rwx------", "rw-------")
      )
    }
  })
})

test_that("file_chmod() finds link targets with a backslash in the name", {
  skip_on_os("windows")
  with_dir_tree(list("a/b" = ""), {
    file.create("a\\b")
    file.symlink("a\\b", "link")
    perms <- function() format(file.info("link")$mode)

    Sys.chmod("a/b", "777", use_umask = FALSE)
    Sys.chmod("a\\b", "600")
    file_chmod("link", "u+x")
    expect_equal(perms(), "700")

    file_delete("a/b")
    Sys.chmod("a\\b", "600")
    file_chmod("link", "u+x")
    expect_equal(perms(), "700")
  })
})

test_that("file_touch() checks and converts the times", {
  with_dir_tree(list("file" = "test"), {
    time <- as.POSIXct("2018-01-01", tz = "UTC")
    file_touch("file", time)
    empty <- as.POSIXct(character())
    expect_error(file_touch("file", character()), class = "invalid_argument")
    expect_error(file_touch("file", empty), class = "invalid_argument")
    expect_error(file_touch("file", time, empty), class = "invalid_argument")
    expect_error(file_touch("new", empty), class = "invalid_argument")
    expect_false(file_exists("new"))
    expect_equal(as.numeric(file.mtime("file")), as.numeric(time))

    file_touch("file", .POSIXct(1L), .POSIXct(2L))
    expect_equal(as.numeric(file_info("file")$access_time), 1)
    expect_equal(as.numeric(file.mtime("file")), 2)

    file_touch("file", c(time, time + 10))
    expect_equal(as.numeric(file.mtime("file")), as.numeric(time))
  })
})

test_that("file_info() can return the ids of owners", {
  with_dir_tree(list("a" = "", "b" = ""), {
    if (!is_windows()) {
      # Links to files need special rights there
      link_create("a", "link")
    }
    path <- c("a", "missing", "b", "link")
    for (follow in c(FALSE, TRUE)) {
      x <- file_info(path, follow = follow, owner_names = FALSE)
      y <- file_info(path, follow = follow)
      if (is_windows()) {
        ids <- list(rep(NA_character_, 4), rep(NA_character_, 4))
      } else {
        # `file.info()` follows links, but all files have the same owner here
        info <- file.info(path)
        ids <- list(as.character(info$uid), as.character(info$gid))
      }
      expect_identical(list(x$user, x$group), ids)
      others <- setdiff(names(y), c("user", "group"))
      expect_identical(x[others], y[others])
    }
    expect_identical(
      dir_info(owner_names = FALSE),
      file_info(dir_ls(), owner_names = FALSE)
    )
  })
  expect_error(
    file_info(".", owner_names = NA),
    "`owner_names`",
    class = "invalid_argument"
  )
  expect_error(
    dir_info("missing", owner_names = NA),
    "`owner_names`",
    class = "invalid_argument"
  )
})

test_that("file_touch() only creates files if `create = TRUE`", {
  with_dir_tree(list("file" = "test"), {
    time <- as.POSIXct("2018-01-01", tz = "UTC")
    expect_identical(
      file_touch("file", time, create = FALSE),
      file_touch("file", time)
    )
    file_touch("file", time + 10, create = FALSE)
    expect_equal(as.numeric(file.mtime("file")), as.numeric(time + 10))
    expect_equal(readLines("file", warn = FALSE), "test")

    dir_create("dir")
    file_touch("dir", time, create = FALSE)
    expect_equal(
      as.numeric(file_info("dir")$modification_time),
      as.numeric(time)
    )

    expect_error(file_touch("missing", create = FALSE), class = "ENOENT")
    expect_false(file_exists("missing"))
    expect_error(file_touch("file", create = NA), class = "invalid_argument")
  })
})

test_that("file_touch(create = FALSE) works for read-only files", {
  skip_on_os("windows")
  with_dir_tree(list("file" = "test"), {
    time <- as.POSIXct("2018-01-01", tz = "UTC")
    file_chmod("file", "400")
    file_touch("file", time, create = FALSE)
    expect_equal(as.numeric(file.mtime("file")), as.numeric(time))
  })
})

test_that("file_info() resolves chains of links", {
  skip_on_os("windows")
  with_dir_tree(list("dir/file" = "test", "plain" = "x"), {
    link_create("file", "dir/one")
    link_create("one", "dir/two")
    link_create("dir/two", "three")
    link_create(path_abs("three"), "four")
    link_create("missing", "dir/dangling")
    link_create("dir/dangling", "to_dangling")

    x <- file_info(
      c("four", "plain", "dir/one", NA, "to_dangling", "three", "nope"),
      follow = TRUE
    )
    expect_equal(
      as.character(x$type),
      c("file", "file", "file", NA, NA, "file", NA)
    )
    file <- file_info("dir/file")
    expect_equal(x$inode[c(1, 3, 6)], rep(file$inode, 3))
    expect_equal(x$size[c(1, 3, 6)], rep(file$size, 3))
    expect_s3_class(x$path, "fs_path")
    expect_equal(
      as.character(x$path[-1]),
      c("plain", "dir/file", NA, "./dir/missing", "./dir/file", "nope")
    )
  })
})

test_that("file_info() keeps the types of the columns when it follows links", {
  skip_on_os("windows")
  with_dir_tree(list("file" = "test", "plain" = "x"), {
    link_create("file", "one")
    link_create("one", "two")
    for (use_tibble in c(TRUE, FALSE)) {
      withr::local_options(fs.use_tibble = use_tibble)
      x <- file_info(c("two", "plain", "one"), follow = TRUE)
      y <- file_info(c("file", "plain", "file"))
      expect_identical(x[-1], y[-1])
      expect_identical(class(x$path), class(y$path))
    }
  })
})

test_that("file_info() resolves links below and at the home directory", {
  skip_on_os("windows")
  with_dir_tree(list("real/file" = "test", "real/sub/x" = "y"), {
    link_create("real", "home")
    link_create("../file", "real/sub/one")
    link_create("sub/one", "real/two")
    home <- path_abs("home")
    withr::local_envvar(HOME = tempdir(), R_FS_HOME = home)

    x <- file_info(c("~/two", "~"), follow = TRUE)
    expect_equal(as.character(x$type), c("file", "directory"))
    expect_equal(x$path[[1]], path(home, "sub/../file"))
    expect_true(is_file("~/two"))
    expect_true(is_dir("~"))
  })
})

test_that("a leading `~` in the target of a link is part of the name", {
  skip_on_os("windows")
  with_dir_tree(list("dir/~name" = "test"), {
    file.symlink("~name", "dir/link")
    x <- file_info("dir/link", follow = TRUE)
    expect_equal(as.character(x$path), "dir/~name")
    expect_equal(as.character(x$type), "file")
  })
})

test_that("file_info() signals loops of links", {
  skip_on_os("windows")
  with_dir_tree(list("file" = "test"), {
    link_create("b", "a")
    link_create("a", "b")
    link_create("self", "self")
    link_create("file", "link")

    expect_error(file_info("a", follow = TRUE), class = "ELOOP")
    expect_error(file_info("self", follow = TRUE), "'self'", class = "ELOOP")

    paths <- c("a", "link", "self", "file")
    warnings <- list()
    x <- withCallingHandlers(
      file_info(paths, fail = FALSE, follow = TRUE),
      warning = function(w) {
        warnings[[length(warnings) + 1]] <<- class(w)[[1]]
        invokeRestart("muffleWarning")
      }
    )
    expect_equal(warnings, list("ELOOP", "ELOOP"))
    expect_equal(as.character(x$type), c(NA, "file", NA, "file"))
    expect_equal(as.character(x$path), c("a", "./file", "self", "file"))
    expect_true(all(is.na(x[c(1, 3), -1])))

    # The links themselves are fine
    expect_equal(as.character(file_info("a")$type), "symlink")
  })
})

test_that("file_info() gives up on links that only look like a loop", {
  skip_on_os("windows")
  with_dir_tree(list("dir/file" = "test"), {
    # For the system this is a missing file with backslashes in the name
    file.symlink("..\\dir\\a", "dir/a")
    path <- c("dir/file", "dir/a")
    expect_error(file_info(path, follow = TRUE), "'dir/a'", class = "ELOOP")
    expect_warning(
      x <- file_info(path, fail = FALSE, follow = TRUE),
      "'dir/a'",
      class = "ELOOP"
    )
    expect_equal(as.character(x$path), path)
    expect_equal(as.character(x$type), c("file", NA))
    expect_false(is_file("dir/a"))
  })
})

test_that("file_move() names each file in a directory after its source", {
  with_dir_tree(list("a" = "a", "b" = "b", "d/a" = "old"), {
    expect_equal(
      file_move(c("a", "b"), c("n1", "d")),
      fs_path(c("n1", "d/b"))
    )
    expect_equal(readLines("n1"), "a")
    expect_equal(readLines("d/b"), "b")
    expect_equal(readLines("d/a"), "old")
  })
  with_dir_tree(list("a" = "a", "b" = "b", "d"), {
    expect_equal(
      file_move(c("a", "b"), c("d", "n2")),
      fs_path(c("d/a", "n2"))
    )
    expect_equal(readLines("d/a"), "a")
    expect_equal(readLines("n2"), "b")
  })
  with_dir_tree(list("a" = "a", "b" = "b", "c" = "c", "d1", "d2"), {
    expect_equal(
      file_move(c("a", "b", "c"), c("d1", "n", "d2")),
      fs_path(c("d1/a", "n", "d2/c"))
    )
    expect_equal(readLines("d1/a"), "a")
    expect_equal(readLines("n"), "b")
    expect_equal(readLines("d2/c"), "c")
  })
})

test_that("file_move() moves several files into one directory", {
  with_dir_tree(list("a" = "a", "b" = "b", "d"), {
    expect_equal(file_move(c("a", "b"), "d"), fs_path(c("d/a", "d/b")))
    expect_equal(file_exists(c("a", "b")), c(a = FALSE, b = FALSE))
    expect_equal(readLines("d/a"), "a")
    expect_equal(readLines("d/b"), "b")
  })
})

test_that("file_move() moves no files into a directory", {
  with_dir_tree("d", {
    expect_equal(file_move(character(), "d"), fs_path(character()))
  })
})

test_that("file_chmod() can be interrupted", {
  # pskill() ends the process on Windows
  skip_on_os("windows")
  with_dir_tree(list("file1" = ""), {
    files <- file_create(paste0("file", 1:2000))
    # The mode given to file_create() is subject to the umask
    file_chmod(files, "644")
    mode <- strtoi("600", 8L)

    interrupted <- tryCatch(
      {
        tools::pskill(Sys.getpid(), tools::SIGINT)
        .Call(fs_chmod_, files, mode)
        # R notices the interrupt here if the C++ code did not
        Sys.sleep(1)
        FALSE
      },
      interrupt = function(e) TRUE
    )

    expect_true(interrupted)
    # The call stopped before it got to the last file
    expect_true(file_info(files[[2000]])$permissions == "644")
  })
})

test_that("file_info() returns what tibble::as_tibble() makes of it", {
  skip_if_not_installed("tibble")
  with_dir_tree(list("file" = "test"), {
    for (path in list("file", c("file", "missing", "."), character())) {
      df <- withr::with_options(
        list(fs.use_tibble = FALSE),
        file_info(path)
      )
      expect_identical(class(df), "data.frame")
      actual <- file_info(path)
      expected <- tibble::as_tibble(df)
      expect_identical(actual, expected)
    }
  })
})

test_that("file_info() repeats the names of owners", {
  skip_on_os("windows")
  with_dir_tree(list("a" = "", "b" = ""), {
    x <- file_info(c("a", "missing", "b", "a"))
    info <- file.info(c("a", "missing", "b", "a"))
    skip_if(is.na(info$uname[[1]]) || is.na(info$grname[[1]]))
    expect_equal(x$user, info$uname)
    expect_equal(x$group, info$grname)
  })
})

test_that("file_info() returns columns in their final form", {
  withr::local_options(fs.use_tibble = FALSE)
  with_dir_tree(list("file" = "test"), {
    time <- as.POSIXct("2018-01-01", tz = "UTC")
    file_touch("file", time, time + 10)

    for (path in list("file", c("file", "missing", NA, "."), character())) {
      x <- file_info(path)
      expect_identical(class(x), "data.frame")
      expect_identical(attr(x, "row.names"), seq_along(path))
      expect_identical(x$path, fs_path(path))
      expect_identical(
        attributes(x$size),
        list(class = c("fs_bytes", "numeric"))
      )
      expect_identical(
        attributes(x$permissions),
        list(class = c("fs_perms", "integer"))
      )
      for (column in grep("_time$", names(x), value = TRUE)) {
        expect_identical(
          attributes(x[[column]]),
          list(class = c("POSIXct", "POSIXt"))
        )
      }
    }

    x <- file_info(c("file", "missing"))
    expect_equal(as.numeric(x$size), c(file.size("file"), NA))
    expect_equal(as.numeric(x$access_time), c(as.numeric(time), NA))
    expect_equal(as.numeric(x$modification_time), c(as.numeric(time) + 10, NA))
  })
})

test_that("the types in `file_info()` match `file_types`", {
  with_dir_tree(list("file" = "test"), {
    type <- file_info(c("file", ".", "missing"))$type
    expect_s3_class(type, "factor", exact = TRUE)
    expect_identical(levels(type), names(file_types))
    expect_equal(
      unname(file_types[as.integer(type)]),
      unname(file_types[c("file", "directory", NA)])
    )
  })

  skip_on_os("windows")
  with_dir_tree(list("file" = "test"), {
    link_create("file", "link")
    system2("mkfifo", "fifo")
    path <- c("link", "fifo", "/dev/null")
    expect_equal(
      as.character(file_info(path)$type),
      c("symlink", "FIFO", "character_device")
    )
  })
})

test_that("fs_stat_() checks that its inputs have the same length", {
  expect_error(.Call(fs_stat_, c("a", "b"), "a", TRUE, TRUE), "same length")
  expect_error(.Call(fs_stat_, "a", c("a", "b"), TRUE, TRUE), "same length")
})

test_that("file_info() returns each time in its column", {
  with_dir_tree(list("file" = "test"), {
    # The time of creation must differ from the time of the last change
    Sys.sleep(0.1)
    time <- as.POSIXct("2018-01-01", tz = "UTC")
    file_touch("file", time, time + 10)

    x <- file_info("file")
    info <- file.info("file")
    # `expect_equal()` would tolerate a difference of several seconds
    expect_same_time <- function(x, y) {
      expect_lt(abs(as.numeric(x) - as.numeric(y)), 0.01)
    }
    expect_same_time(x$access_time, info$atime)
    expect_same_time(x$modification_time, info$mtime)

    # On Windows, `ctime` is the time of creation
    skip_on_os("windows")
    expect_same_time(x$change_time, info$ctime)

    # On macOS, the time of creation moves back with the modification time
    skip_on_os("mac")
    # Not all systems know it, then it is zero or the time of the last change
    birth <- as.numeric(x$birth_time)
    skip_if(birth == 0 || birth == as.numeric(x$change_time))
    expect_lt(birth, as.numeric(x$change_time))
    expect_gt(birth, as.numeric(x$modification_time))
  })
})

test_that("file_info() returns each number in its column", {
  skip_if_not(Sys.info()[["sysname"]] == "Linux", "needs `stat -c`")
  with_dir_tree(list("file" = "test"), {
    file.link("file", "other")
    path <- c("file", "/dev/null")
    out <- suppressWarnings(
      system2("stat", c("-c", "%d,%h,%i,%o,%b", path), stdout = TRUE)
    )
    skip_if_not(length(out) == 2)
    expected <- utils::read.csv(text = out, header = FALSE)

    x <- file_info(path)
    expect_equal(x$device_id, expected[[1]], tolerance = 0)
    expect_equal(x$hard_links, expected[[2]], tolerance = 0)
    expect_equal(x$inode, expected[[3]], tolerance = 0)
    expect_equal(x$block_size, expected[[4]], tolerance = 0)
    expect_equal(x$blocks, expected[[5]], tolerance = 0)
    # The device numbers of `/dev/null` are 1 and 3
    # Before version 1.41.0, libuv returns only the first one on Linux
    expect_equal(x$special_device_id[[1]], 0)
    expect_true(x$special_device_id[[2]] %in% c(1, 259))
  })
})

test_that("file_move() keeps out of directories behind refused links", {
  skip_on_os("windows")
  skip_if_not_installed("testthat", "3.1.7")
  with_dir_tree(list("a" = "a", "d"), {
    link_create("d", "l")
    # Some systems refuse to follow links of other users in shared directories
    local_mocked_bindings(
      file_exists = function(path) rep(FALSE, length(path))
    )
    expect_equal(file_move("a", "l"), fs_path("l"))
    expect_false(is_link("l"))
    expect_equal(readLines("l"), "a")
  })
})
