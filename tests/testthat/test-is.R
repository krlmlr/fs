with_dir_tree(list("foo/bar" = "test"), {
  skip_on_os("windows")
  link_create(path_abs("foo/bar"), "foo2")
  link_create("foo/bar", "relbar")
  link_create("foo", "relfoo")

  describe("is_file", {
    it("returns true for files, false for non-files, NA if no object exists", {
      expect_true(is_file("foo/bar"))
      expect_false(is_file("foo"))
      expect_false(is_file("foo2", follow = FALSE))
      expect_true(is_file("foo2", follow = TRUE))
      expect_equal(is_file("baz"), c(baz = FALSE))
      .old_wd <- setwd("foo")
      expect_false(is_file("../relbar", follow = FALSE))
      expect_true(is_file("../relbar", follow = TRUE))
      setwd(.old_wd)
    })
  })

  describe("is_dir", {
    it("returns true for dirs, false for non-dirs, NA if no object exists", {
      expect_true(is_dir("foo"))
      expect_false(is_dir("foo/bar"))
      expect_false(is_dir("foo2", follow = FALSE))
      expect_false(is_dir("foo2", follow = TRUE))
      expect_equal(is_dir("baz"), c(baz = FALSE))
      .old_wd <- setwd("foo")
      expect_false(is_dir("../relfoo", follow = FALSE))
      expect_true(is_dir("../relfoo", follow = TRUE))
      setwd(.old_wd)
    })
  })

  describe("is_link", {
    it("returns true for links, false for non-links, NA if no object exists", {
      expect_true(is_link("foo2"))
      expect_false(is_link("foo"))
      expect_false(is_link("foo/bar"))
      expect_equal(is_link("baz"), c(baz = FALSE))
    })
  })

  describe("is_file_empty", {
    it("returns true for empty files and false for others", {
      file_create("blah")
      expect_true(is_file_empty("blah"))
      expect_false(is_file_empty("foo/bar"))
      expect_false(is_file_empty("baz"))
    })
  })
})

with_dir_tree(list("foo/bar" = "test"), {
  describe("is_absolute_path", {
    it("detects windows absolute paths", {
      expect_true(is_absolute_path("c:\\"))
      expect_true(is_absolute_path("c:/"))
      expect_true(is_absolute_path("P:/"))
      expect_true(is_absolute_path("P:\\"))
      expect_true(is_absolute_path("\\\\server\\mountpoint\\"))
      expect_true(is_absolute_path("\\foo"))
      expect_true(is_absolute_path("\\foo\\bar"))
    })
    it("detects posix absolute paths", {
      expect_false(is_absolute_path(""))
      expect_false(is_absolute_path("foo/bar"))
      expect_false(is_absolute_path("./foo/bar"))
      expect_false(is_absolute_path("../foo/bar"))

      expect_true(is_absolute_path("/"))
      expect_true(is_absolute_path("/foo"))
      expect_true(is_absolute_path("/foo/bar"))
      expect_true(is_absolute_path("~/foo/bar"))
    })
  })
})

test_that("links to links are followed to the end", {
  skip_on_os("windows")
  with_dir_tree(list("dir/file" = "test"), {
    file_create("empty")
    link_create("dir", "d1")
    link_create("d1", "d2")
    link_create("dir/file", "f1")
    link_create("f1", "f2")
    link_create("empty", "e1")
    link_create("e1", "e2")
    paths <- c("d2", "f2", "e2", "missing", NA)
    res <- function(...) stats::setNames(c(...), paths)

    expect_identical(is_dir(paths), res(TRUE, FALSE, FALSE, FALSE, FALSE))
    expect_identical(dir_exists(paths), is_dir(paths))
    expect_identical(is_file(paths), res(FALSE, TRUE, TRUE, FALSE, FALSE))
    expect_identical(unname(is_file_empty(c("f2", "e2"))), c(FALSE, TRUE))
  })
})

test_that("a loop of links does not lead to any file", {
  skip_on_os("windows")
  with_dir_tree(list("file" = "test"), {
    link_create("b", "a")
    link_create("a", "b")
    link_create("a", "to_loop")
    paths <- c("a", "to_loop", "a/x", "file")

    expect_identical(is_file(paths), stats::setNames(paths == "file", paths))
    for (fun in list(is_dir, is_file_empty, dir_exists)) {
      expect_identical(fun(paths), stats::setNames(rep(FALSE, 4), paths))
    }

    expect_true(is_link("a"))
    expect_error(is_file("a/x", follow = FALSE), class = "ELOOP")
  })
})

test_that("a loop of links does not hide other errors", {
  skip_on_os("windows")
  with_dir_tree(list("file" = "test"), {
    link_create("loop", "loop")
    long <- strrep("a", 1000)
    for (fun in list(is_file, is_dir, is_file_empty, dir_exists)) {
      expect_error(fun(c("loop", long)), class = "ENAMETOOLONG")
      expect_identical(
        fun(c("loop", "missing")),
        c(loop = FALSE, missing = FALSE)
      )
    }
  })
})

test_that("is_absolute_path() works for missing and invalid paths", {
  expect_identical(
    is_absolute_path(c("~a", "/", "\\\\srv", "c:", "a", "", NA, "1:")),
    c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  )

  skip_if_not_utf8()
  expect_silent(expect_true(is_absolute_path("/\xff")))
})

test_that("links to follow are told from links that are the result", {
  skip_on_os("windows")
  with_dir_tree(list("dir/file" = "test"), {
    link_create("dir", "to_dir")
    link_create("dir/file", "to_file")
    link_create("missing", "dangling")
    link_create("loop", "loop")
    paths <- c("dir", "dir/file", "to_dir", "to_file", "dangling", "loop", NA)
    res <- function(...) stats::setNames(paths %in% c(...), paths)

    expect_identical(is_dir(paths), res("dir", "to_dir"))
    expect_identical(dir_exists(paths), res("dir", "to_dir"))
    expect_identical(is_dir(paths, follow = FALSE), res("dir"))
    expect_identical(is_file(paths), res("dir/file", "to_file"))
    expect_identical(is_file(paths, follow = FALSE), res("dir/file"))
    links <- res("to_dir", "to_file", "dangling", "loop")
    expect_identical(is_link(paths), links)
    expect_identical(link_exists(paths), links)
  })
})

test_that("errors other than missing files are signaled", {
  skip_on_os("windows")
  long <- strrep("a", 1000)
  for (fun in list(is_file, is_dir, is_link, dir_exists, link_exists)) {
    expect_error(fun(c(".", long)), "Failed to stat", class = "ENAMETOOLONG")
  }
})

test_that("`follow` must be a flag", {
  for (fun in list(is_file, is_dir)) {
    expect_error(fun(".", follow = NULL))
    expect_error(fun(".", follow = "TRUE"))
    expect_error(fun(".", follow = factor("a")))
    expect_error(fun(character(), follow = NULL))
    # This only matters for links
    expect_identical(fun(".", follow = NA), fun("."))
  }
})

test_that("the system decides where links lead", {
  skip_on_os("windows")
  with_dir_tree(list("dir/file" = "test"), {
    # fs functions would change these names and targets
    dir.create("back\\dir")
    file.create("back\\file")
    file.symlink("back\\dir", "to_dir")
    file.symlink("back\\file", "to_file")
    file.symlink("dir/file/", "slash")

    expect_identical(is_dir("to_dir"), c(to_dir = TRUE))
    expect_identical(dir_exists("to_dir"), c(to_dir = TRUE))
    expect_identical(is_file("to_file"), c(to_file = TRUE))
    # Only a directory can have a trailing slash
    expect_identical(is_file("slash"), c(slash = FALSE))
  })
})

test_that("is_file_empty() returns the paths of followed links", {
  skip_on_os("windows")
  with_dir_tree(list("dir/file" = "test"), {
    file_create("empty")
    link_create("empty", "e1")
    link_create("e1", "e2")
    link_create("dir/file", "f1")
    link_create("missing", "dangling")
    link_create("loop", "loop")

    expect_identical(
      is_file_empty(c("e2", "empty", "f1", "dangling", "loop", "dir//file")),
      c(
        "./empty" = TRUE,
        empty = TRUE,
        "./dir/file" = FALSE,
        "./missing" = FALSE,
        loop = FALSE,
        "dir/file" = FALSE
      )
    )
    # The size of a link is the length of its target
    expect_identical(is_file_empty("e2", follow = FALSE), c(e2 = FALSE))
    expect_error(is_file_empty("loop/x", follow = FALSE), class = "ELOOP")
  })
})

test_that("is_file_empty() supports missing paths and checks `follow`", {
  with_dir_tree(list("file" = "test"), {
    file_create("empty")
    paths <- c("empty", "missing", NA, "file")

    expect_identical(
      is_file_empty(paths),
      stats::setNames(c(TRUE, FALSE, FALSE, FALSE), paths)
    )
    expect_length(is_file_empty(character()), 0)
    expect_error(is_file_empty("empty", follow = NULL))
    expect_error(is_file_empty(character(), follow = NULL))
    # This only matters for links
    expect_identical(is_file_empty("empty", follow = NA), c(empty = TRUE))
  })
})

test_that("is_file(), is_dir() and is_link() return plain names", {
  with_dir_tree(list("foo/bar" = "test"), {
    x <- structure(
      c(a = "foo/bar", b = "foo"),
      class = c("fs_path", "character")
    )

    expect_identical(is_file(x), c("foo/bar" = TRUE, foo = FALSE))
    expect_identical(is_dir(x), c("foo/bar" = FALSE, foo = TRUE))
    expect_identical(is_link(x), c("foo/bar" = FALSE, foo = FALSE))
    expect_null(attributes(names(is_file(x))))
  })
})
