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

test_that("chains, loops and dangling links are followed to the end", {
  skip_on_os("windows")
  with_dir_tree(list("dir/file" = "test"), {
    file_create("empty")
    link_create("dir", "d1")
    link_create("d1", "d2")
    link_create("dir/file", "f1")
    link_create("f1", "f2")
    link_create("empty", "e1")
    link_create("e1", "e2")
    link_create("b", "a")
    link_create("a", "b")
    link_create("missing", "dangling")
    paths <- c("d2", "f2", "e2", "a", "dangling", "missing", NA)
    res <- function(...) stats::setNames(c(...), paths)

    expect_identical(is_dir(paths), res(TRUE, rep(FALSE, 6)))
    expect_identical(dir_exists(paths), is_dir(paths))
    expect_identical(is_file(paths), res(FALSE, TRUE, TRUE, rep(FALSE, 4)))
    expect_identical(is_link(paths), res(rep(TRUE, 5), FALSE, FALSE))
    expect_identical(link_exists(paths), is_link(paths))
    expect_identical(unname(is_file_empty(c("f2", "e2"))), c(FALSE, TRUE))
    expect_identical(
      is_file_empty(c("e2", "a", "a/x", "empty")),
      c("./empty" = TRUE, a = FALSE, "a/x" = FALSE, empty = TRUE)
    )
    expect_false(is_file_empty("a", follow = FALSE))
  })
})

test_that("errors other than missing files are signaled", {
  skip_on_os("windows")
  long <- strrep("a", 1000)
  for (fun in list(is_file, is_dir, is_link, is_file_empty, dir_exists)) {
    expect_error(fun(c(".", long)), "Failed to stat", class = "ENAMETOOLONG")
  }
})

test_that("is_absolute_path() works for missing and invalid paths", {
  expect_identical(
    is_absolute_path(c("~a", "/", "\\\\srv", "c:", "a", "", NA, "1:")),
    c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  )

  skip_if_not_utf8()
  expect_silent(expect_true(is_absolute_path("/\xff")))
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
