describe("file_copy", {
  it("copies an empty file and returns the new path", {
    with_dir_tree(list("foo" = ""), {
      expect_true(file_exists("foo"))
      expect_equal(file_copy("foo", "foo2"), fs_path("foo2"))
      expect_true(file_exists("foo"))
      expect_true(file_exists("foo2"))
    })
  })

  it("copies a non-empty file and returns the new path", {
    with_dir_tree(
      list("foo" = "test"),
      {
        expect_true(file_exists("foo"))
        expect_equal(file_copy("foo", "foo2"), fs_path("foo2"))
        expect_true(file_exists("foo"))
        expect_true(file_exists("foo2"))
        expect_equal(readLines("foo2"), readLines("foo"))
      }
    )
  })
  it("copies multiple files", {
    with_dir_tree(list("foo" = "test", "bar" = "test2"), {
      expect_equal(file_exists(c("foo", "bar")), c(foo = TRUE, bar = TRUE))
      expect_equal(
        file_copy(c("foo", "bar"), c("foo2", "bar2")),
        fs_path(c("foo2", "bar2"))
      )
      expect_equal(readLines("foo2"), readLines("foo"))
      expect_equal(readLines("bar2"), readLines("bar"))
    })
  })
  it("errors on missing input", {
    expect_error(file_copy(NA, "foo2"), class = "invalid_argument")
    expect_error(file_copy("foo", NA), class = "invalid_argument")
  })
  with_dir_tree(list("foo/bar" = "test"), {
    it("returns the new path and copies the file", {
      expect_true(file_exists("foo/bar"))
      expect_false(file_exists("foo/bar2"))
      expect_equal(file_copy("foo/bar", "foo/bar2"), fs_path("foo/bar2"))
      expect_true(file_exists("foo/bar"))
      expect_true(file_exists("foo/bar2"))
    })
    it("fails if the new or existing directory does not exist", {
      expect_true(file_exists("foo/bar"))
      expect_error(file_copy("baz/bar", "foo/bar3"), class = "ENOENT")
      expect_error(file_copy("foo/bar", "baz/qux"), class = "ENOENT")
    })
    it("errors on missing input", {
      expect_error(file_copy(NA, "foo"), class = "invalid_argument")
      expect_error(file_copy("foo/bar", NA), class = "invalid_argument")
    })
  })
  it("copies files in different directories", {
    with_dir_tree(list("foo/bar" = "test", "foo3/bar2" = "test2", "foo2"), {
      expect_true(file_exists("foo/bar"))
      expect_true(file_exists("foo2"))
      expect_equal(
        file_copy(c("foo/bar", "foo3/bar2"), "foo2"),
        fs_path(c("foo2/bar", "foo2/bar2"))
      )
      expect_true(file_exists("foo/bar"))
      expect_true(file_exists("foo3/bar2"))
      expect_true(file_exists("foo2/bar"))
      expect_true(file_exists("foo2/bar2"))

      expect_error(file_copy("foo/bar", c("foo2", "foo3")), class = "fs_error")
    })
  })
})

describe("link_copy", {
  it("copies links and returns the new path", {
    with_dir_tree(list("foo"), {
      link_create(path_abs("foo"), "loo")
      expect_true(dir_exists("foo"))
      expect_true(link_exists("loo"))
      expect_equal(link_copy("loo", "loo2"), fs_path("loo2"))

      expect_true(link_exists("loo2"))
      expect_equal(link_path("loo2"), link_path("loo"))
    })
  })
  it("errors on missing input", {
    expect_error(link_copy(NA, "foo2"), class = "invalid_argument")
    expect_error(link_copy("foo", NA), class = "invalid_argument")
  })
})

describe("dir_copy", {
  it("copies an empty directory and returns the new path", {
    with_dir_tree(list("foo"), {
      expect_true(dir_exists("foo"))
      expect_equal(dir_copy("foo", "foo2"), fs_path("foo2"))
      expect_true(dir_exists("foo"))
      expect_true(dir_exists("foo2"))
    })
  })
  it("copies a non-empty directory and returns the new path", {
    with_dir_tree(
      list("foo/bar" = "test", "foo/baz" = "test2"),
      {
        expect_true(dir_exists("foo"))
        expect_equal(dir_copy("foo", "foo2"), fs_path("foo2"))
        expect_true(dir_exists("foo"))
        expect_true(dir_exists("foo2"))
        expect_true(file_exists("foo2/bar"))
      }
    )
  })
  it("copies directories into other directories", {
    with_dir_tree(
      list("foo/bar" = "test"),
      {
        dir_create("foo2")
        expect_equal(dir_copy("foo", "foo2"), fs_path("foo2/foo"))
        expect_true(dir_exists("foo"))
        expect_true(dir_exists("foo2"))
        expect_true(dir_exists("foo2/foo"))
        expect_true(file_exists("foo2/foo/bar"))
      }
    )
  })
  it("copies nested directories and returns the path", {
    with_dir_tree(
      list("foo/bar/baz" = "test", "foo/baz/qux" = "test2"),
      {
        expect_true(dir_exists("foo"))
        expect_equal(dir_copy("foo", "foo2"), fs_path("foo2"))
        expect_true(dir_exists("foo"))
        expect_true(dir_exists("foo2"))
        expect_true(file_exists("foo2/bar/baz"))
      }
    )
  })
  it("can overwrite directories", {
    with_dir_tree(
      list("foo/bar" = "test", "foo2/bar" = "test2"),
      {
        dir_copy("foo", "foo2", overwrite = TRUE)
        expect_equal(readLines("foo/bar"), readLines("foo2/bar"))
      }
    )
  })
  it("copies absolute paths", {
    with_dir_tree(
      list("foo/bar/baz" = "test", "foo/baz/qux" = "test2"),
      {
        expect_equal(
          dir_copy(path_abs("foo"), path_abs("foo2")),
          path_abs("foo2")
        )
        expect_true(dir_exists("foo2"))
        expect_true(dir_exists(path_abs("foo2")))
      }
    )
  })
  it("copies hidden files, directories and links", {
    with_dir_tree(
      list("foo/.bar/.baz" = "test"),
      {
        link_create(path_abs("foo/.bar"), "foo/.qux")
        expect_equal(dir_copy("foo", "foo2"), fs_path("foo2"))
        expect_true(dir_exists("foo2"))
        expect_true(dir_exists("foo2/.bar"))
        expect_true(file_exists("foo2/.bar/.baz"))
        expect_true(link_exists("foo2/.qux"))
      }
    )
  })
  it("copies links and returns the path", {
    with_dir_tree(
      list("foo/bar/baz" = "test"),
      {
        link_create(path_abs("foo/bar"), "foo/foo")
        expect_equal(dir_copy("foo", "foo2"), fs_path("foo2"))
        expect_true(dir_exists("foo2"))
        expect_true(link_exists("foo2/foo"))
        expect_equal(link_path("foo2/foo"), link_path("foo/foo"))
      }
    )
  })
  it("errors on missing input", {
    expect_error(dir_copy(NA, "foo2"), class = "invalid_argument")
    expect_error(dir_copy("foo", NA), class = "invalid_argument")
  })
  it("dir_copy() works for >1 path", {
    grandparent_before <- withr::local_tempdir(
      "dir_copy-multiple_paths-before-"
    )
    grandparent_after <- withr::local_tempdir("dir_copy-multiple_paths-after-")

    parents <- dir_create(path(grandparent_before, c("alfa", "beta")))
    file_create(path(parents, c("apple", "banana")))

    expect_error_free(
      dir_copy(parents, path(grandparent_after, path_file(parents)))
    )
  })
})

test_that("dir_copy() copies several directories into existing directories", {
  with_dir_tree(list("a/x" = "1", "b/y" = "2", "c", "d"), {
    expect_identical(
      dir_copy(c("a", "b"), c("c", "d")),
      fs_path(c("c/a", "d/b"))
    )
    expect_equal(readLines("c/a/x"), "1")
    expect_equal(readLines("d/b/y"), "2")
  })
})

test_that("file_copy() names each file in a directory after its source", {
  with_dir_tree(list("a" = "a", "b" = "b", "d/a" = "old"), {
    expect_equal(
      file_copy(c("a", "b"), c("n1", "d")),
      fs_path(c("n1", "d/b"))
    )
    expect_equal(readLines("n1"), "a")
    expect_equal(readLines("d/b"), "b")
    expect_equal(readLines("d/a"), "old")
  })
  with_dir_tree(list("a" = "a", "b" = "b", "d"), {
    expect_equal(
      file_copy(c("a", "b"), c("d", "n2")),
      fs_path(c("d/a", "n2"))
    )
    expect_equal(readLines("d/a"), "a")
    expect_equal(readLines("n2"), "b")
  })
  with_dir_tree(list("a" = "a", "b" = "b", "c" = "c", "d1", "d2"), {
    expect_equal(
      file_copy(c("a", "b", "c"), c("d1", "n", "d2")),
      fs_path(c("d1/a", "n", "d2/c"))
    )
    expect_equal(readLines("d1/a"), "a")
    expect_equal(readLines("n"), "b")
    expect_equal(readLines("d2/c"), "c")
  })
})

test_that("file_copy() copies several files into one directory", {
  with_dir_tree(list("a" = "a", "b" = "b", "d"), {
    expect_equal(file_copy(c("a", "b"), "d"), fs_path(c("d/a", "d/b")))
    expect_equal(readLines("d/a"), "a")
    expect_equal(readLines("d/b"), "b")
  })
})

test_that("file_copy() copies no files into a directory", {
  with_dir_tree("d", {
    expect_equal(file_copy(character(), "d"), fs_path(character()))
  })
})

test_that("file_copy() keeps out of directories behind refused links", {
  skip_on_os("windows")
  skip_if_not_installed("testthat", "3.1.7")
  with_dir_tree(list("a" = "a", "d"), {
    link_create("d", "l")
    # Some systems refuse to follow links of other users in shared directories
    local_mocked_bindings(
      file_exists = function(path) rep(FALSE, length(path))
    )
    # The link is the target then, but there is no file behind it to overwrite
    expect_error(file_copy("a", "l", overwrite = TRUE), class = "fs_error")
    expect_false(file.exists("d/a"))
  })
})
