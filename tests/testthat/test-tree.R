test_that("dir_tree() works", {
  withr::with_options(c("cli.unicode" = FALSE), {
    with_dir_tree(list("foo/1" = ""), {
      expect_snapshot(dir_tree("foo"))
    })
  })

  withr::with_options(c("cli.unicode" = FALSE), {
    with_dir_tree(
      list("foo/1" = "", "foo/2" = "", "foo/3" = "", "foo/4" = ""),
      {
        expect_snapshot(dir_tree("foo"))
      }
    )
  })

  withr::with_options(c("cli.unicode" = FALSE), {
    with_dir_tree(
      list(
        "foo/bar/1" = "",
        "foo/bar/baz/2" = "",
        "foo/qux/3" = "",
        "foo/4" = ""
      ),
      {
        expect_snapshot(dir_tree("foo"))
      }
    )
  })
})

test_that("dir_tree() ends for a current directory with a trailing slash", {
  withr::local_options(cli.unicode = FALSE)
  with_dir_tree(list("a/b" = ""), {
    out <- capture.output(dir_tree("./"))
    expect_equal(out, c("./", "\\-- a", "    \\-- b"))
  })
})
