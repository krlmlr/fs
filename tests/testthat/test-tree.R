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

test_that("dir_tree() returns the files and their ancestors", {
  withr::local_options(cli.unicode = FALSE)
  with_dir_tree(list("a/b/c" = "", "a/d" = "", "e" = ""), {
    capture.output(files <- dir_tree("a", type = "file"))
    expect_equal(files, c("a/b/c", "a/d", "a/b"))
  })
})

test_that("ancestor_dirs() lists all ancestors from the top down", {
  expect_equal(ancestor_dirs(c("a/b/c", "a/d")), c("a", "a/b", "a/b/c", "a/d"))
  expect_equal(ancestor_dirs("/a/b"), c("/", "/a", "/a/b"))
  expect_equal(ancestor_dirs("/"), "/")
  expect_equal(ancestor_dirs("."), ".")
  expect_equal(ancestor_dirs(c("b", "a", "b")), c("b", "a"))
  expect_equal(ancestor_dirs("a/\n"), c("a", "a/\n"))
  expect_equal(
    ancestor_dirs("//srv/share/a"),
    c("//srv", "//srv/share", "//srv/share/a")
  )
  expect_equal(ancestor_dirs("C:/a/b"), c("C:", "C:/a", "C:/a/b"))
  expect_equal(ancestor_dirs("C:/"), "C:")
  expect_equal(ancestor_dirs("\u00e9/\u7684"), c("\u00e9", "\u00e9/\u7684"))
})

test_that("dir_tree() colors names like fs_path objects", {
  skip_if_not_installed("crayon")
  skip_on_os("windows")
  local_reproducible_output(crayon = TRUE)
  withr::local_envvar(LS_COLORS = "di=01;34:*.zip=01;31")
  with_dir_tree(list("a/b/x.zip" = "", "a/1" = ""), {
    out <- capture.output(dir_tree("a"))
    expect_equal(
      out,
      c(
        "\033[01;34ma\033[0m",
        "+-- 1",
        "\\-- \033[01;34mb\033[0m",
        "    \\-- \033[01;31mx.zip\033[0m"
      )
    )
  })
})

test_that("dir_tree() keeps the colors if a file cannot be accessed", {
  skip_if_not_installed("crayon")
  skip_on_os("windows")
  if (Sys.info()[["effective_user"]] == "root") {
    skip("root user")
  }
  local_reproducible_output(crayon = TRUE)
  withr::local_envvar(LS_COLORS = "di=01;34:*.zip=01;31")
  with_dir_tree(list("a/b/x.zip" = "", "a/y.zip" = ""), {
    file_chmod("a/b", "a-x")
    # Some file systems need access to the file to know its type
    out <- tryCatch(capture.output(dir_tree("a")), EACCES = function(e) NULL)
    file_chmod("a/b", "a+x")
    skip_if(is.null(out))
    expect_equal(
      out,
      c(
        "\033[01;34ma\033[0m",
        "+-- \033[01;34mb\033[0m",
        "|   \\-- x.zip",
        "\\-- \033[01;31my.zip\033[0m"
      )
    )
  })
})

test_that("dir_tree() colors the other names if one is not valid UTF-8", {
  skip_if_not_installed("crayon")
  skip_on_os(c("windows", "mac"))
  skip_if_not(l10n_info()$`UTF-8`)
  local_reproducible_output(crayon = TRUE)
  withr::local_envvar(LS_COLORS = "di=01;34:*.zip=01;31")
  with_dir_tree(list("a/x.zip" = "", "b/x.zip" = ""), {
    # Some file systems refuse such names
    created <- suppressWarnings(
      c(file.create("a/y\xe9"), dir.create("b/y\xe9"), file.create("b/y\xe9/z"))
    )
    skip_if_not(all(created))

    out <- capture.output(dir_tree("a"))
    expect_equal(
      out[1:2],
      c("\033[01;34ma\033[0m", "+-- \033[01;31mx.zip\033[0m")
    )
    # Old versions of R replace the invalid byte with `<e9>`
    name <- path_file(dir_ls("a"))[[2]]
    expect_equal(charToRaw(out[[3]]), charToRaw(paste0("\\-- ", name)))

    # Newer versions of R warn and do not find the parent directories of `z`
    out <- suppressWarnings(capture.output(dir_tree("b", type = "file")))
    expect_equal(out[[1]], "\033[01;34mb\033[0m")
    expect_match(out[[2]], "-- \033[01;31mx.zip\033[0m", fixed = TRUE)
  })
})
