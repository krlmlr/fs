describe("dir_ls", {
  it("Does not include '.' or double '/' in results", {
    with_dir_tree(list("foo" = "test"), {
      expect_equal(dir_ls(), new_fs_path(c(foo = "foo")))
      expect_equal(dir_ls("."), new_fs_path(c(foo = "foo")))
    })

    with_dir_tree(list("foo/bar" = "test"), {
      expect_equal(dir_ls(recurse = TRUE), named_fs_path(c("foo", "foo/bar")))
      expect_equal(
        dir_ls(recurse = TRUE, type = "file"),
        named_fs_path("foo/bar")
      )
      expect_equal(
        dir_ls("./", recurse = TRUE),
        named_fs_path(c("foo", "foo/bar"))
      )
      expect_equal(dir_ls("foo"), named_fs_path("foo/bar"))
      expect_equal(dir_ls("foo/"), named_fs_path("foo/bar"))
    })
  })

  it("Does not follow symbolic links", {
    with_dir_tree(list("foo/bar/baz" = "test"), {
      link_create(path_abs("foo"), named_fs_path("foo/bar/qux"))
      expect_equal(
        dir_ls(recurse = TRUE),
        named_fs_path(c("foo", "foo/bar", "foo/bar/baz", "foo/bar/qux"))
      )
      expect_equal(
        dir_ls(recurse = TRUE, type = "symlink"),
        named_fs_path("foo/bar/qux")
      )
    })
  })

  it("Uses grep to filter output", {
    with_dir_tree(
      list(
        "foo/bar/baz" = "test",
        "foo/bar/test2" = "",
        "foo/bar/test3" = ""
      ),
      {
        expect_equal(
          dir_ls(recurse = TRUE, glob = "*baz"),
          named_fs_path("foo/bar/baz")
        )
        expect_equal(
          dir_ls(recurse = TRUE, regexp = "baz"),
          named_fs_path("foo/bar/baz")
        )
        expect_equal(
          dir_ls(recurse = TRUE, regexp = "[23]"),
          named_fs_path(c("foo/bar/test2", "foo/bar/test3"))
        )
        expect_equal(
          dir_ls(recurse = TRUE, regexp = "(?<=a)z", perl = TRUE),
          named_fs_path("foo/bar/baz")
        )
      }
    )
  })

  it("Does not print hidden files by default", {
    with_dir_tree(
      list(
        ".foo" = "foo",
        "bar" = "bar"
      ),
      {
        expect_equal(dir_ls(), named_fs_path("bar"))
        expect_equal(dir_ls(all = TRUE), named_fs_path(c(".foo", "bar")))
      }
    )
  })

  it("can find multiple types", {
    with_dir_tree(
      list(
        "file" = "foo",
        "dir"
      ),
      {
        link_create(path_abs("dir"), "link")
        expect_equal(dir_ls(type = "file"), named_fs_path("file"))
        expect_equal(dir_ls(type = "directory"), named_fs_path("dir"))
        expect_equal(dir_ls(type = "symlink"), named_fs_path("link"))
        expect_equal(
          dir_ls(type = c("directory", "symlink")),
          named_fs_path(c("dir", "link"))
        )
        expect_equal(
          dir_ls(type = c("file", "directory", "symlink")),
          named_fs_path(c("dir", "file", "link"))
        )
      }
    )
  })
  it("works with UTF-8 encoded filenames", {
    skip_if_not_utf8()
    skip_on_os("solaris")
    with_dir_tree("\U7684\U6D4B\U8BD5\U6587\U4EF6", {
      file_create("fs\U7684\U6D4B\U8BD5\U6587\U4EF6.docx")
      link_create(path_abs("\U7684\U6D4B\U8BD5\U6587\U4EF6"), "\U7684\U6D4B")

      expect_equal(
        dir_ls(type = "file"),
        named_fs_path("fs\U7684\U6D4B\U8BD5\U6587\U4EF6.docx")
      )
      expect_equal(
        dir_ls(type = "directory"),
        named_fs_path("\U7684\U6D4B\U8BD5\U6587\U4EF6")
      )
      expect_equal(
        dir_ls(type = "symlink"),
        named_fs_path("\U7684\U6D4B")
      )
      expect_equal(
        path_file(link_path("\U7684\U6D4B")),
        "\U7684\U6D4B\U8BD5\U6587\U4EF6"
      )
    })
  })
  it("returns the same files as dir_map()", {
    files <- c(sprintf("a/%02d", 1:40), "a/b/c", ".hidden/d", "NA")
    with_dir_tree(stats::setNames(as.list(files), files), {
      for (type in list("any", "file", c("directory", "symlink"))) {
        for (recurse in list(FALSE, 1, TRUE)) {
          for (all in c(FALSE, TRUE)) {
            expect_identical(
              as.list(as.character(dir_ls(".", all, recurse, type))),
              dir_map(".", identity, all, recurse, type)
            )
          }
        }
      }
    })
  })
  it("errors on missing input", {
    expect_error(dir_ls(NA), class = "invalid_argument")
  })
  it("errors on empty `recurse`", {
    with_dir_tree(list("a/b" = ""), {
      expect_error(dir_ls(recurse = NULL), class = "invalid_argument")
      expect_error(dir_ls(recurse = integer()), class = "invalid_argument")
      expect_error(
        dir_map(fun = identity, recurse = NULL),
        class = "invalid_argument"
      )
      expect_equal(dir_ls(recurse = c(1, 0)), named_fs_path(c("a", "a/b")))
    })
  })
  it("warns if fail == FALSE", {
    skip_on_os("windows")
    if (Sys.info()[["effective_user"]] == "root") skip("root user")
    with_dir_tree(
      list(
        "foo",
        "foo2/bar/baz"
      ),
      {
        file_chmod("foo", "a-r")
        expect_error(dir_ls(".", recurse = TRUE), class = "EACCES")
        expect_warning(dir_ls(fail = FALSE, recurse = TRUE), class = "EACCES")
        file_chmod("foo", "a+r")

        file_chmod("foo2/bar", "a-r")
        expect_warning(
          dir_ls("foo2", fail = FALSE, recurse = TRUE),
          class = "EACCES"
        )
        file_chmod("foo2/bar", "a+r")
      }
    )
  })

  it("protects its results from the garbage collector (#447)", {
    skip_on_cran()
    files <- sprintf("file-%03d", 1:100)
    with_dir_tree(as.list(files), {
      dir_ls()
      withr::defer(gctorture2(0))
      ok <- vapply(
        6:55,
        function(step) {
          gctorture2(step)
          res <- dir_ls()
          gctorture2(0)
          identical(as.character(res), files)
        },
        logical(1)
      )
      expect_true(all(ok))
    })
  })
})

describe("dir_map", {
  it("visits entries in the same order as dir_ls()", {
    with_dir_tree(
      list("a/b/c" = "", "a/d" = "", "a.b" = "", "e/f" = "", "g"),
      {
        # The entries of a directory follow it immediately
        files <- c("a", "a/b", "a/b/c", "a/d", "a.b", "e", "e/f", "g")
        expect_equal(dir_ls(recurse = TRUE), named_fs_path(files))
        expect_equal(dir_map(fun = identity, recurse = TRUE), as.list(files))
        expect_equal(
          dir_ls(recurse = 1),
          named_fs_path(setdiff(files, "a/b/c"))
        )
      }
    )
  })
  it("can be left from the callback", {
    with_dir_tree(list("a/b/c" = "", "a/d" = ""), {
      fail_at <- function(at) {
        function(x) if (x == at) stop("Failed at ", x) else x
      }
      expect_error(
        dir_map(fun = fail_at("a/b/c"), recurse = TRUE),
        "Failed at a/b/c"
      )
      expect_equal(
        callCC(function(k) {
          dir_map(fun = function(x) if (x == "a/d") k(x), recurse = TRUE)
        }),
        "a/d"
      )
      expect_equal(
        dir_map(fun = fail_at("none"), recurse = TRUE),
        list("a", "a/b", "a/b/c", "a/d")
      )
    })
  })
  it("can be nested", {
    with_dir_tree(list("a/b" = "", "c/d" = ""), {
      expect_equal(
        dir_map(fun = function(x) dir_map(x, identity)),
        list(list("a/b"), list("c/d"))
      )
    })
  })
  it("sees the changes made by the callback", {
    with_dir_tree(list("a/b" = "", "c/d" = ""), {
      add <- function(x) {
        if (is_dir(x)) {
          file_create(path(x, "new"))
        }
        x
      }
      expect_equal(
        dir_map(fun = add, recurse = TRUE),
        list("a", "a/b", "a/new", "c", "c/d", "c/new")
      )
    })
  })
  it("fails if `fun` is not a function", {
    with_dir_tree(list("a" = ""), {
      expect_error(dir_map(fun = NULL), "non-function")
    })
  })
  it("does not need more of the C stack for deep trees", {
    depth <- 40
    with_dir_tree(list(paste(rep("d", depth), collapse = "/")), {
      stack <- dir_map(
        fun = function(x) Cstack_info()[["current"]],
        recurse = TRUE
      )
      expect_length(stack, depth)
      skip_if(anyNA(stack), "C stack usage is not known")
      # In bytes, a recursive function needs several hundred per level
      expect_lt(diff(range(unlist(stack))), 10000)
    })
  })
  it("releases the open directories if the callback fails", {
    skip_on_cran()
    skip_if_not(file.exists("/proc/self/statm"), "needs /proc")
    # Resident memory, in pages
    memory <- function() scan("/proc/self/statm", quiet = TRUE)[[2]]

    # Long names, so that each listing needs more than 100 kB
    files <- paste0(strrep("x", 100), 1:1000)
    with_dir_tree(stats::setNames(as.list(files), files), {
      leave <- function() callCC(function(k) dir_map(fun = k))
      for (i in 1:50) {
        leave()
      }
      before <- memory()
      for (i in 1:300) {
        leave()
      }
      # 10 MB with pages of 4 kB, a leak needs more than 30 MB
      expect_lt(memory() - before, 2560)
    })
  })
  it("can find multiple types", {
    with_dir_tree(
      list(
        "file" = "foo",
        "dir"
      ),
      {
        nc <- function(x) nchar(x, keepNA = FALSE)
        expect_equal(dir_map(type = "file", fun = nc), list(4))
        expect_equal(dir_map(type = "directory", fun = nc), list(3))
        expect_equal(
          dir_map(type = c("file", "directory"), fun = nc),
          list(3, 4)
        )
      }
    )
  })
  it("errors on missing input", {
    expect_error(dir_map(NA, fun = identity), class = "invalid_argument")
  })

  it("warns if fail == FALSE", {
    skip_on_os("windows")
    if (Sys.info()[["effective_user"]] == "root") skip("root user")
    with_dir_tree(
      list(
        "foo",
        "foo2/bar/baz"
      ),
      {
        file_chmod("foo", "a-r")
        expect_error(
          dir_map(".", fun = identity, recurse = TRUE),
          class = "EACCES"
        )
        expect_warning(
          dir_map(fail = FALSE, fun = identity, recurse = TRUE),
          class = "EACCES"
        )
        file_chmod("foo", "a+r")

        file_chmod("foo2/bar", "a-r")
        expect_warning(
          dir_map("foo2", fail = FALSE, fun = identity, recurse = TRUE),
          class = "EACCES"
        )
        file_chmod("foo2/bar", "a+r")
      }
    )
  })
})

describe("dir_walk", {
  it("can find multiple types", {
    x <- character()
    f <- function(p) x <<- p

    with_dir_tree(
      list(
        "file" = "foo",
        "dir"
      ),
      {
        link_create(path_abs("dir"), "link")

        dir_walk(type = "file", fun = f)
        expect_equal(x, "file")

        dir_walk(type = "directory", fun = f)
        expect_equal(x, "dir")

        dir_walk(type = "symlink", fun = f)
        expect_equal(x, "link")

        x <- character()
        dir_walk(
          type = c("directory", "symlink"),
          fun = function(p) x <<- c(x, p)
        )
        expect_equal(x, c("dir", "link"))

        x <- character()
        dir_walk(
          type = c("file", "directory", "symlink"),
          fun = function(p) x <<- c(x, p)
        )
        expect_equal(x, c("dir", "file", "link"))
      }
    )
  })
  it("errors on missing input", {
    expect_error(dir_walk(NA, fun = identity), class = "invalid_argument")
  })

  it("warns if fail == FALSE", {
    skip_on_os("windows")
    if (Sys.info()[["effective_user"]] == "root") skip("root user")
    with_dir_tree(
      list(
        "foo",
        "foo2/bar/baz"
      ),
      {
        file_chmod("foo", "a-r")
        expect_error(
          dir_walk(".", fun = identity, recurse = TRUE),
          class = "EACCES"
        )
        expect_warning(
          dir_walk(fail = FALSE, fun = identity, recurse = TRUE),
          class = "EACCES"
        )
        file_chmod("foo", "a+r")

        file_chmod("foo2/bar", "a-r")
        expect_warning(
          dir_walk("foo2", fail = FALSE, fun = identity, recurse = TRUE),
          class = "EACCES"
        )
        file_chmod("foo2/bar", "a+r")
      }
    )
  })
})

describe("dir_info", {
  it("is identical to file_info(dir_ls())", {
    with_dir_tree(
      list(
        "file" = "foo",
        "dir"
      ),
      {
        link_create(path_abs("dir"), "link")
        expect_identical(dir_info(), file_info(dir_ls()))
      }
    )
  })
  it("errors on missing input", {
    expect_error(dir_info(NA), class = "invalid_argument")
  })

  it("warns if fail == FALSE", {
    skip_on_os("windows")
    if (Sys.info()[["effective_user"]] == "root") skip("root user")
    with_dir_tree(
      list(
        "foo",
        "foo2/bar/baz"
      ),
      {
        file_chmod("foo", "a-r")
        expect_error(
          dir_info(".", fun = identity, recurse = TRUE),
          class = "EACCES"
        )
        expect_warning(
          dir_info(fail = FALSE, fun = identity, recurse = TRUE),
          class = "EACCES"
        )
        file_chmod("foo", "a+r")

        file_chmod("foo2/bar", "a-r")
        expect_warning(
          dir_info("foo2", fail = FALSE, fun = identity, recurse = TRUE),
          class = "EACCES"
        )
        file_chmod("foo2/bar", "a+r")
      }
    )
  })
})

describe("sort = FALSE", {
  it("returns the same entries as sort = TRUE", {
    # More entries than are read at once, and one name that is long
    files <- c(sprintf("d/%03d", sample(200)), strrep("x", 100), ".hidden")
    dirs <- c("a/b/c", "empty")
    tree <- c(stats::setNames(as.list(files), files), as.list(dirs))
    with_dir_tree(tree, {
      link_create(path_abs("d"), "link")
      for (recurse in list(FALSE, 1, TRUE)) {
        for (all in c(FALSE, TRUE)) {
          for (type in c("any", "file", "directory", "symlink")) {
            x <- dir_ls(all = all, recurse = recurse, type = type)
            y <- dir_ls(all = all, recurse = recurse, type = type, sort = FALSE)
            expect_identical(y[order(y)], x[order(x)])
          }
        }
      }
      expect_length(dir_ls("empty", sort = FALSE), 0)
      expect_setequal(
        as.character(dir_ls(c("d", "a/"), glob = "*1", sort = FALSE)),
        as.character(dir_ls(c("d", "a/"), glob = "*1"))
      )
    })
  })

  it("works in dir_map(), dir_walk() and dir_info()", {
    with_dir_tree(list("a/b" = "foo", "a/c" = "bar", "d"), {
      files <- dir_ls(recurse = TRUE, sort = FALSE)
      expect_identical(
        dir_map(fun = identity, recurse = TRUE, sort = FALSE),
        as.list(as.character(files))
      )
      seen <- character()
      dir_walk(
        fun = function(x) seen <<- c(seen, x),
        recurse = TRUE,
        sort = FALSE
      )
      expect_identical(seen, as.character(files))
      expect_identical(
        dir_info(recurse = TRUE, sort = FALSE),
        file_info(files)
      )
    })
  })

  it("lets the callback fail or change the directory", {
    files <- sprintf("%03d", 1:200)
    with_dir_tree(stats::setNames(as.list(files), files), {
      expect_error(dir_map(fun = function(x) stop("no"), sort = FALSE), "no")
      expect_length(dir_map(fun = file_delete, sort = FALSE), 200)
      expect_length(dir_ls(sort = FALSE), 0)
    })
  })

  it("does not keep directories open", {
    skip_if_not(dir.exists("/proc/self/fd"), "needs /proc")
    n_open <- function(...) length(list.files("/proc/self/fd"))

    with_dir_tree(list("a/b/c/d" = "foo", "file" = "bar"), {
      before <- n_open()
      in_callback <- dir_map(fun = n_open, recurse = TRUE, sort = FALSE)
      expect_identical(unique(unlist(in_callback)), before)

      expect_error(dir_map(fun = function(x) stop("no"), sort = FALSE), "no")
      callCC(function(k) dir_map(fun = k, sort = FALSE))
      expect_error(dir_ls(c("a", "file"), sort = FALSE), class = "ENOTDIR")
      expect_warning(
        dir_ls(c("a", "file"), fail = FALSE, sort = FALSE),
        class = "ENOTDIR"
      )
      expect_identical(n_open(), before)
    })
  })

  it("signals the same conditions", {
    with_dir_tree(list("file" = "foo"), {
      expect_error(dir_ls("missing", sort = FALSE), class = "ENOENT")
      expect_error(dir_ls("file", sort = FALSE), class = "ENOTDIR")
      expect_warning(
        x <- dir_ls(c("missing", "."), fail = FALSE, sort = FALSE),
        class = "ENOENT"
      )
      expect_equal(as.character(x), "file")
    })
  })

  it("must be a flag", {
    expect_error(dir_ls(sort = NA), "`sort`", class = "invalid_argument")
    expect_error(
      dir_map(fun = identity, sort = "a"),
      class = "invalid_argument"
    )
    expect_error(
      dir_walk(fun = identity, sort = NULL),
      class = "invalid_argument"
    )
    expect_error(dir_info(sort = 1), class = "invalid_argument")
  })
})
