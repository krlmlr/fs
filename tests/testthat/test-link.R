describe("link_path", {
  with_dir_tree("foo", {
    link_create(path_abs("foo"), "loo")
    it("fails if given a non-link", {
      expect_error(link_path("foo"), "Failed to read link", class = "fs_error")
    })
    it("returns the link path if given a link", {
      expect_equal(link_path("loo"), path_abs("foo"))
    })
    it("fails silently if a link already exists and it points to the same location", {
      expect_error_free(link_create(path_abs("foo"), "loo"))
    })
    it("fails if a link already exists and it does not point to the same location", {
      dir_create("boo")
      expect_error(link_create(path_abs("boo"), "loo"), class = "EEXIST")
    })
  })
  it("errors on missing input", {
    expect_error(link_path(NA), class = "invalid_argument")
  })
})

test_that("errors for very long paths do not overflow a buffer", {
  skip_on_os("windows")
  # R cannot expand paths longer than 1024 bytes on macOS
  skip_on_os("mac")
  # Each path fits into R's limit, the message with both does not fit
  a <- strrep("a", 4090)
  for (n in c(4000, 4050:4095)) {
    expect_error(
      link_create(a, strrep("b", n), symbolic = FALSE),
      class = "ENAMETOOLONG"
    )
  }
})

test_that("errors for a single very long path do not overflow a buffer", {
  skip_on_os("windows")
  for (n in c(4090, 8150:8200, 10000)) {
    expect_error(link_path(strrep("a", n)), class = "ENAMETOOLONG")
  }
})

test_that("link_path() returns targets of any length", {
  # Links and paths are limited to 1024 bytes on macOS and the BSDs
  skip_if_not(Sys.info()[["sysname"]] == "Linux", "Not on Linux")
  with_dir_tree("foo", {
    # The buffer grows for the long targets, the short ones after them reuse it
    n <- c(1, 1022:1026, 2047:2049, 4000, 1024, 3)
    targets <- strrep(rep_len(c("a", "b", "c"), length(n)), n)
    links <- paste0("link", seq_along(n))
    file.symlink(targets, links)
    expect_equal(as.character(link_path(links)), targets)
    for (i in seq_along(n)) {
      expect_equal(as.character(link_path(links[[i]])), targets[[i]])
    }
  })
})

test_that("link_path() reports why a link cannot be read", {
  skip_on_os("windows")
  with_dir_tree(list("file" = ""), {
    file.symlink(c("loop2", "loop1", "file"), c("loop1", "loop2", "link"))
    expect_error(link_path(c("link", "file")), class = "EINVAL")
    expect_error(link_path(c("link", "missing")), class = "ENOENT")
    expect_error(link_path(c("link", "")), class = "ENOENT")
    expect_error(link_path(c("link", "file/link")), class = "ENOTDIR")
    expect_error(link_path(c("link", "loop1/link")), class = "ELOOP")
  })
})
