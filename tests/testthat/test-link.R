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
