if (!is_windows()) {
  describe("as_fs_perms (POSIX)", {
    it("coerces integers", {
      expect_equal(as_fs_perms(420L), new_fs_perms(420L))
      expect_equal(as_fs_perms(NA_integer_), new_fs_perms(NA_integer_))

      expect_equal(as_fs_perms(c(511L, 420L)), new_fs_perms(c(511L, 420L)))
    })

    it("coerces doubles to integers", {
      expect_equal(as_fs_perms(420), new_fs_perms(420L))
      expect_equal(as_fs_perms(NA_real_), new_fs_perms(NA_integer_))
      expect_equal(as_fs_perms(c(511, 420)), new_fs_perms(c(511L, 420L)))
    })
    it("coerces octmode", {
      expect_equal(as_fs_perms(as.octmode("777")), new_fs_perms(511L))
      expect_equal(
        as_fs_perms(as.octmode(c("644", "777"))),
        new_fs_perms(c(420L, 511L))
      )
    })
    it("coerces characters in octal notation", {
      expect_equal(as_fs_perms("777"), new_fs_perms(511L))
      expect_equal(as_fs_perms(c("644", "777")), new_fs_perms(c(420L, 511L)))

      expect_snapshot(
        error = TRUE,
        as_fs_perms("777777"),
        transform = transform_error
      )
    })
    it("coerces characters in symbolic notation", {
      expect_equal(as_fs_perms("a+rwx"), new_fs_perms(511L))
      expect_equal(
        as_fs_perms(c("u+rw,go+r", "a+rwx")),
        new_fs_perms(c(420L, 511L))
      )
    })
    it("coerces characters in symbolic notation", {
      expect_equal(as_fs_perms("rw-r--r--"), new_fs_perms(420L))
      expect_equal(
        as_fs_perms(c("rw-r--r--", "rwxrwxrwx")),
        new_fs_perms(c(420L, 511L))
      )
    })
    it("preserves the class with both subset and subset2", {
      expect_s3_class(as_fs_perms("777")[1], "fs_perms")
      expect_s3_class(as_fs_perms("777")[[1]], "fs_perms")
    })
  })
} else {
  describe("as_fs_perms (Windows)", {
    skip_on_os(c("mac", "linux", "solaris"))
    it("coerces integers", {
      expect_equal(as_fs_perms(384L), new_fs_perms(384L))
      expect_equal(as_fs_perms(NA_integer_), new_fs_perms(NA_integer_))

      expect_equal(as_fs_perms(c(256L, 384L)), new_fs_perms(c(256L, 384L)))
    })

    it("coerces doubles to integers", {
      expect_equal(as_fs_perms(384), new_fs_perms(384L))
      expect_equal(as_fs_perms(NA_real_), new_fs_perms(NA_integer_))
      expect_equal(as_fs_perms(c(256, 384)), new_fs_perms(c(256L, 384L)))
    })
    it("coerces octmode", {
      expect_equal(as_fs_perms(as.octmode("600")), new_fs_perms(384L))
      expect_equal(
        as_fs_perms(as.octmode(c("600", "700"))),
        new_fs_perms(c(384L, 448L))
      )
      expect_equal(
        as_fs_perms(as.octmode(c("666", "777"))),
        new_fs_perms(c(438L, 511L))
      )
    })
    it("coerces characters in octal notation", {
      expect_equal(as_fs_perms("700"), new_fs_perms(448L))
      expect_equal(as_fs_perms(c("644", "777")), new_fs_perms(c(384L, 448L)))

      #expect_snapshot(error = TRUE, as_fs_perms("777777"))
    })
    it("ignores group and other octmode groups", {
      expect_equal(as_fs_perms(c("666", "777")), new_fs_perms(c(384L, 448L)))
    })
    it("coerces characters in symbolic notation", {
      expect_equal(as_fs_perms("a+rw"), new_fs_perms(384L))
      expect_equal(as_fs_perms(c("u+rw", "a+rwx")), new_fs_perms(c(384L, 448L)))
    })
    it("coerces characters in symbolic notation", {
      expect_equal(as_fs_perms("rw-"), new_fs_perms(384L))
      expect_equal(as_fs_perms(c("rw-", "rwx")), new_fs_perms(c(384L, 448L)))
    })
    it("returns 'rwx' on windows", {
      expect_equal(as.character(as_fs_perms("777")), "rwx")
    })
  })
}

test_that("common type of double and fs_perms is fs_perms", {
  expect_identical(
    vctrs::vec_ptype2(double(), fs_perms()),
    fs_perms()[0]
  )
  expect_identical(
    vctrs::vec_ptype2(fs_perms(), double()),
    fs_perms()[0]
  )
})

test_that("fs_perms and double are coercible", {
  expect_identical(
    vctrs::vec_cast(1, fs_perms()),
    fs_perms(1)
  )
  expect_identical(
    vctrs::vec_cast(fs_perms(1), double()),
    1L
  )
  expect_identical(
    vctrs::vec_cast(fs_perms(1), fs_perms()),
    fs_perms(1)
  )
})

test_that("can concatenate fs_perms", {
  expect_identical(
    vctrs::vec_c(fs_perms(1), fs_perms(2)),
    as_fs_perms(c(1, 2))
  )
})

test_that("common type of integer and fs_perms is fs_perms", {
  expect_identical(
    vctrs::vec_ptype2(integer(), fs_perms()),
    fs_perms()[0]
  )
  expect_identical(
    vctrs::vec_ptype2(fs_perms(), integer()),
    fs_perms()[0]
  )
})

test_that("fs_perms and integer are coercible", {
  expect_identical(
    vctrs::vec_cast(1L, fs_perms()),
    fs_perms(1L)
  )
  expect_identical(
    vctrs::vec_cast(fs_perms(1L), integer()),
    1L
  )
})

test_that("common type of character and fs_perms is fs_perms", {
  expect_identical(
    vctrs::vec_ptype2(character(), fs_perms()),
    fs_perms()[0]
  )
  expect_identical(
    vctrs::vec_ptype2(fs_perms(), character()),
    fs_perms()[0]
  )
})

test_that("fs_perms and character are coercible", {
  expect_identical(
    vctrs::vec_cast("777", fs_perms()),
    fs_perms("777")
  )

  # This test only return rwx on Windows due to the less fine grained
  # permissions, so we skip it
  skip_on_os("windows")
  expect_identical(
    vctrs::vec_cast(fs_perms("777"), character()),
    "rwxrwxrwx"
  )
})

test_that("as_fs_perms() keeps the order of more than two modes", {
  skip_on_os("windows")
  expect_identical(
    as_fs_perms(c("644", "600", "755", "777")),
    new_fs_perms(c(420L, 384L, 493L, 511L))
  )
  expect_identical(
    as_fs_perms("u+x", mode = c(420L, 384L, 288L)),
    new_fs_perms(c(484L, 448L, 352L))
  )
})

test_that("as_fs_perms() recycles over a mix of notations", {
  skip_on_os("windows")
  x <- c("rwsr-xr-T", "g-w", "g-w", "600", "rwXrwXrwX")
  one_by_one <- vapply(x, as_fs_perms, integer(1), mode = 511L)
  expect_identical(
    as_fs_perms(x, mode = 511L),
    new_fs_perms(unname(one_by_one))
  )
  # The current mode changes, but the mode does not
  expect_identical(
    as_fs_perms(c("g-w", "g-w", "g-w"), mode = c(511L, 511L, 438L)),
    new_fs_perms(c(495L, 495L, 422L))
  )
})

test_that("as_fs_perms() fails for an invalid mode in the middle", {
  expect_error(as_fs_perms(c("600", "foo", "700")), "Invalid mode 'foo'")
  expect_error(as_fs_perms(c("600", NA, "700")), "Invalid mode 'NA'")
})

test_that("format() keeps the names of fs_perms", {
  x <- structure(c(a = 420L, b = 448L), class = c("fs_perms", "integer"))
  expect_named(format(x), c("a", "b"))
})

test_that("as_fs_perms() handles empty inputs", {
  expect_identical(
    as_fs_perms(character(), mode = integer()),
    new_fs_perms(integer())
  )
  expect_error(as_fs_perms(character()), class = "invalid_argument")
  expect_error(
    as_fs_perms("u+x", mode = integer()),
    class = "invalid_argument"
  )
})

test_that("as_fs_perms() parses all displayed modes", {
  skip_on_os("windows")
  modes <- new_fs_perms(0:4095)
  expect_identical(as_fs_perms(format(modes)), modes)

  # They are complete, the current mode does not matter
  expect_identical(as_fs_perms(format(modes), mode = 4095L), modes)
  expect_identical(
    as_fs_perms(c("rwxr-xr-x", "rwsr-Sr-T", "---------")),
    as_fs_perms(as.octmode(c("755", "7744", "0")))
  )

  # Special bits in the wrong place
  expect_error(as_fs_perms("rwTr-xr-x"), "Invalid mode")
})

test_that("as_fs_perms() parses modes with three letters on Windows", {
  if (!is_windows()) {
    withr::local_envvar(FS_IS_WINDOWS = "TRUE")
  }
  modes <- c("---", "--x", "-w-", "-wx", "r--", "r-x", "rw-", "rwx")
  expect_identical(as_fs_perms(modes), new_fs_perms(0:7 * 64L))
})
