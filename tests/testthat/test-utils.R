describe("captures", {
  it("works with non-ASCII inputs (#120)", {
    expect_equal(captures("ë", regexpr("(.)", "ë", perl = TRUE))[[1]], "ë")
  })
})

test_that("assert_no_missing() names the argument and the locations", {
  path <- c("a", NA, "b", NA)
  err <- expect_error(assert_no_missing(path), class = "invalid_argument")
  expect_equal(
    conditionMessage(err),
    "`path` must not have missing values\n  * NAs found at 2 locations: 2 and 4"
  )
  expect_null(conditionCall(err))

  expect_null(assert_no_missing(c("a", "b")))
  expect_null(assert_no_missing(character()))
  expect_null(assert_no_missing(NULL))
})
