test_that("loops over many paths or modes can be interrupted", {
  skip_on_cran()
  # pskill() ends the process on Windows
  skip_on_os("windows")

  # Whether an interrupt that is pending at the start stops the call early
  is_interrupted <- function(fun, args) {
    call <- as.call(c(list(as.name(".Call"), fun), args))
    finished <- FALSE
    tryCatch(
      {
        tools::pskill(Sys.getpid(), tools::SIGINT)
        eval(call)
        finished <- TRUE
        # R notices the interrupt here if the C++ code did not
        Sys.sleep(1)
      },
      interrupt = function(e) NULL
    )
    !finished
  }

  # Load it before the first signal. Otherwise R can notice an interrupt while it
  # loads the function, outside of tryCatch(), and abort the tests.
  Sys.sleep(0)

  # The loops check every 1024 elements
  n <- 2000
  paths <- rep(".", n)
  modes <- rep(strtoi("644", 8L), n)

  expect_true(is_interrupted(fs_tidy_, list(paths)))
  expect_true(is_interrupted(fs_expand_, list(paths, NA)))
  expect_true(is_interrupted(fs_path_, list(list("a", paths), "")))
  expect_true(is_interrupted(fs_path_norm_, list(paths)))
  expect_true(is_interrupted(fs_path_abs_, list(paths, ".", "/")))
  expect_true(is_interrupted(fs_path_split_, list(paths)))
  expect_true(is_interrupted(fs_path_join_, list(as.list(paths))))
  expect_true(is_interrupted(fs_path_common_, list(paths)))
  expect_true(is_interrupted(fs_path_has_parent_, list(paths, ".")))
  expect_true(is_interrupted(fs_path_rel_, list(paths, ".", "/")))
  expect_true(is_interrupted(fs_realize_, list(paths)))

  expect_true(is_interrupted(fs_exists_, list(paths, paths)))
  expect_true(is_interrupted(fs_access_, list(paths, 0L)))
  expect_true(is_interrupted(fs_modes_, list(paths, "u+x")))
  expect_true(is_interrupted(fs_size_, list(paths, paths, TRUE)))
  expect_true(is_interrupted(fs_is_type_, list(paths, paths, 2L, FALSE)))
  expect_true(is_interrupted(fs_is_empty_, list(paths, paths, FALSE)))
  expect_true(is_interrupted(fs_is_loop_, list(paths, TRUE, FALSE)))

  expect_true(is_interrupted(fs_strmode_, list(modes)))
  expect_true(is_interrupted(fs_getmode_, list(rep("644", n), modes, 3L)))
})
