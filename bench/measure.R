# Measures all benchmarks once with one version of fs, called by run.R:
# Rscript bench/measure.R <benchmarks.R> <lib> <seed> <filter> <base_r> <output.rds>

args <- commandArgs(trailingOnly = TRUE)
library(fs, lib.loc = args[[2]])

benchmark <- function(expr, base_r = NULL, setup = NULL) {
  list(
    expr = substitute(expr),
    base_r = substitute(base_r),
    setup = substitute(setup)
  )
}

# Seconds per iteration: the fastest of several samples, because noise only ever adds time.
# Each sample sums many iterations, because the timer has steps of a fraction of a microsecond.
# With a setup, every iteration is timed on its own, and the rounding errors average out.
measure <- function(expr, setup) {
  env <- new.env(parent = globalenv())
  # Dots in the names, so that they do not hide a fixture.
  run <- eval(
    bquote(function(.n) {
      for (.i in seq_len(.n)) {
        .(expr)
      }
    }),
    env
  )
  run <- compiler::cmpfun(run)
  time_run <- function(n) {
    start <- bench::hires_time()
    run(n)
    bench::hires_time() - start
  }
  sample_time <- function(n) {
    if (is.null(setup)) {
      return(time_run(n))
    }
    total <- 0
    for (i in seq_len(n)) {
      eval(setup, env)
      total <- total + time_run(1)
    }
    total
  }

  # The first call is slower, it must not end the calibration.
  sample_time(1)
  n <- 1
  repeat {
    start <- bench::hires_time()
    time <- sample_time(n)
    # The second limit includes the setup, which can be much slower than the expression.
    if (time >= 0.002 || bench::hires_time() - start >= 0.02) {
      break
    }
    n <- n * 2
  }

  gc()
  times <- double()
  start <- bench::hires_time()
  while (
    length(times) < 5 ||
      (sum(times) < 0.05 && bench::hires_time() - start < 0.5)
  ) {
    times <- c(times, sample_time(n))
  }
  min(times) / n
}

source(args[[1]])
stopifnot(!anyDuplicated(names(benchmarks)))

# A random order in each round, the same for both versions.
set.seed(as.integer(args[[3]]))
benchmarks <- sample(benchmarks[grep(args[[4]], names(benchmarks))])

measure_all <- function(what) {
  vapply(names(benchmarks), FUN.VALUE = double(1), function(name) {
    x <- benchmarks[[name]]
    if (is.null(x[[what]])) {
      return(NA)
    }
    tryCatch(measure(x[[what]], x$setup), error = function(e) {
      message(name, " (", what, "): ", conditionMessage(e))
      NA
    })
  })
}

# Base R comes last, so that it cannot disturb the comparison of the versions.
fs <- measure_all("expr")
base_r <- if (as.logical(args[[5]])) measure_all("base_r")
saveRDS(list(fs = fs, base_r = base_r), args[[6]])
