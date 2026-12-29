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
# Each sample is a batch of iterations, because the timer is too coarse for microseconds.
# With a setup, which must run before every iteration, a batch is one iteration.
measure <- function(expr, setup) {
  env <- new.env(parent = globalenv())
  run <- eval(
    bquote(function(n) {
      for (i in seq_len(n)) {
        .(expr)
      }
    }),
    env
  )
  run <- compiler::cmpfun(run)
  sample_time <- function(n) {
    eval(setup, env)
    start <- bench::hires_time()
    run(n)
    bench::hires_time() - start
  }

  n <- 1
  time <- sample_time(n)
  while (is.null(setup) && time < 0.002) {
    n <- n * 2
    time <- sample_time(n)
  }

  gc()
  times <- double()
  start <- bench::hires_time()
  # The limit on the total time is for benchmarks with a slow setup.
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
benchmarks <- benchmarks[sample(grep(args[[4]], names(benchmarks)))]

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
