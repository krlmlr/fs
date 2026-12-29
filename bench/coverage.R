# Prints how much of the code the benchmarks run, as a Markdown table:
# Rscript bench/coverage.R

# Each benchmark runs once, while benchmarks.R builds the list.
benchmark <- function(expr, base_r, setup = NULL) {
  env <- new.env(parent = globalenv())
  eval(substitute(setup), env)
  eval(substitute(expr), env)
  NULL
}
code <- c(
  "benchmark <-",
  deparse(benchmark),
  sprintf("source('%s')", normalizePath("bench/benchmarks.R"))
)
coverage <- covr::package_coverage(type = "none", code = code)

# Without the vendored code
coverage <- coverage[!grepl("^src/(bsd|libuv)", covr::display_name(coverage))]

percent <- covr::coverage_to_list(coverage)
cat(
  sprintf("### Code covered by the benchmarks: %.1f%%", percent$totalcoverage),
  "",
  "| File | Covered |",
  "|:--|--:|",
  sprintf("| %s | %.1f%% |", names(percent$filecoverage), percent$filecoverage),
  sep = "\n"
)
