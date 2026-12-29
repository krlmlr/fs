# Compares the speed of two installed versions of fs, see README.md:
# Rscript bench/run.R --base <lib> --head <lib> [--rounds N] [--filter regex] [--output file.md]

threshold <- 0.05

args <- commandArgs(trailingOnly = TRUE)
opts <- list(rounds = "10", filter = "", output = "")
keys <- sub("^--", "", args[c(TRUE, FALSE)])
opts[keys] <- args[c(FALSE, TRUE)]
rounds <- as.integer(opts$rounds)
stopifnot(
  "Every option needs a value" = length(args) %% 2 == 0,
  "Unknown option" = keys %in% c("base", "head", "rounds", "filter", "output"),
  "`--base` and `--head` are required" = c("base", "head") %in% names(opts),
  "`--rounds` must be at least 2" = rounds >= 2
)
libs <- lapply(opts[c("base", "head")], normalizePath, mustWork = TRUE)

# Measure ---------------------------------------------------------------------

script <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
# Rscript encodes spaces in the path.
script <- gsub("~+~", " ", script, fixed = TRUE)
measure <- function(version, round) {
  out <- tempfile(fileext = ".rds")
  status <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(
      "--vanilla",
      shQuote(file.path(dirname(script), "measure.R")),
      shQuote(file.path(dirname(script), "benchmarks.R")),
      shQuote(libs[[version]]),
      round,
      shQuote(opts$filter),
      version == "head",
      shQuote(out)
    )
  )
  if (status != 0) {
    stop("Measuring the ", version, " version failed")
  }
  readRDS(out)
}

results <- lapply(seq_len(rounds), function(round) {
  message("Round ", round, " of ", rounds)
  versions <- sample(names(libs))
  sapply(versions, measure, round = round, simplify = FALSE)
})

# Compare ---------------------------------------------------------------------

time <- function(x) format(bench::as_bench_time(median(x)))
percent <- function(x) sprintf("%+.1f%%", 100 * (exp(x) - 1))

# One row of the table. A time is missing if the benchmark failed.
compare <- function(name) {
  collect <- function(version, what) {
    vapply(results, function(x) x[[version]][[what]][[name]], double(1))
  }
  base <- collect("base", "fs")
  head <- collect("head", "fs")
  ratio <- log(head / base)
  change <- mean(ratio)
  half_width <- function(level) {
    qt((1 + level) / 2, rounds - 1) * sd(ratio) / sqrt(rounds)
  }
  vs_base_r <- median(head / collect("head", "base_r"))

  mark <- if (anyNA(head)) {
    "❌"
  } else if (anyNA(base)) {
    "🆕"
    # Stricter than the 95% in the table, because there are many benchmarks.
  } else if (abs(change) > max(half_width(0.99), log1p(threshold))) {
    if (change < 0) "🚀" else "🐢"
  } else {
    ""
  }
  c(
    mark = mark,
    name = paste0("`", name, "`"),
    base = if (anyNA(base)) "failed" else time(base),
    head = if (anyNA(head)) "failed" else time(head),
    change = if (!anyNA(ratio)) {
      ci <- percent(change + c(-1, 1) * half_width(0.95))
      sprintf("%s [%s, %s]", percent(change), ci[[1]], ci[[2]])
    } else {
      ""
    },
    base_r = if (is.na(vs_base_r)) "" else sprintf("%.2f", vs_base_r)
  )
}

names <- sort(names(results[[1]]$head$fs))
stopifnot("No benchmark matches the filter" = length(names) > 0)
rows <- t(vapply(names, compare, character(6)))

# Report ----------------------------------------------------------------------

markdown <- function(rows) {
  c(
    "",
    "| | Benchmark | Base | Head | Change [95% CI] | Head / base R |",
    "|:-:|:--|--:|--:|--:|--:|",
    paste("|", apply(rows, 1, paste, collapse = " | "), "|")
  )
}

mark <- rows[, "mark"]
report <- c(
  "### Benchmarks",
  "",
  sprintf(
    "🚀 %d faster, 🐢 %d slower, 🆕 %d new, ❌ %d failed, %d without a clear change.",
    sum(mark == "🚀"),
    sum(mark == "🐢"),
    sum(mark == "🆕"),
    sum(mark == "❌"),
    sum(mark == "")
  ),
  if (any(mark != "")) markdown(rows[mark != "", , drop = FALSE]),
  if (any(mark == "")) {
    c(
      "",
      "<details><summary>No clear change</summary>",
      markdown(rows[mark == "", , drop = FALSE]),
      "",
      "</details>"
    )
  }
)
writeLines(report, if (nzchar(opts$output)) opts$output else stdout())

if (any(mark == "❌")) {
  stop("Failed on head, see above: ", toString(names[mark == "❌"]))
}
