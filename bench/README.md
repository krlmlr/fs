# Continuous benchmarks

The workflow `benchmark.yaml` measures every pull request against its own base branch, also if that is the branch of another pull request.
It posts the result as a comment that later runs update, or only in the job summary for pull requests from forks.
A slowdown never fails the job, a benchmark that fails on the head does.

## Run locally

Needs the bench and crayon packages, and both versions of fs installed in libraries of their own:

```sh
git worktree add ../fs-base main
mkdir -p ../lib-base ../lib-head
R CMD INSTALL --library=../lib-base ../fs-base
R CMD INSTALL --library=../lib-head .
Rscript bench/run.R --base ../lib-base --head ../lib-head --rounds 5 --filter dir_ls
```

`--output file.md` writes the table to a file.
Pass the same library twice to see how noisy the machine is.

## Add a benchmark

Add an entry to the list in `benchmarks.R`:

```r
"file_delete()" = benchmark(
  file_delete(new),
  base_r = unlink(new),
  setup = file.create(new <- tempfile())
)
```

`base_r` is optional, it is the equivalent in base R.
`setup` is optional, it runs before every iteration and is not timed.
Without it, the expression runs many times in a row, so it must be repeatable.
Fixtures that all benchmarks share are at the top of the file; create them with base R.

The benchmarks should run as much of the package's code as is practical.
`Rscript bench/coverage.R` prints the share per file, it needs the covr package.
The workflow adds this table to the job summary.

## Read the table

- Each round measures both versions in new R processes, in random order. Base and Head are medians over the rounds.
- Change is the mean relative change in time over the rounds, with its 95% confidence interval. Negative is faster.
- 🚀 faster or 🐢 slower: the change is more than 5%, and even a 99% interval excludes zero. With 95%, about one in 20 unchanged benchmarks would be marked.
- 🆕 The benchmark fails on the base, usually because the function or argument is new.
- ❌ The benchmark fails on the head, the log has the error.
- Head / base R is the ratio of the times, below 1 fs is faster than base R.
