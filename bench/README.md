# Benchmarks against base R

`bench.R` times each fs function next to the base R function that does the same work.
It needs the bench package, and it is not part of the built package.

```sh
R CMD INSTALL --library=/tmp/lib .
Rscript bench/bench.R /tmp/lib 5000
```

The columns are the median time of fs in ms, the median time of base in ms, and their ratio.
A run takes about 15 seconds.
Run it on an otherwise idle machine and compare the ratios, because the times vary with the hardware.
"Same work" is approximate: fs returns names and tidied UTF-8 paths, and `path_rel()` and `file_info()` have no exact base counterpart.

## Baseline

`baseline.txt` holds the output at commit 1d60cae for 5000 files, with R 4.5.3 on Linux with ext4 and the system libuv 1.48.0.

## Effect of the libuv version

The version of libuv does not matter for these timings.
A build with the bundled libuv 1.52.0 (`baseline-libuv-1.52.0.txt`) agrees with the system libuv 1.48.0 within noise,
so the gaps to base R come from the R and C++ code in this package.
