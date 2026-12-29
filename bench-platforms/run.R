# Usage: Rscript run.R <outdir> <n> <rounds> <label=lib>...
#
# Runs cases.R in a fresh process per ref and round, with the refs interleaved,
# and writes raw.csv, env.txt, summary.csv and summary.md to <outdir>.
args <- commandArgs(TRUE)
outdir <- args[[1]]
n <- as.integer(args[[2]])
rounds <- as.integer(args[[3]])
refs <- args[-(1:3)]
labels <- sub("=.*$", "", refs)
libs <- normalizePath(sub("^[^=]*=", "", refs))
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
self <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
cases <- file.path(dirname(normalizePath(self)), "cases.R")
rscript <- file.path(R.home("bin"), "Rscript")

# Seconds until a process is stopped; what it has measured by then counts.
limit <- 300
parts <- character()
failed <- character()
for (r in seq_len(rounds)) {
  for (i in (seq_along(refs) + r - 2L) %% length(refs) + 1L) {
    part <- tempfile(fileext = ".csv")
    cat(sprintf("== %s, round %d\n", labels[[i]], r))
    flush(stdout())
    status <- suppressWarnings(system2(
      rscript,
      shQuote(c(cases, libs[[i]], labels[[i]], r, part, n)),
      timeout = limit
    ))
    if (file.exists(part)) {
      parts <- c(parts, part)
    }
    if (status != 0) {
      failed <- c(
        failed,
        sprintf("%s, round %d (status %d)", labels[[i]], r, status)
      )
    }
  }
}
if (!length(parts)) {
  stop("No benchmark process finished")
}
raw <- do.call(
  rbind,
  lapply(
    parts,
    read.csv,
    colClasses = c(label = "character", reason = "character")
  )
)
raw$reason[is.na(raw$reason)] <- ""
write.csv(raw, file.path(outdir, "raw.csv"), row.names = FALSE)

# Environment --------------------------------------------------------------
run <- function(cmd, ...) {
  if (!nzchar(Sys.which(cmd))) {
    return(character())
  }
  out <- suppressWarnings(tryCatch(
    system2(cmd, c(...), stdout = TRUE, stderr = FALSE),
    error = function(e) character()
  ))
  trimws(out[nzchar(out)])
}
sysname <- Sys.info()[["sysname"]]
cpu <- switch(
  sysname,
  Linux = unique(sub(
    ".*: ",
    "",
    grep("^model name", readLines("/proc/cpuinfo"), value = TRUE)
  )),
  Darwin = run("sysctl", "-n", "machdep.cpu.brand_string"),
  Sys.getenv("PROCESSOR_IDENTIFIER")
)
tmp <- normalizePath(tempdir(), winslash = "/")
fs_type <- switch(
  sysname,
  Linux = run("stat", "-f", "-c", "%T", shQuote(tmp)),
  Darwin = {
    dev <- sub(" .*", "", tail(run("df", shQuote(tmp)), 1))
    grep(paste0("^", dev, " "), run("mount"), value = TRUE)
  },
  Windows = run(
    "fsutil",
    "fsinfo",
    "volumeinfo",
    paste0(substr(tmp, 1, 2), "\\")
  )
)
if (sysname == "Windows") {
  fs_type <- grep("File System Name|NTFS|ReFS", fs_type, value = TRUE)
}

# The version cannot be read from a statically linked library, so list what the
# build could have used, next to the libraries that fs loads dynamically.
rtools <- Sys.getenv(grep(
  "^RTOOLS[0-9]+.*_HOME$",
  names(Sys.getenv()),
  value = TRUE
))
headers <- c(
  "/usr/include/uv/version.h",
  "/usr/local/include/uv/version.h",
  "/opt/homebrew/include/uv/version.h",
  "/opt/R/arm64/include/uv/version.h",
  Sys.glob(file.path(
    c(rtools, "C:/rtools45", "C:/rtools44"),
    "*.static.posix",
    "include",
    "uv",
    "version.h"
  ))
)
headers <- unique(headers[file.exists(headers)])
version <- vapply(
  headers,
  function(h) {
    x <- readLines(h)
    part <- function(p) {
      sub(
        "^.*\\s",
        "",
        trimws(grep(paste0("define UV_VERSION_", p, "\\s"), x, value = TRUE))
      )
    }
    paste(part("MAJOR"), part("MINOR"), part("PATCH"), sep = ".")
  },
  ""
)
linkage <- function(lib) {
  so <- list.files(
    file.path(lib, "fs", "libs"),
    "\\.(so|dll)$",
    recursive = TRUE,
    full.names = TRUE
  )
  if (!length(so)) {
    return("no shared library found")
  }
  out <- switch(
    sysname,
    Linux = run("ldd", shQuote(so[[1]])),
    Darwin = run("otool", "-L", shQuote(so[[1]])),
    grep("DLL Name", run("objdump", "-p", shQuote(so[[1]])), value = TRUE)
  )
  if (!length(out)) {
    return("unknown, no tool to list the libraries")
  }
  uv <- grep("uv", out[!grepl(":$", out)], value = TRUE)
  if (length(uv)) paste("dynamic:", paste(uv, collapse = "; ")) else "static"
}
one_line <- function(x) {
  if (length(x)) paste(unique(x), collapse = "; ") else "unknown"
}
collate <- Sys.getlocale("LC_COLLATE")
env <- c(
  paste("R:", R.version.string),
  paste("Platform:", R.version$platform),
  paste("OS:", utils::sessionInfo()$running),
  paste("CPU:", one_line(cpu)),
  paste("Cores:", parallel::detectCores()),
  paste("Temporary directory:", tmp),
  paste("File system:", one_line(fs_type)),
  paste("Collation:", collate),
  paste(
    "libuv from pkg-config:",
    one_line(run("pkg-config", "--modversion", "libuv"))
  ),
  paste(
    "libuv headers:",
    if (length(headers)) {
      paste0(version, " (", headers, ")", collapse = "; ")
    } else {
      "none found"
    }
  ),
  if (nzchar(Sys.getenv("FS_BENCH_LIBUV"))) {
    paste("libuv from the build:", Sys.getenv("FS_BENCH_LIBUV"))
  },
  sprintf("libuv linkage of %s: %s", labels, vapply(libs, linkage, "")),
  sprintf(
    "fs version of %s: %s",
    labels,
    vapply(libs, function(l) as.character(packageVersion("fs", l)), "")
  )
)
writeLines(env, file.path(outdir, "env.txt"))

# Summary ------------------------------------------------------------------
key <- unique(raw[c("case", "n")])
ok <- raw[raw$status == "ok", ]
med <- function(d) if (nrow(d)) median(d$seconds) * 1000 else NA_real_
rows <- list()
for (j in seq_len(nrow(key))) {
  for (l in labels) {
    d <- ok[ok$case == key$case[[j]] & ok$n == key$n[[j]] & ok$label == l, ]
    f <- d[d$impl == "fs", ]
    b <- d[d$impl == "base", ]
    # Ratios are formed within a round, where the times lie close together.
    per_round <- function(x, y) {
      r <- vapply(
        unique(d$round),
        function(r) med(x[x$round == r, ]) / med(y[y$round == r, ]),
        0
      )
      r[!is.na(r)]
    }
    middle <- function(x) if (length(x)) median(x) else NA_real_
    by_round <- per_round(f, b)
    first <- ok[
      ok$case == key$case[[j]] &
        ok$n == key$n[[j]] &
        ok$label == labels[[1]] &
        ok$impl == "fs",
    ]
    iqr <- if (nrow(f)) {
      quantile(f$seconds, c(0.25, 0.75), names = FALSE) * 1000
    } else {
      c(NA, NA)
    }
    rows[[length(rows) + 1L]] <- data.frame(
      label = l,
      case = key$case[[j]],
      n = key$n[[j]],
      fs_ms = med(f),
      fs_q1 = iqr[[1]],
      fs_q3 = iqr[[2]],
      base_ms = med(b),
      call_ms = med(d[d$impl == "call", ]),
      ratio = middle(by_round),
      ratio_min = if (length(by_round)) min(by_round) else NA,
      ratio_max = if (length(by_round)) max(by_round) else NA,
      call_ratio = middle(per_round(d[d$impl == "call", ], b)),
      vs_first = middle(per_round(f, first))
    )
  }
}
s <- do.call(rbind, rows)
write.csv(s, file.path(outdir, "summary.csv"), row.names = FALSE)

num <- function(x) {
  ifelse(is.na(x), "", ifelse(x < 0.1, sprintf("%.4f", x), sprintf("%.2f", x)))
}
times <- function(x) {
  ifelse(is.na(x), "", ifelse(x < 10, sprintf("%.1fx", x), sprintf("%.0fx", x)))
}
table_md <- function(d) {
  head <- c(
    "Case",
    "n",
    "base ms",
    "fs ms",
    "fs IQR",
    "fs / base",
    "range over rounds",
    ".Call ms",
    ".Call / base"
  )
  body <- cbind(
    d$case,
    d$n,
    num(d$base_ms),
    num(d$fs_ms),
    ifelse(is.na(d$fs_ms), "", paste(num(d$fs_q1), "to", num(d$fs_q3))),
    times(d$ratio),
    ifelse(
      is.na(d$ratio),
      "",
      paste(times(d$ratio_min), "to", times(d$ratio_max))
    ),
    num(d$call_ms),
    times(d$call_ratio)
  )
  c(
    row_md(head),
    row_md(c("---", rep("---:", length(head) - 1L))),
    apply(body, 1, row_md)
  )
}
row_md <- function(x) paste0("| ", paste(x, collapse = " | "), " |")

md <- c(
  "## Environment",
  "",
  paste("-", env),
  "",
  sprintf(
    "Medians of %d rounds, one fresh process per ref and round. Each ratio is formed within a round, and the median over the rounds is shown.",
    rounds
  ),
  ""
)
if (length(failed)) {
  md <- c(md, paste("**Incomplete process:**", failed), "")
}
if (length(labels) > 1) {
  md <- c(
    md,
    "## Refs side by side, fs / base",
    "",
    row_md(c("Case", "n", labels, paste(labels[-1], "/", labels[[1]]))),
    row_md(c("---", rep("---:", 2L * length(labels))))
  )
  for (j in seq_len(nrow(key))) {
    d <- s[s$case == key$case[[j]] & s$n == key$n[[j]], ]
    if (all(is.na(d$fs_ms))) {
      next
    }
    vs <- ifelse(is.na(d$vs_first), "", sprintf("%.2f", d$vs_first))
    md <- c(md, row_md(c(key$case[[j]], key$n[[j]], times(d$ratio), vs[-1])))
  }
  md <- c(md, "")
}
for (l in labels) {
  d <- s[
    s$label == l & !(is.na(s$fs_ms) & is.na(s$base_ms) & is.na(s$call_ms)),
  ]
  md <- c(
    md,
    paste("## Ref", l),
    "",
    "### Many paths",
    "",
    table_md(d[d$n != 1, ]),
    "",
    "### One path",
    "",
    table_md(d[d$n == 1, ]),
    ""
  )
}
if (nzchar(Sys.getenv("FS_BENCH_ONLY"))) {
  # A focused run shows each round, to tell a real change from a noisy one.
  md <- c(
    md,
    "## Median ms in each round",
    "",
    row_md(c("Case", "n", "impl", "ref", seq_len(rounds))),
    row_md(c("---", "---:", "---", "---", rep("---:", rounds)))
  )
  for (j in seq_len(nrow(key))) {
    for (i in c("fs", "call", "base")) {
      for (l in labels) {
        d <- ok[
          ok$case == key$case[[j]] &
            ok$n == key$n[[j]] &
            ok$impl == i &
            ok$label == l,
        ]
        if (!nrow(d)) {
          next
        }
        by <- vapply(seq_len(rounds), function(r) med(d[d$round == r, ]), 0)
        md <- c(md, row_md(c(key$case[[j]], key$n[[j]], i, l, num(by))))
      }
    }
  }
  md <- c(md, "")
}
bad <- unique(raw[
  raw$status != "ok",
  c("label", "case", "n", "impl", "status", "reason")
])
md <- c(
  md,
  "## Skipped and failed",
  "",
  if (nrow(bad)) {
    sprintf(
      "- %s, n = %d, `%s`, %s: %s: %s",
      bad$case,
      bad$n,
      bad$impl,
      bad$label,
      bad$status,
      bad$reason
    )
  } else {
    "None."
  }
)
writeLines(md, file.path(outdir, "summary.md"))
if (length(failed)) {
  stop("Incomplete processes: ", paste(failed, collapse = "; "))
}
