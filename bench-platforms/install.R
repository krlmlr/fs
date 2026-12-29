# Usage: Rscript install.R <libs dir>
# Installs every ref of refs.txt into its own library, and writes <libs dir>/labels.txt with "label=lib" lines.
args <- commandArgs(TRUE)
libs <- normalizePath(args[1], "/", mustWork = FALSE)
dir.create(libs, recursive = TRUE, showWarnings = FALSE)
lines <- trimws(sub("#.*", "", readLines("bench-platforms/refs.txt")))
refs <- do.call(rbind, strsplit(lines[nzchar(lines)], "[[:space:]]+"))
git <- function(...) {
  out <- system2("git", c(...), stdout = TRUE)
  if (!is.null(attr(out, "status"))) {
    stop("git ", paste(..., collapse = " "), " failed")
  }
  out
}
labels <- info <- character()
for (i in seq_len(nrow(refs))) {
  label <- refs[i, 1]
  ref <- refs[i, 2]
  cat("::group::install ", label, " (", ref, ")\n", sep = "")
  git("fetch", "-q", "--depth=1", "origin", ref)
  sha <- git("rev-parse", "FETCH_HEAD")
  src <- file.path(dirname(libs), paste0("src-", label))
  git("worktree", "add", "-f", "--detach", shQuote(src), sha)
  lib <- file.path(libs, label)
  dir.create(lib, showWarnings = FALSE)
  log <- file.path(libs, paste0("install-", label, ".log"))
  status <- system2(
    file.path(R.home("bin"), "R"),
    c(
      "CMD",
      "INSTALL",
      "--no-docs",
      "--no-test-load",
      paste0("--library=", shQuote(lib)),
      shQuote(src)
    ),
    stdout = log,
    stderr = log
  )
  writeLines(readLines(log, warn = FALSE))
  cat("::endgroup::\n")
  if (status != 0 || !dir.exists(file.path(lib, "fs"))) {
    # One ref that does not build must not cost the numbers of the others.
    cat("::error::", label, " (", ref, ") did not install\n", sep = "")
    info <- c(info, sprintf("%s: %s at %s DID NOT INSTALL", label, ref, sha))
    next
  }
  info <- c(info, sprintf("%s: %s at %s", label, ref, sha))
  labels <- c(labels, paste0(label, "=", lib))
}
if (length(labels) == 0) {
  stop("no ref installed")
}
writeLines(info, file.path(libs, "refs-info.txt"))
writeLines(labels, file.path(libs, "labels.txt"))
