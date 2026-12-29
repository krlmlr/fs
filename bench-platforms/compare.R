# Usage: Rscript compare.R <out.md> <platform=summary.csv>...
#
# Sets the fs / base ratios of several platforms side by side, and flags a case
# where one ratio departs from the median of the others by more than 2.5x.
args <- commandArgs(TRUE)
platforms <- sub("=.*$", "", args[-1])
files <- sub("^[^=]*=", "", args[-1])
d <- do.call(
  rbind,
  Map(
    function(p, f) {
      cbind(platform = p, read.csv(f, colClasses = c(label = "character")))
    },
    platforms,
    files
  )
)
limit <- 2.5
row_md <- function(x) paste0("| ", paste(x, collapse = " | "), " |")
times <- function(x) {
  ifelse(is.na(x), "", ifelse(x < 10, sprintf("%.1fx", x), sprintf("%.0fx", x)))
}

# Listings have a slightly different n where symlinks are missing.
d$size <- ifelse(d$n == 1, "one", "many")
md <- character()
for (l in unique(d$label)) {
  md <- c(
    md,
    paste("## fs / base on each platform, ref", l),
    "",
    row_md(c("Case", "paths", platforms, "departs")),
    row_md(c("---", "---", rep("---:", length(platforms)), "---"))
  )
  x <- d[d$label == l, ]
  key <- unique(x[c("case", "size")])
  for (j in order(key$size, decreasing = FALSE)) {
    y <- x[x$case == key$case[[j]] & x$size == key$size[[j]], ]
    r <- y$ratio[match(platforms, y$platform)]
    if (all(is.na(r))) {
      next
    }
    off <- vapply(
      seq_along(r),
      function(i) {
        rest <- r[-i][!is.na(r[-i])]
        if (is.na(r[[i]]) || !length(rest)) {
          return("")
        }
        q <- r[[i]] / median(rest)
        if (q > limit) {
          sprintf("%s, %.1fx higher", platforms[[i]], q)
        } else if (q < 1 / limit) {
          sprintf("%s, %.1fx lower", platforms[[i]], 1 / q)
        } else {
          ""
        }
      },
      ""
    )
    md <- c(
      md,
      row_md(c(
        key$case[[j]],
        key$size[[j]],
        times(r),
        paste(off[nzchar(off)], collapse = "; ")
      ))
    )
  }
  md <- c(md, "")
}
writeLines(md, args[[1]])
