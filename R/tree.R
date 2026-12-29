#' Print contents of directories in a tree-like format
#'
#' @param path A path to print the tree from
#' @inheritParams dir_ls
#' @inheritDotParams dir_ls -recursive
#'
#' @export
dir_tree <- function(path = ".", recurse = TRUE, ...) {
  files <- dir_ls(path, recurse = recurse, ...)
  dirs <- setdiff(ancestor_dirs(path_dir(files)), path)
  files <- unique(c(files, dirs))

  cat(colourise_fs_path(path), "\n", sep = "")

  # "." and "/" are their own parent directory, but not one of their entries
  dirs <- path_dir(files)
  entries <- which(files != dirs)
  by_dir <- split(entries, dirs[entries])

  # The entries of each file by position, those of `path` come last
  children <- c(
    by_dir[match(files, names(by_dir))],
    list(by_dir[[path_expand(path)]])
  )
  labels <- tree_labels(files)

  ch <- box_chars()
  leaf <- pc(ch$j, ch$h, ch$h, " ")
  last_leaf <- pc(ch$l, ch$h, ch$h, " ")
  bar <- pc(ch$v, "   ")

  # `following` links each file to the one printed after it.
  # The loop avoids deep recursion for deeply nested directories.
  i <- length(children)
  following <- rep(NA_integer_, i)
  lines <- indent <- rep("", i)

  while (!is.na(i)) {
    cat(lines[[i]])

    x <- children[[i]]
    n <- length(x)
    if (n > 0) {
      is_last <- seq_len(n) == n
      lines[x] <- paste0(
        indent[[i]],
        ifelse(is_last, last_leaf, leaf),
        labels[x],
        "\n"
      )
      indent[x] <- paste0(indent[[i]], ifelse(is_last, "    ", bar))

      # Insert the entries between the directory and the file after it
      following[x] <- c(x[-1], following[[i]])
      following[[i]] <- x[[1]]
    }
    i <- following[[i]]
  }

  invisible(files)
}

# All ancestors of tidy paths, including the paths themselves, from the top down
ancestor_dirs <- function(path) {
  join <- function(x, y) paste0(x, if (x != "/") "/", y)
  dirs <- lapply(path_split(unique(path)), function(parts) {
    Reduce(join, parts, accumulate = TRUE)
  })
  unique(unlist(dirs))
}

# File names in the colors of their paths
tree_labels <- function(path) {
  labels <- path_file(path)
  codes <- colour_codes(path)
  if (is.null(codes) && has_color()) {
    # A file that cannot be accessed must not cost the others their colors
    codes <- vapply(
      path,
      function(x) colour_codes(x) %||% NA_character_,
      character(1)
    )
  }
  if (is.null(codes)) labels else add_colour(labels, codes)
}

pc <- function(...) {
  paste0(..., collapse = "")
}

# These are derived from https://github.com/r-lib/cli/blob/e9acc82b0d20fa5c64dd529400b622c0338374ed/R/tree.R#L111
box_chars <- function() {
  if (is_utf8_output()) {
    list(
      "h" = "\u2500", # horizontal
      "v" = "\u2502", # vertical
      "l" = "\u2514",
      "j" = "\u251C"
    )
  } else {
    list(
      "h" = "-", # horizontal
      "v" = "|", # vertical
      "l" = "\\",
      "j" = "+"
    )
  }
}

is_latex_output <- function() {
  if (!("knitr" %in% loadedNamespaces())) return(FALSE)
  get("is_latex_output", asNamespace("knitr"))()
}

is_utf8_output <- function() {
  opt <- getOption("cli.unicode", NULL)
  if (!is.null(opt)) {
    isTRUE(opt)
  } else {
    l10n_info()$`UTF-8` && !is_latex_output()
  }
}
