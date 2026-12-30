#' Print contents of directories in a tree-like format
#'
#' @param path A path to print the tree from
#' @inheritParams dir_ls
#' @inheritDotParams dir_ls -recursive
#'
#' @export
dir_tree <- function(path = ".", recurse = TRUE, ...) {
  files <- dir_ls(path, recurse = recurse, ...)
  dd <- setdiff(ancestor_dirs(path_dir(files)), path)
  files <- unique(c(files, dd))

  cat(colourise_fs_path(path), "\n", sep = "")

  # A root directory is its own parent, but not one of its own entries
  dirs <- path_dir(files)
  entries <- which(files != dirs)
  by_dir <- split(entries, dirs[entries])

  # For each file, the position of its entries in `by_dir`
  children <- match(files, names(by_dir))
  labels <- tree_labels(files)

  ch <- box_chars()
  leaf <- pc(ch$j, ch$h, ch$h, " ")
  last_leaf <- pc(ch$l, ch$h, ch$h, " ")
  bar <- pc(ch$v, "   ")

  print_leafs <- function(leafs, indent) {
    n <- length(leafs)
    if (n == 0) {
      return()
    }
    lines <- paste0(
      indent,
      rep(c(leaf, last_leaf), c(n - 1, 1)),
      labels[leafs],
      "\n"
    )

    # Print everything up to a directory at once, then the directory
    printed <- 0
    for (i in which(!is.na(children[leafs]))) {
      cat(lines[seq(printed + 1, i)], sep = "")
      printed <- i
      print_leafs(
        by_dir[[children[[leafs[[i]]]]]],
        paste0(indent, if (i == n) "    " else bar)
      )
    }
    if (printed < n) {
      cat(lines[seq(printed + 1, n)], sep = "")
    }
  }

  print_leafs(by_dir[[path_expand(path)]], "")

  invisible(files)
}

# All ancestors of tidy paths, including the paths themselves, from the top down
ancestor_dirs <- function(path) {
  path <- unique(path)
  if (!any(grepl("/", path, fixed = TRUE, useBytes = TRUE))) {
    return(path)
  }

  # The slash of a bare drive is not part of its name, see `path_split()`
  # `$` would also match before a trailing newline
  path <- unique(sub("(?<=.)/\\z", "", path, perl = TRUE))

  # The leading slashes of absolute and UNC paths do not separate directories
  ends <- gregexpr("(?<!^)(?<!^/)/", path, perl = TRUE)
  ends <- lapply(ends, function(x) x[x > 0] - 1L)
  is_abs <- grepl("^/[^/]", path)
  ends[is_abs] <- lapply(ends[is_abs], function(x) c(1L, x))

  id <- rep(seq_along(path), lengths(ends) + 1L)
  ends <- unlist(Map(c, ends, nchar(path, keepNA = FALSE)))
  unique(substring(path[id], 1L, ends))
}

# File names in the colours of their paths
tree_labels <- function(path) {
  labels <- path_file(path)
  codes <- colour_codes(path)
  if (is.null(codes) && has_color()) {
    # A file that cannot be accessed must not cost the others their colours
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
  if (!("knitr" %in% loadedNamespaces())) {
    return(FALSE)
  }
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
