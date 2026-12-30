describe("path", {
  it("returns paths UTF-8 encoded", {
    skip_on_os("solaris")
    expect_equal(Encoding(path("föö")), "UTF-8")
  })

  it("returns paths UTF-8 encoded", {
    skip_on_os("solaris")
    expect_equal(Encoding(path("\U4F60\U597D.R")), "UTF-8")
  })

  it("returns empty strings for empty inputs", {
    expect_equal(path(""), fs_path(""))
    expect_equal(path(character()), fs_path(character()))
    expect_equal(path("foo", character(), "bar"), fs_path(character()))
  })

  it("propagates NA strings", {
    expect_equal(path(NA_character_), fs_path(NA_character_))
    expect_equal(path("foo", NA_character_), fs_path(NA_character_))
    expect_equal(
      path(c("foo", "bar"), c("baz", NA_character_)),
      fs_path(c("foo/baz", NA_character_))
    )
  })

  it("appends a ext if provided", {
    expect_equal(path("foo", ext = "bar"), fs_path("foo.bar"))
    expect_equal(
      path(c("foo", "baz"), ext = "bar"),
      fs_path(c("foo.bar", "baz.bar"))
    )
    expect_equal(
      path(c("foo", "baz", NA_character_), ext = "bar"),
      fs_path(c("foo.bar", "baz.bar", NA_character_))
    )
  })

  it("does not double paths", {
    expect_equal(path("/", "foo"), fs_path("/foo"))
    expect_equal(path("\\", "foo"), fs_path("/foo"))
    expect_equal(path("", "foo"), fs_path("/foo"))
    expect_equal(path("foo/", "bar"), fs_path("foo/bar"))
    expect_equal(path("foo\\", "bar"), fs_path("foo/bar"))
    expect_equal(path("foo//", "bar"), fs_path("foo/bar"))

    # This could be a UNC path, so we keep the doubled path.
    expect_equal(path("//", "foo"), fs_path("//foo"))
  })

  it("errors on paths which are too long", {
    expect_snapshot(
      error = TRUE,
      {
        path(paste(rep("a", 100000), collapse = ""))
        do.call(path, as.list(rep("a", 100000)))
      },
      transform = transform_path_max
    )
  })

  it("follows recycling rules", {
    expect_equal(path("foo", character()), fs_path(character()))
    expect_equal(path("foo", "bar"), fs_path("foo/bar"))
    expect_equal(
      path("foo", c("bar", "baz")),
      fs_path(c("foo/bar", "foo/baz"))
    )
    expect_equal(
      path(c("foo", "qux"), c("bar", "baz")),
      fs_path(c("foo/bar", "qux/baz"))
    )

    expect_error(
      path(c("foo", "qux", "foo2"), c("bar", "baz")),
      "Arguments must have consistent lengths",
      class = "invalid_argument"
    )

    expect_equal(path(ext = character()), fs_path(character()))
    expect_equal(path("foo", ext = character()), fs_path(character()))
    expect_equal(path("foo", ext = "bar"), fs_path("foo.bar"))
    expect_equal(
      path("foo", ext = c("bar", "baz")),
      fs_path(c("foo.bar", "foo.baz"))
    )
    expect_equal(
      path(c("foo", "qux"), ext = c("bar", "baz")),
      fs_path(c("foo.bar", "qux.baz"))
    )

    expect_error(
      path(c("foo", "qux", "foo2"), ext = c("bar", "baz")),
      "Arguments must have consistent lengths",
      class = "invalid_argument"
    )
  })

  it("only recycles single values, also next to empty arguments", {
    expect_equal(path("a", NULL), fs_path(character()))
    expect_equal(path(c("a", "b"), NULL, "c"), fs_path(character()))
    expect_error(
      path(c("a", "b"), NULL, c("c", "d", "e")),
      "Arguments must have consistent lengths",
      class = "invalid_argument"
    )
    expect_error(
      path(character(), "a", ext = c("b", "c", "d"), c("e", "f")),
      "Arguments must have consistent lengths",
      class = "invalid_argument"
    )
  })
})

describe("path_wd", {
  it("returns an absolute path from the working directory", {
    x <- path_wd()
    expect_true(is_absolute_path(x))

    expect_equal(x, path(getwd()))
  })
})

describe("path_real", {
  it("keeps missing values", {
    with_dir_tree("foo", {
      expect_equal(
        path_real(c("foo", NA)),
        fs_path(c(path_real("foo"), NA))
      )
      expect_equal(path_real(NA), fs_path(NA_character_))
      expect_equal(path_real(character()), fs_path(character()))
    })
  })

  it("returns the real path for symbolic links", {
    with_dir_tree(list("foo/bar" = "test"), {
      link_create(path_real("foo"), "foo2")
      expect_equal(path_real("foo2"), path_real("foo"))
    })
  })

  it("works with indirect symlinks", {
    skip_on_os("windows")

    with_dir_tree("foo", {
      wd <- path_wd()
      link_create(path("..", path_file(wd)), "self")
      link_create("self", "link")
      expect_equal(path_real("link"), wd)
    })
  })

  it("works with parent symlinks", {
    skip_on_os("windows")

    # If there are symlinks in the parents of relative paths we need to resolve
    # them.
    # e.g. working directory is /usr/doc with 'doc' being a symlink to
    # /usr/share/doc. If we call `path_real("a")` we should return
    # /usr/share/doc/a.
    with_dir_tree("y", {
      wd <- path_wd()
      link_create("y", "k")
      withr::with_dir("k", {
        file_create("a")
        expect_equal(path_real("a"), path(wd, "/y/a"))
        unlink("a")
      })
    })
  })

  it("resolves paths before normalizing", {
    skip_on_os("windows")

    # if we have the following hierarchy: a/k/y
    # and a symbolic link 'link-y' pointing to 'y' in directory 'a',
    # then `path_real("link-y/..")` should return 'k', not 'a'.
    with_dir_tree("a/k/y", {
      link_create("a/k/y", "link-y")

      expect_equal(path_real("link-y/.."), path_real("a/k"))
    })
  })

  it("resolves paths before normalizing", {
    skip_on_os("windows")

    # if we have the following hierarchy: a/k/y
    # and a symbolic link 'link-y' pointing to 'y' in directory 'a',
    # then `path_real("link-y/..")` should return 'k', not 'a'.
    with_dir_tree("k", {
      wd <- path_wd()
      link_create(wd, "link")

      withr::with_dir(path_dir(wd), {
        base <- path_file(wd)
        expect_equal(path_real(path(base, "link")), wd)
        expect_equal(path_real(path(base, "link/k")), path(wd, "k"))
      })
    })
  })

  it("propagates NAs", {
    with_dir_tree(list("foo/bar" = "test"), {
      link_create(path_real("foo"), fs_path("foo2"))
      expect_equal(path_real(NA_character_), fs_path(NA_character_))
      expect_equal(
        path_real(c("foo2", NA_character_)),
        fs_path(c(path_real("foo"), NA_character_))
      )
    })
  })

  it("converts inputs to character if required", {
    with_dir_tree(list("foo/bar" = "test"), {
      link_create(path_real("foo"), "2")
      expect_equal(path_real(NA), fs_path(NA_character_)) ## NA (logical) coerced to NA_character_
      expect_equal(path_real(2), path_real("2"))
    })
  })
})

describe("path_split", {
  it("returns the path split", {
    expect_equal(path_split("foo/bar")[[1]], c("foo", "bar"))
    expect_equal(
      path_split(c("foo/bar", "foo/baz")),
      list(c("foo", "bar"), c("foo", "baz"))
    )
  })

  it("does not split the root path", {
    expect_equal(path_split("/usr/bin")[[1]], c("/", "usr", "bin"))
    expect_equal(path_split("c:/usr/bin")[[1]], c("C:", "usr", "bin"))
    expect_equal(path_split("X:/usr/bin")[[1]], c("X:", "usr", "bin"))
    expect_equal(
      path_split("//server/usr/bin")[[1]],
      c("//server", "usr", "bin")
    )
    expect_equal(
      path_split("\\\\server\\usr\\bin")[[1]],
      c("//server", "usr", "bin")
    )
  })
})

describe("path_tidy", {
  it("does not expand ~", {
    expect_equal(path_tidy("~/foo"), fs_path("~/foo"))
    expect_equal(path_tidy("~/foo/"), fs_path("~/foo"))
    expect_equal(path_tidy("~//foo"), fs_path("~/foo"))
    expect_equal(path_tidy("~//foo"), fs_path("~/foo"))
    expect_equal(path_tidy("~\\foo\\"), fs_path("~/foo"))
  })

  it("always uses / for delimiting, never multiple / or trailing /", {
    expect_equal(path_tidy("foo/bar/baz"), fs_path("foo/bar/baz"))
    expect_equal(path_tidy("foo/bar/baz/"), fs_path("foo/bar/baz"))
    expect_equal(path_tidy("foo//bar//baz"), fs_path("foo/bar/baz"))
    expect_equal(path_tidy("foo//bar//baz//"), fs_path("foo/bar/baz"))
    expect_equal(path_tidy("foo\\bar\\baz"), fs_path("foo/bar/baz"))
    expect_equal(path_tidy("foo\\\\bar\\\\baz"), fs_path("foo/bar/baz"))
    expect_equal(path_tidy("//foo\\\\bar\\\\baz"), fs_path("//foo/bar/baz"))
    expect_equal(path_tidy("foo\\\\bar\\\\baz\\"), fs_path("foo/bar/baz"))
    expect_equal(path_tidy("foo\\\\bar\\\\baz\\\\"), fs_path("foo/bar/baz"))
  })

  it("always capitalizes and appends windows root paths with /", {
    expect_equal(path_tidy("C:"), fs_path("C:/"))
    expect_equal(path_tidy("c:"), fs_path("C:/"))
    expect_equal(path_tidy("X:"), fs_path("X:/"))
    expect_equal(path_tidy("x:"), fs_path("X:/"))
    expect_equal(path_tidy("c:/"), fs_path("C:/"))
    expect_equal(path_tidy("c://"), fs_path("C:/"))
    expect_equal(path_tidy("c:\\"), fs_path("C:/"))
    expect_equal(path_tidy("c:\\\\"), fs_path("C:/"))
  })

  it("passes NA along", {
    expect_equal(path_tidy(NA_character_), fs_path(NA_character_))
    expect_equal(
      path_tidy(c("foo/bar", NA_character_)),
      fs_path(c("foo/bar", NA_character_))
    )
  })

  it("works for non-UTF8 path", {
    x <- "folder//fa\xE7ile.txt/"
    Encoding(x) <- "latin1"
    out <- fs::path_tidy(x)
    expect_equal(Encoding(out), "UTF-8")
    expect_equal(out, fs_path("folder/façile.txt"))
  })

  it("converts inputs to character if required", {
    expect_equal(
      path_tidy(c("foo/bar", NA)),
      fs_path(c("foo/bar", NA_character_))
    )
    expect_equal(path_tidy(1), fs_path("1"))
  })

  it("drops all other attributes", {
    x <- structure(
      matrix("a//b", dimnames = list("row", "col")),
      class = c("fs_path", "character"),
      extra = "foo"
    )
    y <- structure(c(name = "a//b"), class = c("fs_path", "character"))
    before <- attributes(x)

    expect_identical(path_tidy(x), fs_path("a/b"))
    expect_identical(path_tidy(y), fs_path("a/b"))
    expect_identical(path(x, y), fs_path("a/b/a/b"))
    expect_identical(attributes(x), before)
  })

  it("uses the as.character() method of other classes", {
    # Also for classes derived from `fs_path`
    x <- factor("a//b")
    class(x) <- c("factor", "fs_path", "character")

    expect_identical(path_tidy(x), fs_path("a/b"))
    expect_identical(path("c", x), fs_path("c/a/b"))
    expect_identical(path_tidy(factor("a//b")), fs_path("a/b"))
    expect_identical(path(factor("a//b")), fs_path("a/b"))
  })
})

describe("path_temp", {
  it("returned tidies tempdir()", {
    expect_equal(path_temp(), path_tidy(tempdir()))
  })
})

describe("path_ext", {
  it("returns 0 length outputs for 0 length inputs", {
    expect_equal(path_ext(character()), character())
  })

  it("returns the path extension, or \"\" if one does not exist", {
    expect_equal(path_ext("foo.bar"), "bar")
    expect_equal(path_ext("foo.boo.bar"), "bar")
    expect_equal(path_ext("foo.boo.biff.bar"), "bar")
    expect_equal(path_ext(".csh.rc"), "rc")
    expect_equal(path_ext("nodots"), "")
    expect_equal(path_ext(".cshrc"), "")
    expect_equal(path_ext("...manydots"), "")
    expect_equal(path_ext("...manydots.ext"), "ext")
    expect_equal(path_ext("manydots..."), "")
    expect_equal(path_ext("manydots...ext"), "ext")
    expect_equal(path_ext("."), "")
    expect_equal(path_ext(".."), "")
    expect_equal(path_ext("........"), "")
    expect_equal(path_ext(""), "")
    expect_equal(path_ext(".bar"), "")
    expect_equal(path_ext("foo/.bar"), "")
    expect_equal(path_ext(c("foo.bar", NA_character_)), c("bar", NA_character_))
    expect_equal(path_ext("foo.bar/baz"), "")
  })
  it("works with non-ASCII inputs", {
    skip_if_not_utf8()

    expect_equal(path_ext("f\U00F6\U00F6.txt"), "txt")
    expect_equal(path_ext("f\U00F6\U00F6.t\U00E4r"), "t\U00E4r")
  })
  it("returns a normal character vector", {
    expect_equal(class(path_dir("foo.sh")), "character")
  })
})

describe("path_ext_remove", {
  it("removes the path extension", {
    expect_equal(path_ext_remove("foo.bar"), "foo")
    expect_equal(path_ext_remove("foo.boo.bar"), "foo.boo")
    expect_equal(path_ext_remove("foo.boo.biff.bar"), "foo.boo.biff")
    expect_equal(path_ext_remove(".csh.rc"), ".csh")
    expect_equal(path_ext_remove("nodots"), "nodots")
    expect_equal(path_ext_remove(".cshrc"), ".cshrc")
    expect_equal(path_ext_remove("...manydots"), "...manydots")
    expect_equal(path_ext_remove("...manydots.ext"), "...manydots")
    expect_equal(path_ext_remove("manydots..."), "manydots...")
    expect_equal(path_ext_remove("manydots...ext"), "manydots")
    expect_equal(path_ext_remove("."), ".")
    expect_equal(path_ext_remove(".."), "..")
    expect_equal(path_ext_remove("........"), "........")
    expect_equal(path_ext_remove(""), "")
    expect_equal(path_ext_remove(NA_character_), NA_character_)
    expect_equal(
      path_ext_remove(c("foo.bar", NA_character_)),
      c("foo", NA_character_)
    )
    expect_equal(path_ext_remove(".bar"), ".bar")
    expect_equal(path_ext_remove("foo/.bar"), "foo/.bar")
    expect_equal(path_ext_remove("foo.bar/abc.123"), "foo.bar/abc")
    expect_equal(path_ext_remove("foo.bar/abc"), "foo.bar/abc")
  })
  it("works with non-ASCII inputs", {
    skip_if_not_utf8()

    expect_equal(path_ext_remove("f\U00F6\U00F6.txt"), "f\U00F6\U00F6")
    expect_equal(path_ext_remove("f\U00F6\U00F6.t\U00E4r"), "f\U00F6\U00F6")
  })
})

describe("path_ext_set", {
  it("replaces the path extension", {
    expect_equal(path_ext_set("foo.bar", "baz"), fs_path("foo.baz"))
    expect_equal(path_ext_set("foo.boo.bar", "baz"), fs_path("foo.boo.baz"))
    expect_equal(
      path_ext_set("foo.boo.biff.bar", "baz"),
      fs_path("foo.boo.biff.baz")
    )
    expect_equal(path_ext_set(".csh.rc", "gz"), fs_path(".csh.gz"))
    expect_equal(path_ext_set("nodots", "bar"), fs_path("nodots.bar"))
    expect_equal(path_ext_set(".cshrc", "bar"), fs_path(".cshrc.bar"))
    expect_equal(
      path_ext_set("...manydots", "bar"),
      fs_path("...manydots.bar")
    )
    expect_equal(
      path_ext_set("...manydots.ext", "bar"),
      fs_path("...manydots.bar")
    )
    expect_equal(path_ext_set(".", "bar"), fs_path("..bar"))
    expect_equal(path_ext_set("..", "bar"), fs_path("...bar"))
    expect_equal(path_ext_set("........", "bar"), fs_path(".........bar"))
    expect_equal(path_ext_set("", "bar"), fs_path(".bar"))
    expect_equal(path_ext_set(NA_character_, "bar"), fs_path(NA_character_))
    expect_equal(
      path_ext_set(c("foo", NA_character_), "bar"),
      fs_path(c("foo.bar", NA_character_))
    )
    expect_equal(path_ext_set(".bar", "baz"), fs_path(".bar.baz"))
    expect_equal(path_ext_set("foo/.bar", "baz"), fs_path("foo/.bar.baz"))
    expect_equal(path_ext_set("foo", ""), fs_path("foo"))
  })
  it("works the same with and without a leading . for ext", {
    expect_equal(path_ext_set("foo", "bar"), fs_path("foo.bar"))
    expect_equal(path_ext_set("foo", ".bar"), fs_path("foo.bar"))
  })
  it("only removes a leading . from the extension", {
    expect_equal(path_ext_set("foo", "b.ar"), fs_path("foo.b.ar"))
    expect_equal(path_ext_set("foo", ".b.ar"), fs_path("foo.b.ar"))
  })
  it("works with multiple paths (#205)", {
    multiple_paths <- c("a", "b")
    expect_equal(
      path_ext_set(multiple_paths, "csv"),
      fs_path(c("a.csv", "b.csv"))
    )
  })
  it("works with multiple extensions (#250)", {
    multiple_paths <- c("a", "b")
    multiple_exts <- c("csv", "tsv")
    expect_equal(
      path_ext_set(multiple_paths, multiple_exts),
      fs_path(c("a.csv", "b.tsv"))
    )

    expect_error(
      path_ext_set(multiple_paths, c(multiple_exts, "xls")),
      class = "fs_error",
      "consistent lengths"
    )
  })
  it("works with non-ASCII inputs", {
    skip_if_not_utf8()

    expect_equal(
      path_ext_set("f\U00F6\U00F6.txt", "bar"),
      fs_path("f\U00F6\U00F6.bar")
    )
    expect_equal(
      path_ext_set("f\U00F6\U00F6.t\U00E4r", "bar"),
      fs_path("f\U00F6\U00F6.bar")
    )
  })
})

describe("path_ext<-", {
  it("replaces the path extension", {
    x <- "...manydots"
    path_ext(x) <- "bar"
    expect_equal(x, fs_path("...manydots.bar"))
  })
})

# test cases derived from https://github.com/python/cpython/blob/6f0eb93183519024cb360162bdd81b9faec97ba6/Lib/test/test_posixpath.py#L276

describe("path_norm", {
  it("works with POSIX paths", {
    expect_equal(path_norm(""), fs_path("."))
    expect_equal(path_norm(""), fs_path("."))
    expect_equal(path_norm(".."), fs_path(".."))
    expect_equal(path_norm("/../../.."), fs_path("/"))
    expect_equal(path_norm("/../.././.."), fs_path("/"))
    expect_equal(path_norm("../.././.."), fs_path("../../.."))
    expect_equal(path_norm("/"), fs_path("/"))
    expect_equal(path_norm("//"), fs_path("/"))
    expect_equal(path_norm("///"), fs_path("/"))
    expect_equal(path_norm("//foo"), fs_path("//foo"))
    expect_equal(path_norm("//foo/.//bar//"), fs_path("//foo/bar"))
    expect_equal(path_norm("/foo/.//bar//.//..//.//baz"), fs_path("/foo/baz"))
    expect_equal(path_norm("/..//./foo/.//bar"), fs_path("/foo/bar"))
  })

  it("works with POSIX paths", {
    expect_equal(path_norm("A//////././//.//B"), fs_path("A/B"))
    expect_equal(path_norm("A/./B"), fs_path("A/B"))
    expect_equal(path_norm("A/foo/../B"), fs_path("A/B"))
    expect_equal(path_norm("C:A//B"), fs_path("C:A/B"))
    expect_equal(path_norm("D:A/./B"), fs_path("D:A/B"))
    expect_equal(path_norm("e:A/foo/../B"), fs_path("E:A/B"))

    expect_equal(path_norm("C:///A//B"), fs_path("C:/A/B"))
    expect_equal(path_norm("D:///A/./B"), fs_path("D:/A/B"))
    expect_equal(path_norm("e:///A/foo/../B"), fs_path("E:/A/B"))

    expect_equal(path_norm(".."), fs_path(".."))
    expect_equal(path_norm("."), fs_path("."))
    expect_equal(path_norm(""), fs_path("."))
    expect_equal(path_norm("/"), fs_path("/"))
    expect_equal(path_norm("c:/"), fs_path("C:/"))
    expect_equal(path_norm("/../.././.."), fs_path("/"))
    expect_equal(path_norm("c:/../../.."), fs_path("C:/"))
    expect_equal(path_norm("../.././.."), fs_path("../../.."))
    expect_equal(path_norm("C:////a/b"), fs_path("C:/a/b"))
    expect_equal(
      path_norm("//machine/share//a/b"),
      fs_path("//machine/share/a/b")
    )

    expect_equal(path_norm("\\\\?\\D:/XY\\Z"), fs_path("//?/D:/XY/Z"))
  })

  it("works with missing values", {
    expect_equal(path_norm(NA), fs_path(NA_character_))
    expect_equal(path_norm(c("foo", NA)), fs_path(c("foo", NA)))
    expect_equal(
      path_norm(c(NA, NA)),
      fs_path(c(NA_character_, NA_character_))
    )
  })

  it("returns UTF-8 and drops names", {
    x <- c(a = "caf\u00e9/../\u00e9", b = "a/./b")
    expect_identical(path_norm(x), fs_path(c("\u00e9", "a/b")))
    latin1 <- iconv("caf\u00e9", "UTF-8", "latin1")
    expect_identical(Encoding(path_norm(latin1)), "UTF-8")
    expect_identical(path_norm(latin1), fs_path("caf\u00e9"))
  })

  it("keeps dots that are part of a name", {
    x <- c(
      "a..b",
      ".hidden",
      "..x",
      "...",
      "/a./b",
      "C:/.a",
      "//s/..x",
      "a/b.."
    )
    expect_identical(path_norm(x), fs_path(x))
    expect_identical(path_norm(paste0(x, "/.")), fs_path(x))
    expect_identical(path_norm(c("b/.", "b/a/..")), fs_path(c("b", "b")))
    expect_identical(path_abs(x, "/x")[5:7], fs_path(x[5:7]))
  })

  it("works for many components and types of input", {
    x <- paste(rep(c("a", ".."), 500), collapse = "/")
    expect_identical(path_norm(paste0("/", x, "/b")), fs_path("/b"))
    expect_identical(path_norm(character()), fs_path(character()))
    expect_identical(path_norm(NULL), fs_path(character()))
    expect_identical(path_norm(factor("a/./b")), fs_path("a/b"))
    expect_identical(path_norm(list("a/./b", 1)), fs_path(c("a/b", "1")))
  })

  it("works for paths that are not valid UTF-8", {
    x <- "/a\xffb/../c\xff"
    # R converts invalid strings that are not marked, depending on the locale
    # and the version of R
    Encoding(x) <- "UTF-8"
    expect_identical(charToRaw(path_norm(x)), charToRaw("/c\xff"))
  })

  it("fails for paths that are too long", {
    expect_error(path_norm(strrep("a", 100000)), "PATH_MAX")
  })
})

# Test cases derived from https://github.com/python/cpython/blob/6f0eb93183519024cb360162bdd81b9faec97ba6/Lib/test/test_posixpath.py

describe("path_common", {
  it("finds the common path", {
    expect_error(path_common(c("/usr", "usr")), "Can't mix", class = "fs_error")
    expect_error(path_common(c("usr", "/usr")), "Can't mix", class = "fs_error")

    expect_equal(path_common(c("/usr/local")), fs_path("/usr/local"))
    expect_equal(
      path_common(c("/usr/local", "/usr/local")),
      fs_path("/usr/local")
    )
    expect_equal(
      path_common(c("/usr/local/", "/usr/local")),
      fs_path("/usr/local")
    )
    expect_equal(
      path_common(c("/usr/local/", "/usr/local/")),
      fs_path("/usr/local")
    )
    expect_equal(
      path_common(c("/usr//local/bin", "/usr/local//bin")),
      fs_path("/usr/local/bin")
    )
    expect_equal(
      path_common(c("/usr/./local", "/./usr/local")),
      fs_path("/usr/local")
    )
    expect_equal(
      path_common(c("/", "/dev")),
      fs_path("/")
    )
    expect_equal(
      path_common(c("/usr", "/dev")),
      fs_path("/")
    )
    expect_equal(
      path_common(c("/usr/lib/", "/usr/lib/python3")),
      fs_path("/usr/lib")
    )
    expect_equal(
      path_common(c("/usr/lib/", "/usr/lib64/")),
      fs_path("/usr")
    )

    expect_equal(
      path_common(c("/usr/lib", "/usr/lib64")),
      fs_path("/usr")
    )
    expect_equal(
      path_common(c("/usr/lib/", "/usr/lib64")),
      fs_path("/usr")
    )

    expect_equal(
      path_common(c("spam")),
      fs_path("spam")
    )
    expect_equal(
      path_common(c("spam", "spam")),
      fs_path("spam")
    )
    expect_equal(
      path_common(c("spam", "alot")),
      fs_path("")
    )
    expect_equal(
      path_common(c("and/jam", "and/spam")),
      fs_path("and")
    )
    expect_equal(
      path_common(c("and//jam", "and/spam//")),
      fs_path("and")
    )
    expect_equal(
      path_common(c("and/./jam", "./and/spam")),
      fs_path("and")
    )
    expect_equal(path_common(c("and/jam", "and/spam", "alot")), fs_path(""))
    expect_equal(path_common(c("and/jam", "and/spam", "and")), fs_path("and"))

    expect_equal(path_common(c("")), fs_path(""))
    expect_equal(path_common(c("", "spam/alot")), fs_path(""))

    expect_error(
      path_common(c("", "/spam/alot")),
      "Can't mix",
      class = "fs_error"
    )
  })

  it("returns NA if any input is NA", {
    expect_equal(path_common(NA), fs_path(NA_character_))
    expect_equal(path_common(c("and/jam", NA)), fs_path(NA_character_))
    expect_equal(path_common(c("and/jam", NA, "and")), fs_path(NA_character_))
  })

  it("returns NA for a factor with a missing level", {
    expect_equal(
      path_common(factor(c("a", "b", NA), exclude = NULL)),
      fs_path(NA_character_)
    )
  })

  it("keeps drives and UNC servers", {
    expect_equal(path_common(c("C:/a", "C:/b")), fs_path("C:/"))
    expect_equal(path_common(c("//s/a", "//s/b")), fs_path("//s"))
  })

  it("works for other encodings and invalid strings", {
    latin1 <- "a/\xe9/x"
    Encoding(latin1) <- "latin1"
    expect_equal(path_common(c(latin1, "a/\u00e9/y")), fs_path("a/\u00e9"))

    invalid <- "a/\xff"
    Encoding(invalid) <- "UTF-8"
    expect_equal(path_common(c(invalid, "a/b")), fs_path("a"))
  })

  it("compares all paths, in any order", {
    expect_equal(path_common(c("a", "a-b", "a/z")), fs_path(""))
    expect_equal(path_common(c("a/z", "a-b", "a")), fs_path(""))
    expect_equal(path_common(c("/x/a", "/x/a-b", "/x/a/z")), fs_path("/x"))
    expect_equal(path_common(c("a/b/c", "a/b", "a/b/d")), fs_path("a/b"))
  })

  it("works for the current directory", {
    expect_equal(path_common("."), fs_path(""))
    expect_equal(path_common(c(".", "-x")), fs_path(""))
    expect_equal(path_common(c("-x", ".")), fs_path(""))
  })

  it("fails without paths", {
    expect_error(
      path_common(character()),
      "`path` must contain at least one path",
      class = "fs_error"
    )
  })
})

describe("path_has_parent", {
  it("works on single paths", {
    expect_false(path_has_parent("foo", "bar"))
    expect_false(path_has_parent("foo", "foo/bar"))

    expect_false(path_has_parent("/usr/var2/log", "/usr/var"))

    expect_true(path_has_parent("foo/bar", "foo"))
    expect_true(path_has_parent(
      "path/myfiles/myfile",
      "path/to/files/../../myfiles"
    ))

    # expands path
    expect_true(path_has_parent("~/a", path_expand("~/a")))
    expect_true(path_has_parent(path_expand("~/a"), "~/a"))
  })
  it("works with multiple paths", {
    expect_equal(path_has_parent(c("/a/b/c", "x/y"), "/a/b"), c(TRUE, FALSE))

    expect_equal(path_has_parent("/a/b/c", c("/a/b", "/x/y")), c(TRUE, FALSE))

    expect_error(
      path_has_parent(c("/a/b/c", "x/y"), c("/a/b", "x/y", "foo/bar")),
      "consistent lengths",
      class = "invalid_argument"
    )
  })

  it("compares whole components of the normalized path", {
    expect_true(path_has_parent("/a/./b/../c", "/a/c"))
    expect_true(path_has_parent("/a", "/"))
    expect_true(path_has_parent("/a/b/", "/a/b"))
    expect_true(path_has_parent("a\\b", "a"))
    expect_true(path_has_parent("C:/a", "c:"))
    expect_true(path_has_parent("//server/a", "//server"))
    expect_false(path_has_parent("/ab", "/a"))
    expect_false(path_has_parent("/server/a", "//server"))
  })

  it("works for recycled arguments with missing values", {
    expect_equal(
      path_has_parent(c("/a/b", NA, "/a/b", "/b"), "/a"),
      c(TRUE, FALSE, TRUE, FALSE)
    )
    expect_equal(
      path_has_parent("/a/b", c("/a", "/b", "/a/b", "/a")),
      c(TRUE, FALSE, TRUE, TRUE)
    )
    expect_equal(path_has_parent(NA, c("/a", "/b")), c(FALSE, FALSE))
  })

  it("works for other encodings", {
    latin1 <- "/a/\xe9/x"
    Encoding(latin1) <- "latin1"
    expect_true(path_has_parent(latin1, "/a/\u00e9"))
  })

  it("works for empty input", {
    expect_equal(path_has_parent(character(), "a"), logical())
    expect_equal(path_has_parent(character(), c("a", "b")), logical())
    expect_equal(path_has_parent("a", character()), FALSE)
    expect_equal(path_has_parent(c("a", "b"), character()), c(FALSE, FALSE))
  })

  it("fails if only one path is absolute", {
    # A relative home directory is the only way to get there
    withr::local_envvar(R_FS_HOME = "home")
    expect_error(
      path_has_parent("~/a", "/a"),
      "Can't mix",
      class = "fs_error"
    )
  })
})

describe("path_join", {
  it("converts inputs to character if required", {
    expect_equal(path_join(c("a", NA)), path_join(c("a", NA_character_)))
    expect_equal(path_join(c("a", 1)), path_join(c("a", "1")))
    expect_equal(
      path_join(list(c("a", 1), c("a/b", 2))),
      fs_path(c(path_join(c("a", "1")), path_join(c("a/b", "2"))))
    )
  })
  it("works with list inputs", {
    expect_equal(
      path_join(list(c("foo", "bar"), c("a/b", "c"))),
      fs_path(c(path_join(c("foo", "bar")), path_join(c("a/b", "c"))))
    )
    expect_equal(
      path_join(list(NA, c("a", 1), c("a/b", 2))),
      fs_path(c(
        path_join(NA_character_),
        path_join(c("a", "1")),
        path_join(c("a/b", "2"))
      ))
    )
  })
})

# derived from https://github.com/python/cpython/blob/6f0eb93183519024cb360162bdd81b9faec97ba6/Lib/test/test_posixpath.py#L483
describe("path_rel", {
  it("works for POSIX paths", {
    cur_dir <- path_file(getwd())
    expect_equal(path_rel("a"), fs_path("a"))
    expect_equal(path_rel(path_abs("a")), fs_path("a"))
    expect_equal(path_rel("a/b"), fs_path("a/b"))
    expect_equal(path_rel("../a/b"), fs_path("../a/b"))
    expect_equal(path_rel("a", "../b"), path_join(c("..", cur_dir, "a")))
    expect_equal(path_rel("a/b", "../c"), path_join(c("..", cur_dir, "a", "b")))
    expect_equal(path_rel("a", "b/c"), fs_path("../../a"))
    expect_equal(path_rel("a", "a"), fs_path("."))
    expect_equal(
      path_rel("/foo/bar/bat", "/x/y/z"),
      fs_path("../../../foo/bar/bat")
    )
    expect_equal(path_rel("/foo/bar/bat", "/foo/bar"), fs_path("bat"))
    expect_equal(path_rel("/foo/bar/bat", "/"), fs_path("foo/bar/bat"))
    expect_equal(path_rel("/", "/foo/bar/bat"), fs_path("../../.."))
    expect_equal(path_rel("/foo/bar/bat", "/x"), fs_path("../foo/bar/bat"))
    expect_equal(path_rel("/x", "/foo/bar/bat"), fs_path("../../../x"))
    expect_equal(path_rel("/", "/"), fs_path("."))
    expect_equal(path_rel("/a", "/a"), fs_path("."))
    expect_equal(path_rel("/a/b", "/a/b"), fs_path("."))

    expect_equal(
      path_rel(c("a", "a/b", "a/b/c"), "a/b"),
      fs_path(c("..", ".", "c"))
    )
    expect_snapshot(
      error = TRUE,
      path_rel(c("a", "a/b", "a/b/c"), c("a/b", "a"))
    )
  })

  it("works for windows paths", {
    expect_equal(
      path_rel("c:/foo/bar/bat", "c:/x/y"),
      fs_path("../../foo/bar/bat")
    )
    expect_equal(
      path_rel("//conky/mountpoint/a", "//conky/mountpoint/b/c"),
      fs_path("../../a")
    )
    expect_equal(
      path_rel("d:/Users/a", "D:/Users/b"),
      fs_path("../a")
    )
  })

  it("expands path before computing relativity", {
    expect_equal(
      path_rel("/foo/bar/baz", "~"),
      path_rel("/foo/bar/baz", path_expand("~"))
    )
    expect_equal(path_rel("~/foo/bar/baz", "~"), fs_path("foo/bar/baz"))
  })

  it("propagates NAs", {
    expect_equal(path_rel(NA_character_), fs_path(NA_character_))
    expect_equal(
      path_rel("/foo/bar/baz", NA_character_),
      fs_path(NA_character_)
    )
  })

  it("can be reversed by path_abs", {
    skip_on_os("windows")

    f <- file_temp()
    expect_equal(path_abs(path_rel(f)), f)

    home <- path_home()
    home_f <- path_abs(path_home("../../foo/bar/baz"))

    expect_equal(path_abs(path_rel(home_f, start = home), start = home), home_f)
  })

  it("works for multiple paths", {
    expect_equal(
      path_rel(c("/a/b/../c", NA, "/b", "C:/d", "//s/a", "/a\\b"), "/a"),
      fs_path(c("c", NA, "../b", "../../C:/d", "../../s/a", "b"))
    )
    expect_equal(path_rel(character(), "/a"), fs_path(character()))
    expect_equal(path_rel(c("/a", "/b"), NA_character_), fs_path(NA_character_))
  })

  it("works for other encodings", {
    latin1 <- "/a/\xe9/x"
    Encoding(latin1) <- "latin1"
    expect_equal(path_rel(latin1, "/a/\u00e9"), fs_path("x"))

    invalid <- "/a/\xff"
    Encoding(invalid) <- "UTF-8"
    expect_warning(res <- path_rel(c(invalid, "/a/b"), invalid), NA)
    expect_equal(res, fs_path(c(".", "../b")))
  })

  it("fails if `start` is empty", {
    expect_error(path_rel("a", character()), "single path")
  })

  it("fails if only the result is too long", {
    # PATH_MAX is smaller there
    skip_on_os(c("windows", "mac"))
    # Two characters for each component of `start` turn into three
    expect_equal(nchar(path_rel("/b", strrep("/a", 1365))), 4096)
    expect_error(path_rel("/b", strrep("/a", 1366)), "PATH_MAX")
  })
})

describe("path_abs", {
  it("uses the start parameter", {
    expect_equal(path_abs("b", "a"), path_abs("a/b"))
  })

  it("works for a mix of absolute, relative and missing paths", {
    expect_equal(
      path_abs(c("/a/../b", "../c", NA, "~/d", "c:"), "/x/y"),
      fs_path(c("/b", "/x/c", NA, "~/d", "C:/"))
    )
    expect_equal(path_abs(c("a", "/b"), NA), fs_path(c(NA, "/b")))
  })

  it("drops names and works for empty input", {
    expect_identical(
      path_abs(c(x = "a", y = "/b"), "/"),
      fs_path(c("/a", "/b"))
    )
    expect_identical(path_abs(character()), fs_path(character()))
  })

  it("only keeps results that are levels of a factor", {
    expect_equal(path_abs(factor(c("/a", "/b"))), fs_path(c("/a", "/b")))
    expect_warning(
      res <- path_abs(factor(c("/a", "b")), "/x"),
      "invalid factor level"
    )
    expect_equal(res, fs_path(c("/a", NA)))
  })

  it("fails if `start` is not a single path", {
    expect_error(path_abs("a", c("b", "c")), "single path")
    expect_error(path_abs("a", character()), "single path")
  })

  it("needs the working directory only for relative paths", {
    # Not every platform can delete the working directory
    abs_no_wd <- function(path, start) {
      .Call(fs_path_abs_, path, start, character())
    }
    expect_equal(abs_no_wd(c("/a", NA), "."), fs_path(c("/a", NA)))
    expect_equal(abs_no_wd("a", "/x"), fs_path("/x/a"))
    expect_error(abs_no_wd("a", "."), "current working directory")
  })

  it("works in a deleted working directory if it is not needed", {
    skip_on_os("windows")

    dir <- withr::local_tempdir()
    # Leave the directory before checking the results
    res <- withr::with_dir(dir, {
      unlink(dir, recursive = TRUE)
      if (is.null(getwd())) {
        list(
          absolute = path_abs(c("/a", NA)),
          start = path_abs("a", "/x"),
          relative = tryCatch(path_abs("a"), error = conditionMessage)
        )
      }
    })
    skip_if(is.null(res), "Can't delete the working directory")

    expect_equal(res$absolute, fs_path(c("/a", NA)))
    expect_equal(res$start, fs_path("/x/a"))
    expect_match(res$relative, "current working directory")
  })
})

describe("path_home", {
  # The trailing slash is needed to ensure we get path expansion
  # on POSIX systems when readline support is not built in. (#60)
  it("is equivalent to path_expand(\"~/\")", {
    expect_equal(path_home(), path_tidy(path_expand("~/")))
  })
})

describe("path_dir", {
  it("works like dirname for normal paths", {
    expect_equal(path_dir("foo/bar"), "foo")
    expect_equal(path_dir("bar"), ".")
    expect_equal(path_dir(c("foo/bar", "baz")), c("foo", "."))
  })
  it("propagates NAs", {
    expect_equal(path_dir(NA_character_), NA_character_)
    expect_equal(path_dir(c("foo/bar", NA)), c("foo", NA_character_))
  })
  it("returns a normal character vector", {
    expect_equal(class(path_dir("foo/bar")), "character")
  })
})

describe("path_file", {
  it("works like dirname for normal paths", {
    expect_equal(path_file("foo/bar"), "bar")
    expect_equal(path_file("bar"), "bar")
    expect_equal(path_file(c("foo/bar", "baz")), c("bar", "baz"))
  })
  it("propagates NAs", {
    expect_equal(path_file(NA_character_), NA_character_)
    expect_equal(path_file(c("foo/bar", NA)), c("bar", NA_character_))
  })
  it("returns a normal character vector", {
    expect_equal(class(path_dir("foo/bar")), "character")
  })
})

# These tests were adapted from
# https://github.com/python/cpython/blob/48e8c82fc63d2ddcddce8aa637a892839b551619/Lib/test/test_ntpath.py,
# hence the flying circus names, but I like dead parrots too, so keeping them.
describe("path_expand", {
  it("works on windows", {
    withr::local_envvar(c(FS_IS_WINDOWS = "TRUE"))
    withr::with_envvar(
      c("USERPROFILE" = NA, "HOMEDRIVE" = NA, "HOMEPATH" = NA),
      {
        expect_equal(path_expand("~test"), fs_path("~test"))
      }
    )
    withr::with_envvar(
      c("USERPROFILE" = NA, "HOMEDRIVE" = "C:\\", "HOMEPATH" = "eric\\idle"),
      {
        expect_equal(path_expand("~"), fs_path("C:/eric/idle"))
        expect_equal(path_expand("~test"), fs_path("C:/eric/test"))
      }
    )
    withr::with_envvar(
      c("USERPROFILE" = NA, "HOMEDRIVE" = NA, "HOMEPATH" = "eric/idle"),
      {
        expect_equal(path_expand("~"), fs_path("eric/idle"))
        expect_equal(path_expand("~test"), fs_path("eric/test"))
      }
    )
    withr::with_envvar(c("USERPROFILE" = "C:\\idle\\eric"), {
      expect_equal(path_expand("~"), fs_path("C:/idle/eric"))
      expect_equal(path_expand("~test"), fs_path("C:/idle/test"))

      expect_equal(
        path_expand("~test/foo/bar"),
        fs_path("C:/idle/test/foo/bar")
      )
      expect_equal(
        path_expand("~test/foo/bar/"),
        fs_path("C:/idle/test/foo/bar")
      )
      expect_equal(
        path_expand("~test\\foo\\bar"),
        fs_path("C:/idle/test/foo/bar")
      )
      expect_equal(
        path_expand("~test\\foo\\bar\\"),
        fs_path("C:/idle/test/foo/bar")
      )
      expect_equal(
        path_expand("~/foo/bar"),
        fs_path("C:/idle/eric/foo/bar")
      )
      expect_equal(
        path_expand("~\\foo\\bar"),
        fs_path("C:/idle/eric/foo/bar")
      )
    })
    withr::with_envvar(
      c("USERPROFILE" = "C:\\idle\\eric", "R_FS_HOME" = "C:\\john\\cleese"),
      {
        # R_FS_HOME overrides userprofile
        expect_equal(path_expand("~"), fs_path("C:/john/cleese"))
        expect_equal(path_expand("~test"), fs_path("C:/john/test"))
      }
    )
  })
  it("repects R_FS_HOME", {
    withr::with_envvar(c("R_FS_HOME" = "/foo/bar"), {
      expect_equal(path_expand("~"), fs_path("/foo/bar"))
      expect_equal(path_expand("~test"), fs_path("/foo/test"))
    })
  })
})

test_that("path_expand() truncates overlong home directories and user names", {
  withr::local_envvar(R_FS_HOME = strrep("/a", 1e4))
  out <- path_expand(c("~", "~/b", "~you/b"))
  expect_true(all(startsWith(out, "/a/a")))
  expect_true(all(nchar(out) < 1e4))

  withr::local_envvar(R_FS_HOME = "/home/me")
  out <- path_expand(paste0("~", strrep("u", 1e5), "/b"))
  expect_true(startsWith(out, "/home/uuu"))
  expect_lt(nchar(out), 1e5)
})

test_that("path_expand() expands and tidies a mix of paths", {
  withr::local_envvar(R_FS_HOME = "/home\\me")
  x <- c(a = "~", b = "a//b", c = NA, d = "~/x/", e = "~you", f = "a~", g = "")
  expect_identical(
    path_expand(x),
    fs_path(c("/home/me", "a/b", NA, "/home/me/x", "/home/you", "a~", ""))
  )
})

test_that("path_expand() returns long paths without `~` as they are", {
  x <- strrep("a", 1e5)
  expect_silent({
    out <- path_expand(c("b", x))
    out_r <- path_expand_r(c("b", x))
  })
  expect_identical(out, fs_path(c("b", x)))
  expect_identical(out_r, fs_path(c("b", x)))
})

test_that("path() includes the extension in the length check", {
  expect_error(path("a", ext = strrep("b", 1e5)), "must be less than PATH_MAX")

  # Find the longest path that works, the limit depends on the platform
  works <- function(...) !inherits(try(path(...), silent = TRUE), "try-error")
  n <- 1L
  while (works(strrep("a", n + 1L))) {
    n <- n + 1L
  }
  expect_true(works(strrep("a", n - 2L), ext = "b"))
  expect_true(works(strrep("a", n - 2L), "b"))
  expect_error(path(strrep("a", n - 1L), ext = "b"), "PATH_MAX")
  expect_error(path(strrep("a", n - 1L), "b"), "PATH_MAX")
  expect_error(path(strrep("a", n), ""), "PATH_MAX")
  expect_error(path(strrep("a", n - 6L), ext = "abcdefghijklm"), "PATH_MAX")
})

test_that("path() tidies its result exactly once", {
  # These change again if they are tidied twice
  x <- c("a//\\", "///\\", "a//\\b")
  once <- c("a/\\", "//\\", "a/\\b")
  expect_identical(as.character(path_tidy(x)), once)
  expect_identical(as.character(path(x)), once)
  expect_identical(as.character(path("a//", "\\b")), "a/\\b")
})

test_that("path_tidy() works for paths longer than its buffer", {
  x <- strrep("abc//", 1000)
  expect_identical(
    as.character(path_tidy(c("a", x, "b//c"))),
    c("a", paste(rep("abc", 1000), collapse = "/"), "b/c")
  )
})

test_that("path_tidy() finds what to tidy at every position", {
  for (i in 1:30) {
    before <- strrep("a", i)
    expect_identical(
      as.character(path_tidy(paste0(before, c("//", "\\", "/"), "b/c"))),
      rep(paste0(before, "/b/c"), 3)
    )
    expect_identical(
      as.character(path_tidy(paste0(before, c("//", "\\", "/")))),
      rep(before, 3)
    )
  }
})

test_that("path_tidy() returns UTF-8 for tidy paths in other encodings", {
  x <- "folder/fa\xE7ile.txt"
  Encoding(x) <- "latin1"
  out <- path_tidy(c(x, enc2utf8(x), "folder", NA))
  expect_identical(Encoding(out), c("UTF-8", "UTF-8", "unknown", "unknown"))
  expect_identical(
    as.character(out),
    c("folder/fa\u00e7ile.txt", "folder/fa\u00e7ile.txt", "folder", NA)
  )

  # enc2utf8() keeps this mark
  Encoding(x) <- "bytes"
  out <- path_tidy(x)
  expect_identical(Encoding(out), "UTF-8")
  expect_identical(charToRaw(out), charToRaw(x))
})

test_that("path_tidy() returns a new object with only the class", {
  x <- c(a = "foo/bar", b = "foo//bar/")
  out <- path_tidy(x)
  expect_identical(attributes(out), list(class = c("fs_path", "character")))
  expect_identical(unclass(out), c("foo/bar", "foo/bar"))
  expect_identical(x, c(a = "foo/bar", b = "foo//bar/"))
})

test_that("path_expand() reads R_FS_HOME and FS_IS_WINDOWS on each call", {
  skip_on_os("windows") # the home directory is always the Windows one there
  withr::local_envvar(
    USERPROFILE = "/users/me",
    R_FS_HOME = NA,
    FS_IS_WINDOWS = NA
  )
  r_home <- path_expand_r("~")
  expect_identical(path_expand("~"), r_home)

  Sys.setenv(FS_IS_WINDOWS = "TRUE")
  expect_identical(path_expand("~"), fs_path("/users/me"))
  Sys.setenv(FS_IS_WINDOWS = "true")
  expect_identical(path_expand("~"), r_home)

  Sys.setenv(R_FS_HOME = "/home/me")
  expect_identical(path_expand("~"), fs_path("/home/me"))
  Sys.setenv(R_FS_HOME = "")
  expect_identical(path_expand("~"), r_home)
  Sys.unsetenv("R_FS_HOME")
  expect_identical(path_expand("~"), r_home)
})

test_that("path_ext() is empty for invalid strings", {
  # `basename()` fails for these with older versions of R there
  skip_on_os("windows")
  expect_identical(suppressWarnings(path_ext("a\xff")), "")
})

test_that("path_ext() drops the names of classed vectors", {
  x <- structure(c(a = "b.txt"), class = c("fs_test_named", "character"))
  registerS3method(
    "as.character",
    "fs_test_named",
    function(x, ...) unclass(x),
    envir = baseenv()
  )
  expect_identical(path_ext(x), "txt")
})

test_that("path_file() and path_dir() handle duplicates, names and NA", {
  x <- c(a = "x/y.z", b = NA, c = "x/y.z", d = "u//v/")
  expect_identical(path_file(x), c("y.z", NA, "y.z", "v"))
  expect_identical(path_dir(x), c("x", NA, "x", "u"))
})

test_that("path_split() handles missing, empty and non-ASCII paths", {
  expect_identical(
    path_split(c(NA, "", "/", "//a/b", "\u00e4/b//c/", "C:")),
    list(
      NA_character_,
      character(),
      "/",
      c("//a", "b"),
      c("\u00e4", "b", "c"),
      "C:"
    )
  )

  # R converts invalid strings that are not marked, depending on the locale
  # and the version of R
  invalid <- "\xff/b"
  Encoding(invalid) <- "UTF-8"
  expect_warning(
    expect_identical(
      path_split(c("a/b", invalid)),
      list(c("a", "b"), NA_character_)
    ),
    "invalid UTF-8"
  )
})

test_that("path_split() works for latin1 and bytes strings", {
  latin1 <- iconv("\u00e9/b", "UTF-8", "latin1")
  expect_identical(
    path_split(c("a/b", latin1)),
    list(c("a", "b"), c("\u00e9", "b"))
  )

  bytes <- "\xff/b"
  Encoding(bytes) <- "bytes"
  expect_warning(
    expect_identical(
      path_split(c("a/b", bytes)),
      list(c("a", "b"), NA_character_)
    ),
    "invalid UTF-8"
  )
})

test_that("path_join() works for nested lists and other encodings", {
  latin1 <- iconv("\u00e9", "UTF-8", "latin1")
  expect_identical(
    path_join(list(list(c("a", "b")), c(latin1, "c"))),
    fs_path(c("a/b", "\u00e9/c"))
  )
  expect_identical(
    path_join(list(x = character(), NULL, c("a", NA), factor("b"), 1)),
    fs_path(c("", "", NA, "b", "1"))
  )
})

test_that("path_join() tidies its results", {
  parts <- list(c("a/", "b\\", "c/"), c("", "a"), "c:", c("//a", "b"))
  joined <- c("a/b/c", "/a", "C:/", "//a/b")
  expect_identical(path_join(parts), fs_path(joined))
  for (i in seq_along(parts)) {
    expect_identical(path_join(parts[[i]]), fs_path(joined[[i]]))
  }

  # A backslash after several slashes needs a second pass, as for all lists
  expect_identical(unclass(path_join("a//\\b")), "a/\\b")
  expect_identical(unclass(path_join(list("a//\\b"))), "a/b")
})

test_that("path_join() fails for long paths", {
  long <- strrep("a", 1e5)
  expect_error(path_join(c("a", long)), "must be less than PATH_MAX")
  expect_error(path_join(list("a", long)), "must be less than PATH_MAX")
})
