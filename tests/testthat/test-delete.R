describe("file_delete", {
  with_dir_tree(list("foo/bar" = "test"), {
    it("returns the input path and deletes the file", {
      expect_true(file_exists("foo/bar"))
      expect_equal(file_delete("foo/bar"), fs_path("foo/bar"))
      expect_false(file_exists("foo/bar"))
    })
    it("can delete directories and files", {
      dir_create("baz")

      expect_true(dir_exists("baz"))
      expect_equal(file_delete("baz"), fs_path("baz"))
      expect_false(dir_exists("baz"))

      dir_create("baz")
      file_create(c("baz/bar", "faz"))

      expect_true(dir_exists("baz"))
      expect_true(file_exists("faz"))

      expect_equal(file_delete(c("baz", "faz")), fs_path(c("baz", "faz")))

      expect_false(dir_exists("baz"))
      expect_false(file_exists("faz"))
    })
    it("errors on missing input", {
      expect_error(file_delete(NA), class = "invalid_argument")
    })
  })
})

describe("dir_delete", {
  it("deletes an empty directory and returns the path", {
    with_dir_tree(list("foo"), {
      expect_true(dir_exists("foo"))
      expect_equal(dir_delete("foo"), fs_path("foo"))
      expect_false(dir_exists("foo"))
    })
  })
  it("deletes a non-empty directory and returns the path", {
    with_dir_tree(
      list("foo/bar" = "test", "foo/baz" = "test2"),
      {
        expect_true(dir_exists("foo"))
        expect_equal(dir_delete("foo"), fs_path("foo"))
        expect_false(dir_exists("foo"))
      }
    )
  })
  it("deletes nested directories and returns the path", {
    with_dir_tree(
      list("foo/bar/baz" = "test", "foo/baz/qux" = "test2"),
      {
        expect_true(dir_exists("foo"))
        expect_equal(dir_delete("foo"), fs_path("foo"))
        expect_false(dir_exists("foo"))
      }
    )
  })
  it("deletes a non-empty directory with hidden files and directories and returns the path", {
    with_dir_tree(
      list(
        "foo/bar" = "test",
        "foo/baz" = "test2",
        "foo/.blah" = "foo",
        ".dir"
      ),
      {
        expect_true(dir_exists("foo"))
        expect_equal(dir_delete("foo"), fs_path("foo"))
        expect_false(dir_exists("foo"))
      }
    )
  })
  it("errors on missing input", {
    expect_error(dir_delete(NA), class = "invalid_argument")
  })
})

describe("link_delete", {
  skip_on_os("windows")

  with_dir_tree(list("foo/bar" = "test"), {
    link_create("foo/bar", "loo")
    it("returns the input path and deletes the file", {
      expect_true(file_exists("loo"))
      expect_equal(link_delete("loo"), fs_path("loo"))
      expect_false(file_exists("loo"))
    })
    it("errors on missing input", {
      expect_error(link_delete(NA), class = "invalid_argument")
    })
    it("errors on non-link input", {
      expect_error(link_delete("foo"), class = "invalid_argument")
      expect_error(link_delete("foo/bar"), class = "invalid_argument")
    })
  })
})

describe("deleting links", {
  # Links to directories are junctions on Windows, they need absolute targets
  it("file_delete() removes a link to a directory, not its target", {
    with_dir_tree(list("foo/bar" = "test", "foo/baz/qux" = "test2"), {
      link_create(path_abs("foo"), "loo")
      expect_equal(file_delete("loo"), fs_path("loo"))
      expect_false(link_exists("loo"))

      # A trailing slash is dropped, as everywhere in fs
      link_create(path_abs("foo"), "loo")
      expect_equal(file_delete("loo/"), fs_path("loo"))
      expect_false(link_exists("loo"))

      expect_true(all(file_exists(c("foo/bar", "foo/baz/qux"))))
    })
  })
  it("file_delete() removes links to files, dangling links and loops", {
    skip_on_os("windows")
    with_dir_tree(list("foo/bar" = "test"), {
      link_create("foo/bar", "file")
      link_create("missing", "dangling")
      link_create("loop", "loop")
      links <- c("file", "dangling", "loop")
      expect_equal(file_delete(links), fs_path(links))
      expect_equal(dir_ls(), named_fs_path("foo"))
      expect_true(file_exists("foo/bar"))
    })
  })
  it("file_delete() handles directories, links and files together", {
    with_dir_tree(list("foo/bar" = "test", "dir/a" = "a", "file" = "b"), {
      link_create(path_abs("foo"), "loo")
      file_delete(c("dir", "loo", "file"))
      expect_equal(dir_ls(recurse = TRUE), named_fs_path(c("foo", "foo/bar")))
    })
  })
  it("dir_delete() removes a link to a directory, not its target", {
    with_dir_tree(list("foo/bar" = "test", "dir/a" = "a"), {
      link_create(path_abs("foo"), "loo")
      link_create(path_abs("foo"), "loo2")
      expect_equal(
        dir_delete(c("loo", "dir", "loo2/")),
        fs_path(c("loo", "dir", "loo2"))
      )
      expect_equal(dir_ls(recurse = TRUE), named_fs_path(c("foo", "foo/bar")))
    })
  })
  it("dir_delete() fails for other links without deleting anything", {
    skip_on_os("windows")
    with_dir_tree(list("foo/bar" = "test"), {
      link_create("foo/bar", "file")
      link_create("missing", "dangling")
      link_create("loop", "loop")
      expect_error(dir_delete(c("foo", "file")), class = "ENOTDIR")
      expect_error(dir_delete(c("foo", "dangling")), class = "ENOENT")
      expect_error(dir_delete(c("foo", "loop")), class = "ELOOP")
      expect_true(all(link_exists(c("file", "dangling", "loop"))))
      expect_true(file_exists("foo/bar"))
    })
  })
  it("dir_delete() does not follow links inside the directory", {
    with_dir_tree(list("foo/bar" = "test", "dir/sub/a" = "a"), {
      link_create(path_abs("foo"), "dir/link")
      link_create(path_abs("foo"), "dir/sub/link")
      dir_delete("dir")
      expect_equal(dir_ls(recurse = TRUE), named_fs_path(c("foo", "foo/bar")))
    })
  })
  it("dir_delete() removes a link to an unreadable directory", {
    skip_on_os("windows")
    with_dir_tree(list("foo/bar" = "test"), {
      link_create("foo", "loo")
      file_chmod("foo", "000")
      expect_error_free(dir_delete("loo"))
      file_chmod("foo", "755")
      expect_equal(dir_ls(recurse = TRUE), named_fs_path(c("foo", "foo/bar")))
    })
  })
  it("dir_delete() handles overlapping paths with links", {
    with_dir_tree(list("foo/sub/a" = "a", "foo/bar" = "b", "dir/c" = "c"), {
      link_create(path_abs("foo"), "loo")
      link_create(path_abs("foo"), "dir/link")
      expect_error_free(dir_delete(c("loo", "loo/sub")))
      expect_error_free(dir_delete(c("dir", "dir/link")))
      expect_equal(dir_ls(recurse = TRUE), named_fs_path(c("foo", "foo/bar")))
    })
  })
})
