# fs (development version)

* `file_temp()` is faster without an extension.

* `path()` and `path_join()` are faster for many paths with untidy components,
  e.g. with a trailing slash.

* `path()`, `path_tidy()`, `path_expand()`, `path_real()`, `path_norm()`,
  `file_exists()`, `file_access()`, `file_size()` and similar functions can now
  be interrupted while they work on many paths.

* `file_info(follow = TRUE)` is faster for a few links.

* `link_path()` is faster on macOS.

* `file_create()` and `dir_create()` are faster with the default `mode`.

* `path()`, `path_tidy()`, `is_file()`, `is_dir()` and `is_link()` are faster
  for a single `fs_path` object.

* `dir_create()` is now faster, it creates parent directories only if they are
  missing. `dir_create("")` now fails with an `ENOENT` error instead of
  "subscript out of bounds". Names that are not valid UTF-8 are now created as
  they are, instead of a directory `NA` with a warning.

* `dir_ls()`, `dir_map()`, `dir_walk()` and `dir_info()` gain a `sort` argument.
  `sort = FALSE` returns the entries in the order of the system, which is faster
  for large directories.

* fs now needs libuv 1.29.0 or later. If `pkg-config` reports an older
  version, the bundled version is built instead, which needs `cmake`.

* The bundled libuv can now be built with cmake 3.10 to 3.12 on Unix, it needed
  cmake 3.13 before.

* `file_info()` and `dir_info()` gain an `owner_names` argument.
  `owner_names = FALSE` returns the ids of the user and the group, and avoids
  looking up their names.

* `file_touch()` gains a `create` argument. `create = FALSE` does not create
  missing files, and is faster for existing ones.

* `dir_tree()` is much faster for many files, in particular with colors.

* `file_copy()` and `file_move()` are now faster, they query a target only once
  unless it is a directory.

* `file_delete()` is now faster if there are no directories among the paths, and
  `dir_delete()` if there are no links.

* `path_has_parent()` with an empty `parent` now returns `FALSE` for each path,
  instead of failing for more than one path.

* `path_split()`, `path_join()`, `path_norm()`, `path_abs()`, `path_rel()`,
  `path_common()` and `path_has_parent()` are faster. `path_norm()`,
  `path_rel()` and `path_common()` now also work for paths that are not valid in
  their encoding, instead of failing or giving wrong results. `path_abs()` and
  `path_rel()` now fail with a clear error if `start` is not a single path, or
  if the working directory is needed but missing.

* Printing many paths with colors is faster.

* `dir_ls()` is faster, it no longer calls back into R for every entry.

* `dir_map()` and `dir_walk()` no longer leak memory if the callback fails or
  the user interrupts them, and can list deeply nested directories without
  using up the C stack.

* `path()` is now faster for single paths.

* `path_dir()` is now faster.

* `path_file()` is now faster.

* `path_ext()` is now faster.

* `file_access()` is faster.

* `is_file_empty()` is now faster, it no longer builds the whole table of
  `file_info()`.

* `is_file()`, `is_dir()`, `is_link()`, `dir_exists()` and `link_exists()` are
  now faster, they no longer build the whole table of `file_info()`.

* `file_size()` is now faster, it no longer builds the whole table of
  `file_info()`.

* `file_info()` now has less overhead, which is most noticeable for few files.
  `file_info()` and `dir_info()` no longer consult the pkgconfig setting
  `tibble::rownames`.

* `file_info()` and `dir_info()` are now faster if many files have the same user
  or group, they usually look up each name only once per call.

* `path_expand()` is faster, in particular for a single path.

* `path_expand()` and `path_expand_r()` are faster for paths that do not start
  with `~`, and work if such a path is very long. Previously they returned a
  truncated or unrelated path, with a warning.

* `is_absolute_path()` now works for paths that are not valid in their encoding,
  instead of returning `FALSE` with a warning.

* `path_tidy()` is faster for paths that are tidy already. Most other functions
  benefit as well, because they tidy their paths.

* `format()` and `as.character()` of `fs_perms` objects are now much faster for
  many modes.

* `fs_perms()` is much faster for character vectors with many modes.

* `file_info()`, `file_delete()`, `file_copy()`, `file_chmod()`,
  `link_create()` and similar functions can now be interrupted while they work on
  many files. Files that were processed before the interrupt stay changed.

* `path_common()` now compares all paths. Previously the result for three or
  more paths could be wrong and depend on the locale, for example `"a"` for
  `c("a", "a-b", "a/z")`. `path_common(c(".", "-x"))` no longer fails, and an
  empty `path` gives a clear error message.

* `file_move()` and `file_copy()` now name a file after its own source if only
  some of the elements of `new_path` are existing directories. Previously the
  names were taken from the first elements of `path`, which could overwrite
  other files.

* `file_chmod()` now applies symbolic modes such as `"u+x"` to the permissions of
  the target if the path is a link. Previously it started from the permissions
  of the link itself, which on Linux made the target accessible to everyone.

* A loop of links is now an `ELOOP` error in `file_info(follow = TRUE)`, or a
  warning and a row of missing values if `fail = FALSE`, instead of the metadata
  of one of the links. It is always `FALSE` in `is_file()`, `is_dir()`,
  `is_file_empty()` and `dir_exists()`.

* `file_info(follow = TRUE)`, `is_file()`, `is_dir()` and `is_file_empty()` now
  treat a link target that starts with `~` as a file name, not as a home
  directory, and respect `R_FS_HOME` for links below `~`.

* `file_info(follow = TRUE)`, `is_file()`, `is_dir()`, `is_file_empty()` and
  `dir_exists()` now resolve links to links, instead of never returning (#440).

* `dir_exists()` now returns `FALSE` for a link to a missing file, instead of
  failing.

* `dir_copy()` now works if several directories are copied into existing
  directories.

* `dir_tree()` no longer fails with infinite recursion for paths like `"./"` or
  `"//"`.

* `dir_ls()`, `dir_map()`, `dir_walk()`, `dir_info()` and `dir_tree()` now
  error instead of crashing R if `recurse` is empty, e.g. `NULL`.

* `file_touch()` now fails with a clear error if a time is empty, instead of
  crashing R, and accepts integer times.

* `dir_create()` now creates directories with the requested `mode` right away,
  instead of briefly giving them unrelated permissions, such as write access for
  others.

* `file_chmod()` now does nothing if there are no files, previously it failed
  for character modes (#471). A single integer mode now applies to all files,
  previously all but the first one got a random mode. Other integer modes that
  are too short, and `NULL`, are now an error instead of crashing R.

* `fs_perms()` with an empty `x` or an empty `mode` now gives a clear error
  message instead of "subscript out of bounds".

* `fs_perms()` and all `mode` arguments now understand every mode as displayed,
  including `s`, `S`, `t` and `T`. Previously `"rwxr-xr-x"` became `rwxr--r--`.
  A displayed mode is complete, so `file_chmod()` also removes the sticky bit if
  the mode does not show it.

* `file_chmod()` and `fs_perms()` now match up files and modes correctly if there
  are more than two of them. Previously each file got the mode that was meant
  for, or derived from, another file.

* Errors for very long paths no longer crash R, e.g. in `link_create()`.

* `path()` no longer crashes R if only the `ext` makes the path too long. This is
  an error now, as for other paths that are too long.

* `path_expand()` no longer writes out of bounds for very long home directories
  or user names if it uses the Windows definition of the home directory.

* Formatting `fs_perms` objects no longer writes past the end of a buffer on
  Windows.

* `file_delete()` and `dir_delete()` on a symbolic link to a directory now remove
  only the link. Previously they deleted the contents of the target directory,
  and then usually failed.

* `dir_ls()`, `dir_map()`, `dir_info()` and `dir_walk()` no longer crash or
  return wrong results if the garbage collector runs at the wrong time (#447).

# fs 2.1.0

* Also prefer system libuv on Ubuntu Linux

* fs now works with libuv from r-wasm for webr

* On CRAN MacOS we can use the new local static libuv from the 'recipe': 
  https://github.com/R-macos/recipes/pull/87

# fs 2.0.1

* Fix bug in finding system version of libuv, now actually works :)

* Workaround for MacOS if no cmake is available

# fs 2.0.0

* On Linux we now build against the system version of libuv if available.
  Set envvar USE_BUNDLED_LIBUV to force building a static version instead.

* Vendored version of libuv was updated to 1.52.0. This version now uses
  cmake instead of autotools to build.

# fs 1.6.7

* Windows: use libuv from Rtools (sync with httpuv)

* `path_has_parent()` now expands `~` (#412).

* New `path_select_components()` function to select components of one or
  more paths (#326, @Tazinho).

* `dir_exists()` follows relative symlinks in non-current directories
  (@heavywatal, #395).

* Fix some autotools warning for CRAN

* New maintainer

# fs 1.6.6

* No changes.

# fs 1.6.5

* `path_ext()` and `path_ext_remove()` return correct extension and path, respectively, when multiple dots are present in file name (@IndrajeetPatil, #452, #453).

* `path_rel()` provides an informative error message when multiple starting directory paths are specified (@IndrajeetPatil, #454).

# fs 1.6.4

* No changes.

# fs 1.6.3

* No user visible changes.

# fs 1.6.2

* `path_ext_set()` can now handle extensions that contain a `.`, e.g. `csv.gz` (@mgirlich, #415).

# fs 1.6.1

No user visible changes.

# fs 1.6.0

* inputs to `path_real()` and `path_join()` are coerced to character for consistency with other functions (@raymondben, #370)

* fs uses libuv 1.44.2 now.

# fs 1.5.2

* `file_create()` and `dir_create()` now return the correct path when `...` arguments are used (@davidchall, #333).

* `dir_create(recurse = FALSE)` now correctly handles `...` arguments (@davidchall, #333).

* `file_exists()` now expands `~` again (#325).

* `dir_copy()` works when `path` has length >1 (#360).

# fs 1.5.1

* Gábor Csárdi is now the maintainer.

* fs is now licensed as MIT (#301).

* `dir_create()` now restores the previous umask (#293)

* `file_exists()` is now much faster (#295)

* `options(fs.fs_path.shorten)` can now be used to control how paths are shortened in tibbles.
  The default value is "front", valid alternatives are "back", "middle" and "abbreviate". (#335)

* `options(fs.use_tibble = FALSE)` can now be used to disable use of tibbles (#295).

* `path_tidy()` now works with non-UTF8 encoded paths (@shrektan, #321).

# fs 1.5.0

* The libuv release used by fs was updated to 1.38.1

* `dir_create()` now consults the process umask so the mode during directory creation works like `mkdir` does (#284).

* `fs_path`, `fs_bytes` and `fs_perms` objects are now compatible with vctrs 0.3.0 (#266)

* `fs_path` objects now sort properly when there is a mix of ASCII and unicode elements (#279)


# fs 1.4.2

* `file_info(..., follow = TRUE)`, `is_dir()`, and `is_file()`
  follow relative symlinks in non-current directories (@heavywatal, #280)

* `dir_map()` now grows its internal list safely, the 1.4.0 release introduced an unsafe regression (#268)

* `file_info()` returns a tibble if the tibble package is installed, and subsets work when it is a `data.frame` (#265)

* `path_real()` always fails if the file does not exist. Thus it can no longer
be used to resolve symlinks further up the path hierarchy for files that do not
yet exist. This reverts the feature introduced in 1.2.7 (#144, #221, #231)

# fs 1.4.1

* Fix compilation on Solaris.

# fs 1.4.0

* `[[.fs_path`, `[[.fs_bytes` and `[[.fs_perms` now preserve their classes after subsetting (#254).

* `path_has_parent()` now recycles both the `path` and `parent` arguments (#253).

* `path_ext_set()` now recycles both the `path` and `ext` arguments (#250).

* Internally fs no longer depends on Rcpp

# fs 1.3.2

* fs now passes along `CPPFLAGS` during compilation of libuv, fixing an issue that could
  prevent compilation from source on macOS Catalina. (@kevinushey, #229)

* fs now compiles on alpine linux (#210)

* `dir_create()` now works with absolute paths and `recurse = FALSE` (#204).

* `dir_tree()` now works with paths that need tilde expansion (@dmurdoch, @jennybc, #203).

* `file_info()` now returns file sizes with the proper classes ("fs_bytes" and "numeric"), rather than just "fs_bytes" (#239)

* `get_dirent_type()` gains a `fail` argument (@bellma-lilly, #219)

* `is_dir()`, `is_file()`, `is_file_empty()` and `file_info()` gain a `follow` argument, to follow links and return information about the linked file rather than the link itself (#198)

* `path()` now follows "tidy" recycling rules, namely only consistent or length 1 inputs are recycled. (#238)

* `path()` now errors if the path given or constructed will exceed `PATH_MAX` (#233).

* `path_ext_set()` now works with multiple paths (@maurolepore, #208).

# fs 1.3.1

* Fix missed test with UTF-8 characters, which now passes on a strict Latin-1 locale.

* Fix undefined behavior when casting -1 to `size_t`.

# fs 1.3.0

## Breaking changes

* `dir_ls()`, `dir_map()`, `dir_walk()`, `dir_info()` and `dir_tree()` gain a
  `recurse` argument, which can be either a `TRUE` or `FALSE` (as was supported
  previously) _or_ a number of levels to recurse. The previous argument
  `recursive` has been deprecated.

## New features

* `dir_copy()` gains a `overwrite` argument, to overwrite a given directory
  (@pasipasi123, #193)

## Minor improvements and fixes

* `dir_create()` now throws a more accurate error message when you try to
  create a directory in a non-writeable location (#196).

* `fs_path` objects now always show 10 characters by default when printed in
  tibbles (#191).

* `path_file()`, `path_dir()` and `path_ext()` now return normal character
  vectors rather than tidy paths (#194).

* `path_package()` now works with paths in development packages automatically
  (#175).

* tests now pass successfully when run in strict Latin-1 locale

# fs 1.2.7

## New features

* `file_size()` function added as a helper for `file_info("file")$size` (#171)

* `is_file_empty()` function added to test for empty files` (#171)

* `dir_tree()` function added to print a command line representation of a
  directory tree, analogous to the unix `tree` program (#82).

* Add a comparison vignette to quickly compare base R, fs and shell
  alternatives (@xvrdm, #168).

## Minor improvements and fixes

* `path_ext_set()` and `file_temp()` now treat extensions with a leading `.`
  and those without equally. e.g. `path_ext_set("foo", ext = "bar")` and
  `path_ext_set("foo", ext = ".bar")` both result in "foo.bar"

* Tidy paths are now always returned with uppercase drive letters on Windows (#174).

* `format.bench_bytes()` now works with `str()` in R 3.5.1+ (#155).

* `path_ext()`, `path_ext_remove()`, and `path_ext_set()` now work on paths
  with no extension, and `file_temp()` now prepends a `.` to the file extension
  (#153).

* Link with -pthread by default and fix on BSD systems (#128, #145, #146).

* `file_chown()` can now take a `group_id` parameter as character (@cderv, #162).

* Parameter `browser` in `file_show()` now works as described in the documentation (@GegznaV, #154).

* `path_real()` now works even if the file does not exist, but there are
  symlinks further up the path hierarchy (#144).

* `colourise_fs_path()` now returns paths uncolored if the colors argument /
  `LS_COLORS` is malformed (#135).

# fs 1.2.6

* This is a small bugfix only release.

* `file_move()` now fall back to copying, then removing files when moving files
  between devices (which would otherwise fail) (#131, https://github.com/r-lib/usethis/issues/438).

* Fix for a double free when using `warn = TRUE` (#132)

# fs 1.2.5

* Patch release to fix tests which left files in the R session directory

# fs 1.2.4

## New Features

* New `path_wd()` generates paths from the current working directory (#122).

* New `path_has_parent()` determines if a path has a given parent (#116).

* New `file_touch()` used to change access and modification times for a file (#98).

* `dir_ls()`, `dir_map()`, `dir_walk()`, `dir_info()` and `file_info()` gain a
  `fail` parameter, to signal warnings rather than errors if they are called on
  a path which is unavailable due to permissions or locked resources (#105).

## Minor improvements and fixes

* `path_tidy()` now always includes a trailing slash for the windows root
  directory, e.g. `C:/` (#124).

* `path_ext()`, `path_ext_set()` and `path_ext_remove()` now handle paths with
  non-ASCII characters (#120).

* `fs_path` objects now print (without colors) even if the user does not have
  permission to stat them (#121).

* compatibility with upcoming gcc 8 based Windows toolchain (#119)

# fs 1.2.3

## Features

* Experimental support for `/` and `+` methods for `fs_path` objects (#110).

* `file_create()` and `dir_create()` now take `...`, which is passed to
  `path()` to make construction a little nicer (#80).

## Bugfixes

* `path_ext()`, `path_ext_set()` and `path_ext_remove()` now handle paths with
  directories including hidden files without extensions (#92).

* `file_copy()` now copies files into the directory if the target is a
  directory (#102).

# fs 1.2.2

## Features

* fs no longer needs a C++11 compiler, it now works with compilers which
  support only C++03 (#90).

## Bugfixes

* `fs_path` `fs_bytes` and `fs_perm` objects now use `methods::setOldClass()`
  so that S4 dispatch to their base classes works as intended (#91).

* Fix allocation bug in `path_exists()` using `delete []` when we should have
  used `free()`.

# fs 1.2.1

## Features

* `path_abs()` gains a `start` argument, to specify where the absolute path
  should be calculated from (#87).

## Bugfixes

* `path_ext()` now returns `character()` if given 0 length inputs (#89)

* Fix for a memory issue reported by ASAN and valgrind.

# fs 1.2.0

## Breaking changes

* `path_expand()` and `path_home()` now use `USERPROFILE` or
  `HOMEDRIVE`/`HOMEPATH` as the user home directory on Windows. This differs
  from the definition used in `path.expand()` but is consistent with
  definitions from other programming environments such as python and rust. This
  is also more compatible with external tools such as git and ssh, both of
  which put user-level files in `USERPROFILE` by default. To mimic R's (and
  previous) behavior there are functions `path_expand_r()` and `path_home_r()`.

* Handling missing values are more consistent. In general `is_*` functions
  always return `FALSE` for missing values, `path_*` functions always propagate
  NA values (NA inputs become NA outputs) and `dir_*` `file_*` and `link_*`
  functions error with NA inputs.

* fs functions now preserve tildes in their outputs. Previously paths were
  always returned with tildes expanded. Users can use `path_expand()` to expand
  tildes if desired.

## Bugfixes

* Fix crash when a files user or group id did not exist in the respective
  database (#84, #58)
* Fix home expansion on systems without readline (#60).
* Fix propagation of NA values in `path_norm()` (#63).

## Features

* `file_chmod()` is now vectorized over both of its arguments (#71).
* `link_create()` now fails silently if an identical link already exists (#77).
* `path_package()` function created as an analog to `system.file()` which
  always fails if the package or file does not exist (#75)

# fs 1.1.0

## Breaking changes

* Tidy paths no longer expand `~`.

* Filesystem modification functions now error for NA inputs. (#48)

* `path()` now returns 0 length output if given any 0 length inputs (#54).

## New features

* Removed the autotool system dependency on non-windows systems.

## Bugfixes

* `dir_delete()` now correctly expands paths (#47).

* `dir_delete()` now correctly deletes hidden files and directories (#46).

* `link_path()` now checks for an error before trying to make a string,
  avoiding a crash (#43).

* libuv return paths now marked as UTF-8 strings in C code, fixing encoding
  issues on windows. (#42)

* `dir_copy()` now copies the directory inside the target if the target is a
  directory (#51).

* `dir_copy()` now works correctly with absolute paths and no longer removes
  files when `overwrite = TRUE`.

# fs 1.0.0

* Removed the libbsd system dependency on linux
* Initial release
* Added a `NEWS.md` file to track changes to the package.
