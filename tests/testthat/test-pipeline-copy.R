# `pipeline_find()` copies an installed pipeline to a folder of the R process,
# and `pipeline_fork()` copies a pipeline to a new place. Every new RAVE session
# does both for every pipeline, so how often they copy decides how long a
# session takes to start, above all on Windows.
#
# R copies files with different code on Windows than on Linux and macOS, so
# these tests make the same checks on all three. They compare each copy with its
# source on the same system: contents, permissions and dates. They normalize
# paths before comparing them, because the temporary folder can have two names,
# as on the Windows and macOS machines of GitHub.

# Writes a small pipeline to `path`, with files at the top level and in nested
# folders, and returns the names of the files. Each file has its own content and
# its own date in the past, so a copy that mixes up files or drops dates shows.
# The dates are half a second past a full second, so that rounding on some file
# system cannot turn them into another second.
write_small_pipeline <- function(path) {
  files <- list(
    "common.R" = c(
      'target_name <- "copydemo"',
      'target_script <- "make-copydemo.R"',
      'target_directory <- "shared"'
    ),
    "make-main.R" = "list()",
    "make-copydemo.R" = "list()  # copydemo",
    "settings.yaml" = "n: 100",
    "R/shared-functions.R" = "copydemo_function <- function() { 1 }",
    "R/nested/deep/notes.txt" = "deep",
    "data/table (final copy).csv" = "x,y",
    "data/empty.txt" = character(0),
    # Every byte, also those that end a line or a text file on Windows, and more
    # bytes than R copies in one step
    "data/all-bytes.bin" = rep(as.raw(0:255), 300)
  )
  paths <- file.path(path, names(files))
  for (i in seq_along(files)) {
    dir.create(dirname(paths[[i]]), showWarnings = FALSE, recursive = TRUE)
    if (is.raw(files[[i]])) {
      writeBin(files[[i]], paths[[i]])
    } else {
      writeLines(files[[i]], paths[[i]])
    }
  }
  dates <- as.POSIXct("2020-02-03 04:05:06.5", tz = "UTC") + 86400 * seq_along(files)
  if (!all(Sys.setFileTime(paths, dates))) {
    stop("Cannot set the dates of the files in ", path)
  }
  names(files)
}

# Installs the small pipeline under `root` and returns the folder with its
# files, which `versions.yaml` names
install_small_pipeline <- function(root) {
  installed <- file.path(root, "copydemo", "0.0.1")
  write_small_pipeline(installed)
  writeLines(c("Package: copydemo", "Version: 0.0.1"),
             file.path(root, "copydemo", "versions.yaml"))
  installed
}

# What a copy has in common with its source: one line for each file under `path`.
# A failed comparison shows the lines that differ, with the names of the files.
describe_files <- function(path, dates = TRUE) {
  files <- list.files(path, all.files = TRUE, recursive = TRUE)
  paths <- file.path(path, files)
  lines <- sprintf("%.0f bytes, md5 %s, mode %s", file.size(paths),
                   tools::md5sum(paths), format(file.mode(paths)))
  if (dates) {
    lines <- paste0(lines, ", ", format(file.mtime(paths), "%Y-%m-%d %H:%M:%S", tz = "UTC"))
  }
  stats::setNames(lines, files)
}

# `fun` of ravepipeline, copying files for real and recording in `log$from`
# the files and folders that each of its `file.copy()` calls was given.
# `...` replaces other functions that `fun` calls.
record_copies <- function(fun, log, ...) {
  log$from <- list()
  enclosure <- list2env(list(...), parent = environment(fun))
  enclosure$file.copy <- function(from, ...) {
    log$from[[length(log$from) + 1L]] <- from
    base::file.copy(from, ...)
  }
  environment(fun) <- enclosure
  fun
}

# `pipeline_find()` as in a new R process, whose own folder is `session`
find_in_session <- function(session, log = new.env()) {
  record_copies(pipeline_find, log, temporary_session_root = function() session)
}

test_that("pipeline_find() copies an installed pipeline to the session folder once", {
  root <- tempfile("ravepipeline-find-")
  on.exit({ unlink(root, recursive = TRUE, force = TRUE) }, add = TRUE)
  installed <- install_small_pipeline(root)
  session <- file.path(root, "session")

  log <- new.env()
  find <- find_in_session(session, log)

  with_targets_user_env({
    path <- find("copydemo", root_path = root)
    expect_equal(normalizePath(path), normalizePath(file.path(session, "pipelines", "copydemo")))
    expect_identical(describe_files(path, dates = FALSE), describe_files(installed, dates = FALSE))

    # The items at the top level of the pipeline, each copied once
    copied <- unlist(log$from)
    expect_setequal(basename(copied), list.files(installed))
    expect_identical(anyDuplicated(copied), 0L)

    # Later calls in the same R process use that copy
    n_calls <- length(log$from)
    expect_identical(find("copydemo", root_path = root), path)
    expect_length(log$from, n_calls)
  })
})

test_that("pipeline_find() copies a read-only installation without warnings", {
  # As when an administrator installs the pipelines for all users. Copying a
  # read-only file a second time fails, because the first copy is read-only too.
  root <- tempfile("ravepipeline-readonly-")
  on.exit({ unlink(root, recursive = TRUE, force = TRUE) }, add = TRUE)
  installed <- install_small_pipeline(root)
  files <- file.path(installed, list.files(installed, recursive = TRUE))
  writable <- file.mode(files)
  Sys.chmod(files, "0444")
  expect_true(all(file.mode(files) != writable))

  find <- find_in_session(file.path(root, "session"))
  with_targets_user_env({
    expect_no_warning(path <- find("copydemo", root_path = root))
  })
  expect_identical(describe_files(path, dates = FALSE), describe_files(installed, dates = FALSE))
})

test_that("pipeline_fork() copies files with their contents and dates, one folder at a time", {
  root <- tempfile("ravepipeline-fork-")
  on.exit({ unlink(root, recursive = TRUE, force = TRUE) }, add = TRUE)
  src <- file.path(root, "source")
  files <- write_small_pipeline(src)

  # Left out by the default policy, or because they are hidden
  dir.create(file.path(src, "shared", "objects"), recursive = TRUE)
  for (file in c("main.html", ".hidden", "R/.hidden", "shared/objects/x")) {
    writeLines("not copied", file.path(src, file))
  }

  log <- new.env()
  fork <- record_copies(pipeline_fork, log)
  dest <- fork(src = src, dest = file.path(root, "forked"))

  expect_equal(dest, normalizePath(file.path(root, "forked")))
  expect_identical(describe_files(dest)[files], describe_files(src)[files])
  expect_setequal(names(describe_files(dest)), c(files, "_fork_info"))
  expect_length(log$from, length(unique(dirname(files))))

  # Copying to the same place again replaces the older files
  writeLines("n: 200", file.path(src, "settings.yaml"))
  fork(src = src, dest = dest)
  expect_identical(readLines(file.path(dest, "settings.yaml")), "n: 200")
})

test_that("pipeline_fork() keeps the permissions of the files", {
  root <- tempfile("ravepipeline-permissions-")
  on.exit({ unlink(root, recursive = TRUE, force = TRUE) }, add = TRUE)
  src <- file.path(root, "source")
  files <- write_small_pipeline(src)

  # Windows knows read-only files, but takes the other permissions from the name
  # of the file. The dates are left out: on Windows, older versions of R do not
  # copy the date of a read-only file.
  Sys.chmod(file.path(src, "settings.yaml"), "0444")
  Sys.chmod(file.path(src, "R/shared-functions.R"), "0755")
  expect_gt(length(unique(file.mode(file.path(src, files)))), 1L)

  expect_no_warning(dest <- pipeline_fork(src = src, dest = file.path(root, "forked")))
  expect_identical(describe_files(dest, dates = FALSE)[files], describe_files(src, dates = FALSE)[files])
})

test_that("pipelines are copied from and to folders with spaces and accented letters", {
  # As in the home folders of many users
  skip_if_not(l10n_info()[["UTF-8"]], "This locale has no accented letters")
  root <- tempfile("ravepipeline-names-")
  on.exit({ unlink(root, recursive = TRUE, force = TRUE) }, add = TRUE)
  home <- file.path(root, "Ren\u00e9 (RAVE data)")
  installed <- install_small_pipeline(home)

  with_targets_user_env({
    path <- find_in_session(file.path(home, "session"))("copydemo", root_path = home)
  })
  expect_identical(describe_files(path, dates = FALSE), describe_files(installed, dates = FALSE))

  dest <- pipeline_fork(src = installed, dest = file.path(home, "forked"))
  files <- names(describe_files(installed))
  expect_identical(describe_files(dest)[files], describe_files(installed)[files])
})

# Copies the pipeline in the folder `dir` onto itself, with that folder written
# as `path`: once as `src` and once as `dest`. Expects an error, and that no file
# changes, since copying a file onto itself empties it.
expect_own_folder_refused <- function(path, dir) {
  for (args in list(list(src = path, dest = dir), list(src = dir, dest = path))) {
    write_small_pipeline(dir)
    before <- describe_files(dir)
    call <- sprintf("pipeline_fork(src = \"%s\", dest = \"%s\")", args$src, args$dest)
    expect_error(do.call(pipeline_fork, args), "folder of the pipeline itself", label = call)
    expect_identical(describe_files(dir), before, label = paste("Files after", call))
  }
}

test_that("pipeline_fork() refuses to copy a pipeline onto its own folder", {
  with_targets_project(function(root) {
    dir <- file.path(root, "pipeline")
    write_small_pipeline(dir)
    setwd(dir)

    expect_own_folder_refused(dir, dir)
    # `src` is "." when `RAVE_PIPELINE` is not set, as in a pipeline that saves
    # itself while it runs
    expect_own_folder_refused(".", dir)
    expect_own_folder_refused(getwd(), dir)
    expect_own_folder_refused(file.path(dir, "R", ".."), dir)

    # Windows, and macOS by default, ignore upper and lower case
    if (dir.exists(toupper(dir))) {
      expect_own_folder_refused(toupper(dir), dir)
    }
    # Windows has short names too, such as "RUNNER~1"
    if (.Platform$OS.type == "windows") {
      expect_own_folder_refused(utils::shortPathName(dir), dir)
    }
  })
})

test_that("pipeline_fork() refuses to copy a pipeline onto its own folder through a link", {
  with_targets_project(function(root) {
    dir <- file.path(root, "pipeline")
    write_small_pipeline(dir)
    link <- file.path(root, "link")
    # On Windows a junction, which needs no special rights
    make_link <- if (.Platform$OS.type == "windows") Sys.junction else file.symlink
    skip_if_not(suppressWarnings(make_link(dir, link)), "No links in the temporary folder")

    expect_own_folder_refused(link, dir)
  })
})
