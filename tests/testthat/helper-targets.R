# Helpers for the `targets` tests: test-targets-api.R, test-targets-contract.R
# and test-pipeline-targets.R.
#
# Those tests run on CRAN on purpose. ravepipeline depends on how `targets`
# builds, stores and reads pipelines; when a `targets` release changes that,
# the reverse-dependency check of `targets` should fail here, before RAVE users
# meet the change.
#
# Every helper writes only under `tempdir()` and undoes what it changes: the
# working directory, environment variables, `targets` options and the folders
# it creates. Sourcing this file has no side effects.

# Environment variables that change how `targets` behaves, unset while a test
# runs so that `targets` behaves as in a user's session. This includes
# `_R_CHECK_PACKAGE_NAME_`: `targets` 1.12.1 skips its trust check while
# `R CMD check` runs, so without unsetting it the checks would never see what
# users see.
targets_user_envvars <- function() {
  c(
    "_R_CHECK_PACKAGE_NAME_" = NA_character_,
    TAR_ASK = NA_character_,
    TAR_ACTIVE = NA_character_,
    TAR_WARN = NA_character_,
    TAR_PROJECT = NA_character_,
    TAR_CONFIG = NA_character_
  )
}

with_targets_user_env <- function(code) {
  with_envvar(targets_user_envvars(), code)
}

# Points the user folders that `R_user_dir()` reads first (config, data and
# cache) at a new temporary folder while `code` runs, then deletes that folder.
# `PipelineTools` writes its preferences under the config folder, and child
# processes inherit these variables.
with_temp_user_dirs <- function(code) {
  root <- tempfile("ravepipeline-userdirs-")
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  on.exit({
    unlink(root, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  with_envvar(
    c(
      R_USER_CONFIG_DIR = file.path(root, "config"),
      R_USER_DATA_DIR = file.path(root, "data"),
      R_USER_CACHE_DIR = file.path(root, "cache")
    ),
    code
  )
}

# Evaluates `expr` without printing its output or messages; returns its value
quietly <- function(expr) {
  value <- NULL
  utils::capture.output(type = "message", {
    invisible(utils::capture.output({
      value <- expr
    }))
  })
  value
}

# Runs `fun(dir)` with the working directory set to a new temporary folder,
# then restores the working directory, resets the `targets` options that a
# target script may have set, and deletes the folder
with_targets_project <- function(fun) {
  dir <- tempfile("ravepipeline-targets-")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir <- normalizePath(dir)
  owd <- setwd(dir)
  on.exit({
    setwd(owd)
    targets::tar_option_reset()
    unlink(dir, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  fun(dir)
}

# `with_targets_project()` in a session that looks like a user's
with_user_targets_project <- function(fun) {
  with_temp_user_dirs(with_targets_user_env(with_targets_project(fun)))
}

# Writes a target script from target calls made by `generate_target()`, the
# way `rave_knitr_build()` writes the make script of a pipeline
write_targets_script <- function(calls, path = "_targets.R") {
  calls <- vapply(calls, function(call) {
    paste(deparse(call), collapse = "\n")
  }, FUN.VALUE = "")
  writeLines(c("list(", paste(calls, collapse = ",\n"), ")"), path)
  invisible(path)
}

# A target as RAVE pipelines define it. `format = NA` is the default format of
# ravepipeline, a custom `tar_format()`
make_target <- function(expr, export, deps = character(0), format = NA,
                        pattern = NULL) {
  generate_target(expr, export = export, format = format, deps = deps,
                  pattern = pattern)
}

# `tar_make()` in this R session, without output. A new `envir` keeps the
# objects of the test out of the pipeline.
tar_make_here <- function(..., reporter = "silent") {
  targets::tar_make(
    ..., reporter = reporter, callr_function = NULL,
    envir = new.env(parent = globalenv())
  )
}

# Reads a target the way ravepipeline does, with the trust check of `targets`
# turned off
read_trusted <- function(name, ...) {
  with_envvar(c(TAR_ASK = "false"), targets::tar_read_raw(name, ...))
}

# The specification of one pipeline target, as `rave_knitr_build()` takes it.
# Explicit `deps` mean neither `knitr`, `pandoc` nor `globals` is needed.
pipeline_spec <- function(export, code, deps = character(0)) {
  list(
    export = export, code = code, deps = deps, language = "R",
    label = export, cue = "thorough"
  )
}

# Targets of a small pipeline. `input_data` and `plot_data` use the default
# format of ravepipeline; `n`, `pch` and `col` are inputs from the
# `settings.yaml` of the "rmd-bare" template (100, 16 and "steelblue").
bare_pipeline_specs <- function(...) {
  c(
    list(
      pipeline_spec(
        "input_data", "input_data <- stats::runif(n)", deps = "n"
      ),
      pipeline_spec(
        "plot_data", "plot_data <- list(x = input_data, pch = pch, col = col)",
        deps = c("input_data", "pch", "col")
      )
    ),
    list(...)
  )
}

# Creates a pipeline from the "rmd-bare" template under a temporary root,
# writes its make script from `specs`, builds its `_targets.yaml`, runs
# `fun(pipe_dir)`, then restores the working directory and the `targets`
# options and deletes the root
with_bare_pipeline <- function(fun, specs = bare_pipeline_specs(),
                               name = "tardemo") {
  root <- tempfile("ravepipeline-pipelines-")
  dir.create(root, recursive = TRUE, showWarnings = FALSE)
  owd <- getwd()
  on.exit({
    setwd(owd)
    targets::tar_option_reset()
    unlink(root, recursive = TRUE, force = TRUE)
  }, add = TRUE)
  pipe_dir <- pipeline_create_template(
    root_path = root, pipeline_name = name, overwrite = TRUE,
    activate = FALSE, template_type = "rmd-bare"
  )
  setwd(pipe_dir)
  quietly(rave_knitr_build(specs, sprintf("make-%s.R", name)))
  setwd(owd)
  pipeline_build(pipe_dir)
  fun(pipe_dir)
}

# `with_bare_pipeline()` in a session that looks like a user's
with_user_bare_pipeline <- function(fun, specs = bare_pipeline_specs()) {
  with_temp_user_dirs(with_targets_user_env(
    with_bare_pipeline(fun, specs = specs)
  ))
}
