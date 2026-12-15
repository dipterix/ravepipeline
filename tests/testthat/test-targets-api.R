# The `targets` functions and internals that ravepipeline calls, with the
# arguments it passes (R/pipeline-run.R, R/pipeline-tools.R, R/pipeline-docs.R,
# R/pipeline-knitr.R, R/pipeline-serializers*.R, R/class-PipelineTools.R and
# the pipeline templates under inst/rave-pipelines). These tests run on CRAN on
# purpose: when a `targets` release removes or renames one of them, its
# reverse-dependency check fails here.

# An exported function, or one `targets` re-exports such as `all_of()`
targets_export <- function(name) {
  tryCatch(
    getExportedValue("targets", name),
    error = function(e) NULL
  )
}

expect_targets_function <- function(name, args = character(0),
                                    exported = TRUE) {
  if (exported) {
    fun <- targets_export(name)
    expect(
      is.function(fun),
      sprintf("`targets::%s()` is no longer exported; ravepipeline calls it.", name)
    )
  } else {
    fun <- get0(name, envir = asNamespace("targets"), mode = "function",
                inherits = FALSE)
    expect(
      is.function(fun),
      sprintf("`targets` no longer has `%s()`, which ravepipeline calls.", name)
    )
  }
  if (!is.function(fun)) {
    return(invisible())
  }
  missing_args <- args[!args %in% names(formals(fun))]
  expect(
    !length(missing_args),
    sprintf(
      "`targets::%s()` no longer has the argument(s) %s, which ravepipeline passes.",
      name, paste0("`", missing_args, "`", collapse = ", ")
    )
  )
  invisible()
}

test_that("the exported targets functions accept the arguments ravepipeline passes", {
  calls <- list(
    tar_make = c("names", "envir", "callr_function", "reporter"),
    tar_make_future = c("names", "envir", "callr_function", "workers"),
    tar_make_clustermq = c("names", "envir", "callr_function", "workers"),
    tar_read_raw = c("name", "branches", "meta", "store"),
    tar_meta = c("names", "fields", "targets_only", "complete_only", "store"),
    tar_progress = c("names", "fields"),
    tar_progress_summary = character(0),
    tar_exist_meta = character(0),
    tar_destroy = c("destroy", "ask"),
    tar_config_get = "name",
    tar_config_set = c(
      "project", "script", "store", "reporter_make", "reporter_outdated"
    ),
    tar_config_unset = "names",
    tar_target_raw = c(
      "name", "command", "format", "deps", "cue", "pattern", "iteration"
    ),
    tar_cue = "mode",
    tar_format = c("read", "write", "marshal", "unmarshal"),
    tar_option_get = "name",
    tar_option_set = c("packages", "envir"),
    tar_watch = c("targets_only", "display"),
    tar_visnetwork = c("targets_only", "shortcut", "zoom_speed"),
    tar_glimpse = c("targets_only", "shortcut", "zoom_speed"),
    tar_assert_package = "package",
    all_of = character(0)
  )
  for (name in names(calls)) {
    expect_targets_function(name, calls[[name]])
  }

  # ravepipeline passes the first argument of these functions by position
  first_args <- c(
    tar_config_get = "name", tar_config_unset = "names", tar_cue = "mode",
    tar_destroy = "destroy", tar_option_get = "name"
  )
  for (name in names(first_args)) {
    fun <- targets_export(name)
    first <- if (is.function(fun)) names(formals(fun))[[1]] else NA_character_
    expect(
      identical(first, first_args[[name]]),
      sprintf(
        "The first argument of `targets::%s()` is no longer `%s`; ravepipeline passes it by position.",
        name, first_args[[name]]
      )
    )
  }
})

test_that("tar_destroy() and tar_cue() accept the choices ravepipeline passes", {
  clean_choices <- eval(formals(pipeline_clean)$destroy)
  clean_choices <- clean_choices[clean_choices != "preferences"]
  destroy_choices <- eval(formals(targets::tar_destroy)$destroy)
  missing_choices <- clean_choices[!clean_choices %in% destroy_choices]
  expect(
    !length(missing_choices),
    sprintf(
      "`targets::tar_destroy()` no longer accepts destroy = %s, which `pipeline_clean()` passes.",
      paste0("\"", missing_choices, "\"", collapse = ", ")
    )
  )

  for (mode in c("thorough", "always")) {
    cue <- tryCatch(targets::tar_cue(mode), error = function(e) e)
    expect(
      !inherits(cue, "error"),
      sprintf("`targets::tar_cue(\"%s\")` fails; RAVE pipeline targets use it.", mode)
    )
  }
})

test_that("the targets internals ravepipeline uses still exist", {
  # `PipelineTools$read()` changes `tar_runtime$store` so that a running
  # pipeline may read the results of another pipeline
  runtime <- asNamespace("targets")$tar_runtime
  expect(
    is.environment(runtime),
    "`targets:::tar_runtime` is gone; `PipelineTools$read()` changes its `store` field."
  )
  if (is.environment(runtime)) {
    old_store <- runtime$store
    on.exit({
      runtime$store <- old_store
    }, add = TRUE)
    runtime$store <- "ravepipeline-test-store"
    expect_identical(runtime$store, "ravepipeline-test-store")
    runtime$store <- old_store
  }

  # `pipeline_dependency_graph()` in R/pipeline-tools.R draws the pipeline with
  # these internals
  internals <- list(
    pipeline_init = "targets",
    pipeline_get_names = "pipeline",
    meta_init = "path_store",
    progress_init = "path_store",
    glimpse_init = c(
      "pipeline", "meta", "progress", "targets_only", "names", "shortcut",
      "allow", "exclude"
    ),
    inspection_init = c(
      "pipeline", "meta", "progress", "targets_only", "names", "shortcut",
      "allow", "exclude", "outdated"
    ),
    visnetwork_init = c(
      "network", "label", "level_separation", "degree_from", "degree_to",
      "zoom_speed"
    )
  )
  for (name in names(internals)) {
    expect_targets_function(name, internals[[name]], exported = FALSE)
  }
})

test_that("targets errors keep the classes ravepipeline handles", {
  # `make()` in R/pipeline-run.R handles "tar_condition_file",
  # `sanitize_target_error()` handles "tar_condition_run", and R/logger.R has
  # a method for "tar_condition_targets"
  targets_ns <- asNamespace("targets")
  run_error <- tryCatch(
    targets_ns$tar_throw_run("ravepipeline-test"),
    error = function(e) e
  )
  expect_s3_class(run_error, "tar_condition_run")
  expect_s3_class(run_error, "tar_condition_targets")

  file_error <- tryCatch(
    targets_ns$tar_throw_file("ravepipeline-test"),
    error = function(e) e
  )
  expect_s3_class(file_error, "tar_condition_file")
  expect_s3_class(file_error, "tar_condition_targets")
})

test_that("targets still reads the environment variables ravepipeline sets", {
  expect_true(all(
    c("TAR_ACTIVE", "TAR_ASK", "TAR_CONFIG", "TAR_PROJECT", "TAR_WARN") %in%
      targets::tar_envvars()$name
  ))
})
