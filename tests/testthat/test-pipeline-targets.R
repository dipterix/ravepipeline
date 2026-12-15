# End-to-end tests: build a small pipeline from the "rmd-bare" template and run,
# read and evaluate it through ravepipeline, the way RAVE modules do. Each test
# runs in a session that looks like a user's (see helper-targets.R), with the
# user folders redirected to a temporary folder. These tests run on CRAN on
# purpose: when a `targets` release breaks how RAVE pipelines run, its
# reverse-dependency check fails here.

run_vanilla <- function(pipe_dir, ...) {
  quietly(pipeline_run_bare(pipe_dir, scheduler = "none", type = "vanilla", ...))
}

envvars_after_run <- function() {
  Sys.getenv(c("TAR_ASK", "RAVE_PIPELINE_ACTIVE"), unset = NA)
}

test_that("pipeline_run_bare() returns the values, and pipeline_read() reads them back", {
  res <- with_user_bare_pipeline(function(pipe_dir) {
    wd <- getwd()
    values <- run_vanilla(pipe_dir)
    after_run <- envvars_after_run()
    list(
      values = values,
      after_run = after_run,
      one = pipeline_read("input_data", pipe_dir = pipe_dir),
      two = pipeline_read(c("input_data", "plot_data"), pipe_dir = pipe_dir),
      unknown = pipeline_read("no_such_target", pipe_dir = pipe_dir,
                              ifnotfound = "not found"),
      after_read = Sys.getenv("TAR_ASK", unset = NA),
      same_wd = identical(getwd(), wd)
    )
  })
  expect_length(res$values$input_data, 100L)
  expect_equal(
    res$values$plot_data,
    list(x = res$values$input_data, pch = 16L, col = "steelblue")
  )
  # In a non-interactive session these reads returned NULL when `targets`
  # 1.12.1 could not ask whether to trust the data store
  expect_identical(res$one, res$values$input_data)
  expect_identical(res$two, res$values[c("input_data", "plot_data")])
  expect_identical(res$unknown, "not found")
  # `TAR_ASK` is set only while ravepipeline runs and reads
  expect_identical(unname(res$after_run), c(NA_character_, NA_character_))
  expect_identical(res$after_read, NA_character_)
  expect_true(res$same_wd)
})

test_that("pipeline_eval(shortcut = TRUE) loads built targets instead of rebuilding them", {
  res <- with_user_bare_pipeline(function(pipe_dir) {
    built <- run_vanilla(pipe_dir)
    env <- quietly(pipeline_eval(
      names = "plot_data", pipe_dir = pipe_dir, shortcut = TRUE
    ))
    list(
      built = built, input_data = env$input_data, plot_data = env$plot_data,
      after = envvars_after_run()
    )
  })
  expect_length(res$built$input_data, 100L)
  # `input_data` draws random numbers: equal values mean it was loaded
  expect_identical(res$input_data, res$built$input_data)
  expect_identical(res$plot_data, res$built$plot_data)
  expect_identical(unname(res$after), c(NA_character_, NA_character_))
})

test_that("pipeline_run() runs in this session, and its result reads the values", {
  res <- with_user_bare_pipeline(function(pipe_dir) {
    result <- quietly(pipeline_run(
      pipe_dir, scheduler = "none", type = "vanilla", async = FALSE
    ))
    list(
      status = result$status,
      values = quietly(result$get_values()),
      read = pipeline_read("input_data", pipe_dir = pipe_dir),
      after = envvars_after_run()
    )
  })
  expect_identical(res$status, "finished")
  expect_length(res$values$input_data, 100L)
  expect_identical(res$values$input_data, res$read)
  expect_identical(unname(res$after), c(NA_character_, NA_character_))
})

test_that("PipelineTools runs, reads and evaluates a pipeline", {
  res <- with_user_bare_pipeline(function(pipe_dir) {
    pipe <- pipeline_from_path(pipe_dir)
    values <- quietly(pipe$run(scheduler = "none", type = "vanilla"))
    eval_env <- quietly(pipe$eval("plot_data", env = new.env(), shortcut = TRUE))
    list(
      values = values,
      read = pipe$read("input_data"),
      subset = pipe[c("input_data", "n")],
      evaluated = eval_env$input_data,
      details = pipe$progress("details"),
      summary = pipe$progress("summary"),
      result_table = pipe$result_table
    )
  })
  expect_length(res$read, 100L)
  expect_identical(res$read, res$values$input_data)
  expect_identical(res$subset$input_data, res$read)
  expect_equal(res$subset$n, 100L)
  expect_identical(res$evaluated, res$read)
  expect_true(all(c("input_data", "plot_data") %in% res$details$name))
  expect_equal(res$summary$errored, 0)
  expect_s3_class(res$result_table, "data.frame")
  expect_true(all(c("input_data", "plot_data") %in% res$result_table$name))
})

test_that("a failing target stops pipeline_run_bare() with the error of the target", {
  specs <- bare_pipeline_specs(
    pipeline_spec("bad", "bad <- stop(\"ravepipeline-boom-xyz\")")
  )
  res <- with_user_bare_pipeline(specs = specs, function(pipe_dir) {
    error <- tryCatch(run_vanilla(pipe_dir), error = function(e) e)
    list(error = error, after = envvars_after_run())
  })
  expect_s3_class(res$error, "error")
  expect_match(conditionMessage(res$error), "ravepipeline-boom-xyz", fixed = TRUE)
  expect_identical(unname(res$after), c(NA_character_, NA_character_))
})

test_that("pipeline_vartable() and related functions describe a pipeline", {
  all_names <- c(
    "settings_path", "settings", "n", "pch", "col", "input_data", "plot_data"
  )
  res <- with_user_bare_pipeline(function(pipe_dir) {
    before <- list(
      vartable = pipeline_vartable(pipe_dir = pipe_dir),
      hasname = pipeline_hasname("input_data", pipe_dir = pipe_dir)
    )
    run_vanilla(pipe_dir, return_values = FALSE)
    list(
      before = before,
      vartable = pipeline_vartable(pipe_dir = pipe_dir),
      summary = pipeline_progress(pipe_dir = pipe_dir, method = "summary"),
      details = pipeline_progress(pipe_dir = pipe_dir, method = "details"),
      hasname = pipeline_hasname(c("input_data", "no_such_target"), pipe_dir = pipe_dir),
      names = pipeline_target_names(pipe_dir = pipe_dir),
      deps = pipeline_dep_targets("plot_data", pipe_dir = pipe_dir),
      deps_skipped = pipeline_dep_targets(
        "plot_data", skip_names = "input_data", pipe_dir = pipe_dir
      )
    )
  })
  expect_null(res$before$vartable)
  expect_false(res$before$hasname)
  expect_true(all(c("input_data", "plot_data") %in% res$vartable$name))
  expect_equal(res$summary$completed, length(all_names))
  expect_equal(res$summary$errored, 0)
  expect_setequal(res$details$name, all_names)
  expect_identical(res$hasname, c(TRUE, FALSE))
  expect_setequal(unname(res$names), all_names)
  expect_setequal(as.vector(res$deps), all_names)
  expect_setequal(as.vector(res$deps_skipped), c("pch", "col", "plot_data"))
  expect_setequal(
    attr(res$deps_skipped, "skipped"),
    c("settings_path", "settings", "n", "input_data")
  )
})

test_that("pipeline_clean() removes the results, and reads then return ifnotfound", {
  res <- with_user_bare_pipeline(function(pipe_dir) {
    run_vanilla(pipe_dir, return_values = FALSE)
    store <- file.path(pipe_dir, "shared")
    had_store <- dir.exists(store)
    pipeline_clean(pipe_dir, destroy = "all")
    list(
      had_store = had_store,
      has_store = dir.exists(store),
      read = quietly(pipeline_read("input_data", pipe_dir = pipe_dir, ifnotfound = "gone")),
      hasname = pipeline_hasname("input_data", pipe_dir = pipe_dir)
    )
  })
  expect_true(res$had_store)
  expect_false(res$has_store)
  expect_identical(res$read, "gone")
  expect_false(res$hasname)
})

test_that("pipeline_debug() loads built targets and evaluates the others", {
  res <- with_user_bare_pipeline(function(pipe_dir) {
    built <- run_vanilla(pipe_dir)
    env <- new.env(parent = globalenv())
    quietly(pipeline_debug(
      quick = TRUE, env = env, pipe_dir = pipe_dir,
      skip_names = c("settings_path", "settings", "n", "pch", "col", "input_data")
    ))
    list(
      built = built, input_data = env$input_data, plot_data = env$plot_data,
      after = Sys.getenv("TAR_ASK", unset = NA)
    )
  })
  expect_length(res$built$input_data, 100L)
  expect_identical(res$input_data, res$built$input_data)
  expect_identical(res$plot_data, res$built$plot_data)
  expect_identical(res$after, NA_character_)
})

test_that("pipeline_run_bare(type = 'callr') builds the pipeline in a child process", {
  res <- with_user_bare_pipeline(function(pipe_dir) {
    values <- quietly(pipeline_run_bare(pipe_dir, scheduler = "none", type = "callr"))
    list(values = values, read = pipeline_read("input_data", pipe_dir = pipe_dir))
  })
  expect_length(res$values$input_data, 100L)
  expect_identical(res$read, res$values$input_data)
})
