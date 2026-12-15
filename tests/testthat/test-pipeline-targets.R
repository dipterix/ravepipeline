# End-to-end tests: build a small pipeline from the "rmd-bare" template and run,
# read and evaluate it through ravepipeline, the way RAVE modules do. Each test
# runs in a session that looks like a user's (see helper-targets.R), with the
# user folders redirected to a temporary folder. These tests run on CRAN on
# purpose: when a `targets` release breaks how RAVE pipelines run, its
# reverse-dependency check fails here.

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
      after_read = envvars_after_run(),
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
  # `TAR_ASK` and `TAR_CONFIG` are set only while ravepipeline runs and reads
  expect_envvars_unset(res$after_run)
  expect_envvars_unset(res$after_read)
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
  expect_envvars_unset(res$after)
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
  expect_envvars_unset(res$after)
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
      after = envvars_after_run()
    )
  })
  expect_length(res$built$input_data, 100L)
  expect_identical(res$input_data, res$built$input_data)
  expect_identical(res$plot_data, res$built$plot_data)
  expect_envvars_unset(res$after)
})

test_that("pipeline_run_bare(type = 'callr') builds the pipeline in a child process", {
  res <- with_user_bare_pipeline(function(pipe_dir) {
    values <- quietly(pipeline_run_bare(pipe_dir, scheduler = "none", type = "callr"))
    list(values = values, read = pipeline_read("input_data", pipe_dir = pipe_dir))
  })
  expect_length(res$values$input_data, 100L)
  expect_identical(res$read, res$values$input_data)
})

test_that("activate_pipeline() points TAR_CONFIG at the _targets.yaml of the pipeline, then restores it", {
  res <- with_user_bare_pipeline(function(pipe_dir) {
    config_while_active <- function() {
      activate_pipeline(pipe_dir)
      Sys.getenv("TAR_CONFIG", unset = NA)
    }
    list(
      unset_inside = config_while_active(),
      unset_after = Sys.getenv("TAR_CONFIG", unset = NA),
      user = with_envvar(c(TAR_CONFIG = "users-own.yaml"), list(
        inside = config_while_active(),
        after = Sys.getenv("TAR_CONFIG", unset = NA)
      ))
    )
  })
  # Set explicitly, in case `targets` changes its default
  expect_identical(res$unset_inside, "_targets.yaml")
  expect_identical(res$unset_after, NA_character_)
  expect_identical(res$user$inside, "_targets.yaml")
  expect_identical(res$user$after, "users-own.yaml")
})

test_that("a TAR_CONFIG set by the user does not change the configuration of a pipeline", {
  res <- with_user_bare_pipeline(function(pipe_dir) {
    users_config <- tempfile("users-own-config-", fileext = ".yaml")
    writeLines(c("main:", "  store: users-own-store"), users_config)
    on.exit({
      unlink(users_config)
    }, add = TRUE)
    with_envvar(c(TAR_CONFIG = users_config), {
      catch_value <- function(expr) {
        tryCatch(quietly(expr), error = function(e) e)
      }
      list(
        values = catch_value(pipeline_run_bare(pipe_dir, scheduler = "none", type = "vanilla")),
        read = pipeline_read("input_data", pipe_dir = pipe_dir),
        callr = catch_value(pipeline_run_bare(pipe_dir, scheduler = "none", type = "callr")),
        # `configure.R` deletes `_targets.yaml`, then writes it again with
        # `targets::tar_config_set()`
        built = catch_value(pipeline_build(pipe_dir)),
        own_config = file.exists(file.path(pipe_dir, "_targets.yaml")),
        config_after = Sys.getenv("TAR_CONFIG", unset = NA),
        users_config = users_config,
        users_config_lines = readLines(users_config)
      )
    })
  })
  expect_length(res$values$input_data, 100L)
  expect_length(res$read, 100L)
  expect_identical(res$read, res$values$input_data)
  expect_length(res$callr$input_data, 100L)
  expect_true(isTRUE(res$built))
  expect_true(res$own_config)
  # The configuration file of the user stays as it was, and so does the
  # variable
  expect_identical(res$users_config_lines, c("main:", "  store: users-own-store"))
  expect_identical(res$config_after, res$users_config)
})

test_that("reading a pipeline that has not run yet shows no notice from targets", {
  res <- with_user_bare_pipeline(function(pipe_dir) {
    list(
      read = collect_targets_notices(
        pipeline_read("input_data", pipe_dir = pipe_dir, ifnotfound = "not yet")
      ),
      eval = collect_targets_notices(
        pipeline_eval(names = "plot_data", pipe_dir = pipe_dir)
      ),
      after = envvars_after_run()
    )
  })
  expect_identical(res$read$value, "not yet")
  expect_identical(res$read$notices, character(0))
  expect_length(res$eval$value$plot_data$x, 100L)
  expect_identical(res$eval$notices, character(0))
  # `TAR_WARN` is set only while ravepipeline reads
  expect_envvars_unset(res$after)
})
