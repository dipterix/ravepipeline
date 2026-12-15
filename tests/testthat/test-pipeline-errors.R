# Error tests: when a target fails, the error that ravepipeline raises must
# carry the error of the target, whichever way the pipeline runs. RAVE modules
# show that message to users (`ravedash::error_notification()`); when it is
# lost or replaced, users are left without a clue about what went wrong.
#
# As in test-pipeline-targets.R, each test runs in a session that looks like a
# user's, with the user folders redirected to a temporary folder, and the tests
# run on CRAN on purpose. The two tests that wait on background processes
# through the event loop of `later` do not run on CRAN.

target_error <- "ravepipeline-boom-xyz"

# A pipeline whose target `bad` fails once `input_data` is built
failing_specs <- function() {
  bare_pipeline_specs(
    pipeline_spec(
      "bad", sprintf('bad <- stop("%s")', target_error), deps = "input_data"
    )
  )
}

test_that("the error of a failing target reaches the error of each pipeline run", {
  res <- with_user_bare_pipeline(specs = failing_specs(), function(pipe_dir) {
    pipe <- pipeline_from_path(pipe_dir)
    errors <- list(
      "pipeline_run_bare()" = catch_error(
        pipeline_run_bare(pipe_dir, scheduler = "none", type = "vanilla")
      ),
      "pipeline_run_bare(type = 'callr')" = catch_error(
        pipeline_run_bare(pipe_dir, scheduler = "none", type = "callr")
      ),
      "pipeline_run_bare(scheduler = 'future')" = local({
        old_plan <- future::plan("sequential")
        on.exit({
          future::plan(old_plan)
        }, add = TRUE)
        catch_error(
          pipeline_run_bare(pipe_dir, scheduler = "future", type = "vanilla")
        )
      }),
      "PipelineTools$run()" = catch_error(
        pipe$run(scheduler = "none", type = "vanilla")
      )
    )
    # Modules that run in the main session wait on this promise
    result <- quietly(pipe$run(
      scheduler = "none", type = "vanilla", as_promise = TRUE
    ))
    list(
      errors = errors,
      settled = settle_promise(result$promise),
      status = result$status,
      after = envvars_after_run()
    )
  })
  for (label in names(res$errors)) {
    expect_target_error(res$errors[[label]], target_error, label)
  }
  expect_identical(res$settled$state, "rejected")
  expect_target_error(
    res$settled$reason, target_error,
    "the promise of PipelineTools$run(as_promise = TRUE)"
  )
  expect_identical(res$status, "errored")
  # Set only while the pipeline runs, also when it fails
  expect_envvars_unset(res$after)
})

test_that("pipeline_eval() raises the error of a failing target", {
  res <- with_user_bare_pipeline(specs = failing_specs(), function(pipe_dir) {
    pipe <- pipeline_from_path(pipe_dir)
    list(
      "pipeline_eval()" = catch_error(
        pipeline_eval(names = "bad", pipe_dir = pipe_dir)
      ),
      "PipelineTools$eval()" = catch_error(
        pipe$eval("bad", env = new.env())
      )
    )
  })
  for (label in names(res)) {
    expect_target_error(res[[label]], target_error, label)
  }
})

test_that("the error names the target that failed in this run, not one that failed before", {
  specs <- bare_pipeline_specs(
    pipeline_spec("bad_a", 'bad_a <- stop("error-a-xyz")'),
    pipeline_spec("bad_b", 'bad_b <- stop("error-b-xyz")')
  )
  res <- with_user_bare_pipeline(specs = specs, function(pipe_dir) {
    list(
      first = catch_error(run_vanilla(pipe_dir, names = "bad_a")),
      second = catch_error(run_vanilla(pipe_dir, names = "bad_b"))
    )
  })
  expect_target_error(res$first, "error-a-xyz", "`bad_a`")
  expect_target_error(res$second, "error-b-xyz", "`bad_b`")
  # The metadata of `targets` keeps the error of `bad_a` until `bad_a` runs
  # again
  second <- if (inherits(res$second, "error")) conditionMessage(res$second) else ""
  expect_false(
    grepl("error-a-xyz", second, fixed = TRUE),
    info = paste("The error of `bad_b` names the earlier error of `bad_a`:", second)
  )
})

test_that("the pipeline error keeps the whole message of the target", {
  long_message <- paste(
    c(rep("long-message-word", 40), "end-of-long-message"), collapse = " "
  )
  specs <- bare_pipeline_specs(
    pipeline_spec(
      "bad_lines", 'bad_lines <- stop("first-line-xyz\\nsecond-line-xyz")'
    ),
    pipeline_spec(
      "bad_classed",
      'bad_classed <- rlang::abort("classed-error-xyz", class = "ravepipeline_test_error")'
    ),
    pipeline_spec("bad_long", sprintf('bad_long <- stop("%s")', long_message)),
    pipeline_spec(
      "bad_after_warning",
      'bad_after_warning <- { warning("warning-xyz"); stop("after-warning-xyz") }'
    ),
    pipeline_spec("xs", "xs <- 1:3"),
    pipeline_spec(
      "bad_branch",
      'bad_branch <- if (xs == 2L) stop("branch-error-xyz") else xs',
      deps = "xs", pattern = "map(xs)"
    )
  )
  res <- with_user_bare_pipeline(specs = specs, function(pipe_dir) {
    run <- function(name) {
      catch_error(run_vanilla(pipe_dir, names = name))
    }
    list(
      lines = run("bad_lines"),
      classed = run("bad_classed"),
      long = run("bad_long"),
      after_warning = run("bad_after_warning"),
      branch = run("bad_branch")
    )
  })
  # `targets` may join the lines of a message into one
  expect_target_error(res$lines, "first-line-xyz", "`bad_lines` (line 1 of 2)")
  expect_target_error(res$lines, "second-line-xyz", "`bad_lines` (line 2 of 2)")
  expect_target_error(res$classed, "classed-error-xyz", "`bad_classed` (an error of its own class)")
  expect_target_error(res$long, long_message, "`bad_long` (a long message)")
  expect_target_error(res$after_warning, "after-warning-xyz", "`bad_after_warning` (an error after a warning)")
  expect_target_error(res$branch, "branch-error-xyz", "`bad_branch` (an error in one branch)")
})

test_that("logger_error_condition() passes on the error of the target, which dashboards show", {
  res <- with_user_bare_pipeline(specs = failing_specs(), function(pipe_dir) {
    error <- catch_error(run_vanilla(pipe_dir))
    list(error = error, shown = quietly(logger_error_condition(error)))
  })
  expect_target_error(res$error, target_error, "pipeline_run_bare()")
  # `ravedash::error_notification()` logs the error with
  # `logger_error_condition()`, then shows the `message` of what it returns
  expect_target_error(res$shown, target_error, "logger_error_condition()")
  expect_match(paste(res$shown$message, collapse = "\n"), target_error, fixed = TRUE)
})

test_that("an asynchronous run rejects its promise with the error of the target", {
  skip_on_cran()
  skip_if_not_installed("later")
  res <- with_user_bare_pipeline(specs = failing_specs(), function(pipe_dir) {
    pipe <- pipeline_from_path(pipe_dir)
    # As the notch filter module runs its pipeline
    result <- quietly(pipe$run(
      scheduler = "none", type = "vanilla", async = TRUE, as_promise = TRUE
    ))
    on.exit({
      process <- result$process
      if (inherits(process, "process") && process$is_alive()) {
        process$kill()
      }
    }, add = TRUE)
    # Quietly: the run shows its progress while the promise is pending
    settled <- quietly(settle_promise(result$promise, timeout = 60))
    process_error <- tryCatch({
      result$process$get_result()
      NULL
    }, error = function(e) {
      e
    })
    list(
      settled = settled,
      status = result$status,
      process_error = process_error,
      # The module passes the reason to `ravedash::error_notification()`, which
      # shows the `message` of what `logger_error_condition()` returns
      shown = tryCatch(
        quietly(logger_error_condition(settled$reason)),
        error = function(e) {
          e
        }
      )
    )
  })
  expect_identical(res$settled$state, "rejected")
  expect_identical(res$status, "errored")
  expect_target_error(
    res$process_error, target_error, "the process of pipeline_run(async = TRUE)"
  )
  expect_target_error(
    res$settled$reason, target_error, "the promise of pipeline_run(async = TRUE)"
  )
  expect_match(paste(res$shown$message, collapse = "\n"), target_error, fixed = TRUE)
})

test_that("a pipeline run in a job rejects the promise of the job with the error of the target", {
  skip_on_cran()
  skip_if_not_installed("later")
  res <- with_user_bare_pipeline(specs = failing_specs(), function(pipe_dir) {
    # As `PipelineTools$run_as_task()` and the wavelet module run a pipeline
    job_id <- start_job(
      fun = function(path) {
        pipeline <- asNamespace("ravepipeline")$pipeline_from_path(path)
        pipeline$run(
          async = FALSE, as_promise = FALSE, scheduler = "none",
          type = "vanilla", return_values = FALSE
        )
      },
      fun_args = list(path = pipe_dir),
      packages = "ravepipeline",
      method = "callr"
    )
    on.exit({
      try(remove_job(job_id), silent = TRUE)
    }, add = TRUE)
    quietly(settle_promise(promises::as.promise(job_id), timeout = 60))
  })
  expect_identical(res$state, "rejected")
  expect_target_error(res$reason, target_error, "the promise of a job")
})
