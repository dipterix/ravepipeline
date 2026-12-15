# `targets` behaviors that ravepipeline depends on. Each test builds a small
# project from targets made by `generate_target()`, the function that writes
# the targets of RAVE pipelines, and runs `targets` directly in a session that
# looks like a user's (see helper-targets.R). These tests run on CRAN on
# purpose: when a `targets` release changes one of these behaviors, its
# reverse-dependency check fails here.

test_that("ravepipeline formats round-trip, and TAR_ASK = 'false' allows reading them", {
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(
      make_target(quote({ x <- 1:3 }), "x"),
      make_target(quote({ y <- x * 2L }), "y", deps = "x", format = "rds")
    ))
    tar_make_here()
    list(
      format = targets::tar_meta(names = c("x", "y"), fields = "format")$format,
      x = read_trusted("x"),
      y = read_trusted("y")
    )
  })
  expect_identical(res$x, 1:3)
  expect_identical(res$y, c(2L, 4L, 6L))
  # `targets` runs the code of these formats when it reads them, so since
  # version 1.12.1 it asks whether to trust the data store first; ravepipeline
  # sets `TAR_ASK = "false"` to skip that question
  expect_length(res$format, 2L)
  expect_true(all(startsWith(res$format, "format_custom")))
})

test_that("TAR_ACTIVE is 'true' while targets run, and not afterwards", {
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(
      make_target(quote({ active <- Sys.getenv("TAR_ACTIVE") }), "active")
    ))
    tar_make_here()
    list(
      inside = read_trusted("active"),
      after = Sys.getenv("TAR_ACTIVE", unset = "")
    )
  })
  # Code in RAVE targets may read other targets; `targets` does not ask about
  # trusting the store while TAR_ACTIVE is "true"
  expect_identical(res$inside, "true")
  # A "true" left behind would make `targets` act as if a pipeline were still
  # running, for every later call in the session
  expect_false(identical(res$after, "true"))
})

test_that("a failing target raises a targets error that sanitize_target_error() explains", {
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(
      make_target(quote({ bad <- stop("ravepipeline-boom-xyz") }), "bad")
    ))
    error <- tryCatch(tar_make_here(), error = function(e) e)
    list(
      error = error,
      sanitized = sanitize_target_error(error),
      meta = targets::tar_meta(names = "bad", fields = "error"),
      progress = targets::tar_progress(names = "bad", fields = "progress")
    )
  })
  expect_s3_class(res$error, "tar_condition_run")
  expect_s3_class(res$error, "tar_condition_targets")
  expect_match(conditionMessage(res$sanitized), "ravepipeline-boom-xyz", fixed = TRUE)
  expect_match(res$meta$error, "ravepipeline-boom-xyz", fixed = TRUE)
  expect_identical(res$progress$progress, "errored")
})

test_that("the warning of a target is kept in the metadata", {
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(
      make_target(quote({
        caveat <- {
          warning("ravepipeline-caveat-xyz")
          1
        }
      }), "caveat")
    ))
    suppressWarnings(tar_make_here())
    # the call in `make()` (R/pipeline-run.R), which shows these warnings as
    # "Caveat in target" warnings after a run
    as.data.frame(targets::tar_meta(fields = warnings, complete_only = TRUE))
  })
  expect_true("caveat" %in% res$name)
  expect_match(res$warnings[res$name == "caveat"], "ravepipeline-caveat-xyz", fixed = TRUE)
})

test_that("the metadata has the columns ravepipeline reads", {
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(make_target(quote({ x <- 1:3 }), "x")))
    tar_make_here()
    list(
      exist = targets::tar_exist_meta(),
      meta = targets::tar_meta(),
      # the call in R/class-PipelineTools.R
      table = targets::tar_meta(
        complete_only = FALSE, targets_only = TRUE,
        fields = c("name", "data", "time", "type", "bytes", "warnings", "error")
      )
    )
  })
  expect_true(res$exist)
  expect_true(all(
    c("name", "data", "time", "type", "bytes", "warnings", "error", "format", "parent") %in%
      names(res$meta)
  ))
  expect_s3_class(res$meta$time, "POSIXct")
  expect_true(all(
    c("name", "data", "time", "type", "bytes", "warnings", "error") %in%
      names(res$table)
  ))
  expect_identical(res$table$name, "x")
})

test_that("dynamic branches made by generate_target() are read back by branch", {
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(
      make_target(quote({ x <- 1:3 }), "x"),
      # `rave_knit_r()` passes patterns as parsed expressions
      make_target(quote({ z <- x + 10L }), "z", deps = "x",
                  pattern = parse(text = "map(x)"))
    ))
    tar_make_here()
    list(all = read_trusted("z"), second = read_trusted("z", branches = 2))
  })
  expect_identical(unname(res$all), list(11L, 12L, 13L))
  expect_identical(unname(res$second), list(12L))
})

test_that("TAR_PROJECT selects the project that configure.R writes", {
  res <- with_user_targets_project(function(dir) {
    write_targets_script(
      list(make_target(quote({ x <- 1:3 }), "x")),
      path = "make-main.R"
    )
    # what configure.R of the pipeline templates does
    targets::tar_config_set(project = "demo", script = "make-main.R", store = "shared")
    main_store <- targets::tar_config_get("store")
    # common.R of the pipeline templates sets TAR_PROJECT
    with_envvar(c(TAR_PROJECT = "demo"), {
      # what `make()` in R/pipeline-run.R does before it builds
      targets::tar_config_set(reporter_make = "terse", reporter_outdated = "terse")
      config <- list(
        store = targets::tar_config_get("store"),
        script = targets::tar_config_get("script"),
        reporter = targets::tar_config_get("reporter_make")
      )
      quietly(targets::tar_make(
        callr_function = NULL, envir = new.env(parent = globalenv())
      ))
      list(
        main_store = main_store, config = config, x = read_trusted("x"),
        shared = dir.exists("shared"), default = dir.exists("_targets")
      )
    })
  })
  expect_identical(res$main_store, "_targets")
  expect_identical(
    res$config,
    list(store = "shared", script = "make-main.R", reporter = "terse")
  )
  expect_identical(res$x, 1:3)
  expect_true(res$shared)
  expect_false(res$default)
})

test_that("tar_make() builds only the targets in `names`", {
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(
      make_target(quote({ x <- 1:3 }), "x"),
      make_target(quote({ y <- x * 2L }), "y", deps = "x"),
      make_target(quote({ other <- "built later" }), "other")
    ))
    # the call in `pipeline_debug()` (R/pipeline-tools.R)
    do.call(targets::tar_make, list(
      callr_function = NULL, envir = new.env(parent = globalenv()),
      reporter = "silent",
      names = as.call(list(quote(targets::all_of), c("x", "y")))
    ))
    first <- targets::tar_meta(fields = "name", targets_only = TRUE)$name
    # `pipeline_run()` passes a character vector
    do.call(targets::tar_make, list(
      callr_function = NULL, envir = new.env(parent = globalenv()),
      reporter = "silent", names = "other"
    ))
    list(
      first = first,
      second = targets::tar_meta(fields = "name", targets_only = TRUE)$name
    )
  })
  expect_setequal(res$first, c("x", "y"))
  expect_setequal(res$second, c("x", "y", "other"))
})

test_that("tar_runtime$store names the store while a target runs, and is NULL otherwise", {
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(
      make_target(quote({
        store <- asNamespace("targets")$tar_runtime$store
      }), "store")
    ))
    tar_make_here()
    list(
      inside = read_trusted("store"),
      outside = asNamespace("targets")$tar_runtime$store
    )
  })
  # `PipelineTools$read()` compares it with the store name "shared"
  expect_identical(res$inside, "_targets")
  expect_null(res$outside)
})

test_that("tar_destroy(ask = FALSE) works with each choice of pipeline_clean()", {
  choices <- eval(formals(pipeline_clean)$destroy)
  # "preferences" is handled by ravepipeline itself; "cloud" might need a
  # network connection
  choices <- choices[!choices %in% c("preferences", "cloud")]
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(make_target(quote({ x <- 1:3 }), "x")))
    structure(names = choices, lapply(choices, function(choice) {
      tar_make_here()
      error <- tryCatch({
        targets::tar_destroy(ask = FALSE, destroy = choice)
        NULL
      }, error = conditionMessage)
      list(
        error = error, store = dir.exists("_targets"),
        meta = targets::tar_exist_meta()
      )
    }))
  })
  for (choice in choices) {
    expect(
      is.null(res[[choice]]$error),
      sprintf(
        "`targets::tar_destroy(ask = FALSE, destroy = \"%s\")` failed: %s",
        choice, paste(res[[choice]]$error, collapse = " ")
      )
    )
  }
  expect_false(res$all$store)
  expect_false(res$local$store)
  expect_false(res$meta$meta)
})

test_that("the progress tables have the columns pipeline_progress() returns", {
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(make_target(quote({ x <- 1:3 }), "x")))
    tar_make_here()
    list(
      summary = targets::tar_progress_summary(),
      details = targets::tar_progress()
    )
  })
  expect_s3_class(res$summary, "data.frame")
  expect_true(all(
    c("skipped", "dispatched", "completed", "errored", "canceled") %in%
      names(res$summary)
  ))
  expect_equal(res$summary$completed, 1)
  expect_s3_class(res$details, "data.frame")
  expect_true(all(c("name", "progress") %in% names(res$details)))
  expect_identical(res$details$progress[res$details$name == "x"], "completed")
})

test_that("tar_make() in a callr process builds ravepipeline formats", {
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(
      make_target(quote({ x <- 1:3 }), "x"),
      make_target(quote({ y <- x * 2L }), "y", deps = "x")
    ))
    targets::tar_make(callr_function = callr::r, reporter = "silent")
    list(x = read_trusted("x"), y = read_trusted("y"))
  })
  expect_identical(res$x, 1:3)
  expect_identical(res$y, c(2L, 4L, 6L))
})

test_that("tar_make_future() builds ravepipeline formats with a sequential plan", {
  old_plan <- future::plan("sequential")
  on.exit({
    future::plan(old_plan)
  }, add = TRUE)
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(
      make_target(quote({ x <- 1:3 }), "x"),
      make_target(quote({ y <- x * 2L }), "y", deps = "x")
    ))
    # `make()` in R/pipeline-run.R also hides the warnings of
    # `tar_make_future()`, which `targets` has superseded
    suppressWarnings(targets::tar_make_future(
      workers = 1L, callr_function = NULL, reporter = "silent",
      envir = new.env(parent = globalenv())
    ))
    list(x = read_trusted("x"), y = read_trusted("y"))
  })
  expect_identical(res$x, 1:3)
  expect_identical(res$y, c(2L, 4L, 6L))
})

test_that("the targets internals behind pipeline_visualize() build a network", {
  skip_if_not_installed("visNetwork")
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(
      make_target(quote({ x <- 1:3 }), "x"),
      make_target(quote({ y <- x * 2L }), "y", deps = "x")
    ))
    tar_make_here()

    # the sequence in `pipeline_dependency_graph()` (R/pipeline-tools.R)
    targets_ns <- asNamespace("targets")
    pipeline <- targets_ns$pipeline_init(load_targets("_targets.R"))
    store <- targets::tar_config_get("store")
    names <- targets_ns$pipeline_get_names(pipeline)
    build_visual <- function(glimpse) {
      if (glimpse) {
        network <- targets_ns$glimpse_init(
          pipeline = pipeline, meta = targets_ns$meta_init(path_store = store),
          progress = targets_ns$progress_init(path_store = store),
          targets_only = TRUE, names = names, shortcut = FALSE, allow = NULL,
          exclude = ".Random.seed"
        )
      } else {
        network <- targets_ns$inspection_init(
          pipeline = pipeline, meta = targets_ns$meta_init(path_store = store),
          progress = targets_ns$progress_init(path_store = store),
          targets_only = TRUE, names = names, shortcut = FALSE, allow = NULL,
          exclude = ".Random.seed", outdated = TRUE
        )
      }
      visual <- targets_ns$visnetwork_init(
        network = network, label = NULL, level_separation = 100,
        degree_from = 1L, degree_to = 1L, zoom_speed = 0.1
      )
      visual$level_separation <- 150
      visual$update_network()
      visual$update_labels()
      visual$update_colors()
      visual$update_extra()
      visual$update_legend()
      list(
        vertices = visual$network$vertices, edges = visual$network$edges,
        legend = visual$legend,
        settings = c(visual$degree_from, visual$degree_to, visual$zoom_speed)
      )
    }
    list(
      names = names,
      inspection = build_visual(glimpse = FALSE),
      glimpse = build_visual(glimpse = TRUE)
    )
  })
  expect_setequal(res$names, c("x", "y"))
  for (visual in list(res$inspection, res$glimpse)) {
    expect_true(all(c("name", "label", "level") %in% names(visual$vertices)))
    expect_setequal(visual$vertices$name, c("x", "y"))
    expect_true(all(c("from", "to") %in% names(visual$edges)))
    expect_s3_class(visual$legend, "data.frame")
    expect_equal(visual$settings, c(1, 1, 0.1))
  }
  # `pipeline_dependency_graph()` shows the size of each target
  expect_true("bytes" %in% names(res$inspection$vertices))
})

test_that("the filearray format round-trips arrays and vectors", {
  skip_if_not_installed("filearray")
  res <- with_user_targets_project(function(dir) {
    write_targets_script(list(
      make_target(quote({ x <- c(1, 2, 3) }), "x"),
      make_target(quote({ arr <- array(x * 10, c(3L, 2L)) }), "arr",
                  deps = "x", format = "filearray"),
      make_target(quote({ vec <- x * 100 }), "vec",
                  deps = "x", format = "filearray")
    ))
    tar_make_here()
    list(
      format = targets::tar_meta(names = "arr", fields = "format")$format,
      arr = read_trusted("arr"),
      vec = read_trusted("vec"),
      # where `target_user_path()` keeps the array data
      data_dir = dir.exists(file.path(
        targets::tar_config_get("store"), "user", "arr.FILEARRAY.DATA"
      ))
    )
  })
  expect_true(startsWith(res$format, "format_custom"))
  # the array comes back with empty `dimnames`
  expect_equal(unname(res$arr), array(c(1, 2, 3) * 10, c(3L, 2L)))
  expect_equal(res$vec, c(100, 200, 300))
  expect_true(res$data_dir)
})
