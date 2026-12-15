# `with_envvar()` (R/commons.R) sets environment variables while code runs and
# restores them afterwards; `local_envvar()` sets them until a function exits.
# These tests use variable names that nothing else reads, and set the outer
# state with `with_envvar()` itself, so the session's environment is the same
# after each test.

envvar_a <- "RAVEPIPELINE_TEST_ENVVAR_A"
envvar_b <- "RAVEPIPELINE_TEST_ENVVAR_B"

envvar_state <- function(names) {
  Sys.getenv(names, unset = NA, names = TRUE)
}

test_that("with_envvar() sets a variable while code runs and unsets it afterwards", {
  res <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = NA), {
    before <- envvar_state(envvar_a)
    during <- with_envvar(
      c(RAVEPIPELINE_TEST_ENVVAR_A = "value-a"),
      envvar_state(envvar_a)
    )
    after <- envvar_state(envvar_a)
    no_change <- with_envvar(NULL, "value of code")
    list(before = before, during = during, after = after, no_change = no_change)
  })
  expect_identical(unname(res$before), NA_character_)
  expect_identical(unname(res$during), "value-a")
  expect_identical(unname(res$after), NA_character_)
  expect_identical(res$no_change, "value of code")
})

test_that("with_envvar() restores an old value, and unsets a variable that was empty", {
  res <- with_envvar(
    c(RAVEPIPELINE_TEST_ENVVAR_A = "old-a", RAVEPIPELINE_TEST_ENVVAR_B = ""),
    {
      during <- with_envvar(
        c(RAVEPIPELINE_TEST_ENVVAR_A = "new-a", RAVEPIPELINE_TEST_ENVVAR_B = "new-b"),
        envvar_state(c(envvar_a, envvar_b))
      )
      list(during = during, after = envvar_state(c(envvar_a, envvar_b)))
    }
  )
  expect_identical(unname(res$during), c("new-a", "new-b"))
  # An empty value counts as unset (on Windows, setting "" unsets a variable)
  expect_identical(unname(res$after), c("old-a", NA_character_))
})

test_that("with_envvar() unsets a variable given as NA while code runs", {
  res <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "old-a"), {
    during <- with_envvar(
      c(RAVEPIPELINE_TEST_ENVVAR_A = NA),
      envvar_state(envvar_a)
    )
    list(during = during, after = envvar_state(envvar_a))
  })
  expect_identical(unname(res$during), NA_character_)
  expect_identical(unname(res$after), "old-a")
})

test_that("with_envvar() restores variables after an error and after return()", {
  returns_early <- function() {
    with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "inside"), {
      return("returned early")
    })
    "not reached"
  }
  res <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "outer"), {
    error <- tryCatch(
      with_envvar(
        c(RAVEPIPELINE_TEST_ENVVAR_A = "inside"),
        stop("ravepipeline-test-error")
      ),
      error = function(e) e
    )
    after_error <- envvar_state(envvar_a)
    early <- returns_early()
    after_return <- envvar_state(envvar_a)
    value <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "inside"), 42L)
    list(
      error = error, after_error = after_error, early = early,
      after_return = after_return, value = value
    )
  })
  expect_s3_class(res$error, "error")
  expect_identical(conditionMessage(res$error), "ravepipeline-test-error")
  expect_identical(unname(res$after_error), "outer")
  expect_identical(res$early, "returned early")
  expect_identical(unname(res$after_return), "outer")
  expect_identical(res$value, 42L)
})

test_that("with_envvar() sets several variables, and the last of duplicated names wins", {
  res <- with_envvar(
    c(RAVEPIPELINE_TEST_ENVVAR_A = NA, RAVEPIPELINE_TEST_ENVVAR_B = "old-b"),
    {
      during <- with_envvar(
        list(
          RAVEPIPELINE_TEST_ENVVAR_A = "first",
          RAVEPIPELINE_TEST_ENVVAR_B = 2L,
          RAVEPIPELINE_TEST_ENVVAR_A = "last"
        ),
        envvar_state(c(envvar_a, envvar_b))
      )
      list(during = during, after = envvar_state(c(envvar_a, envvar_b)))
    }
  )
  expect_identical(unname(res$during), c("last", "2"))
  expect_identical(unname(res$after), c(NA_character_, "old-b"))
})

test_that("with_envvar() rejects values without names and changes nothing", {
  res <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "outer"), {
    ran <- FALSE
    unnamed <- tryCatch(
      with_envvar("value", { ran <- TRUE }),
      error = function(e) e
    )
    partly_named <- tryCatch(
      with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "inside", "value"), { ran <- TRUE }),
      error = function(e) e
    )
    list(
      unnamed = unnamed, partly_named = partly_named, ran = ran,
      after = envvar_state(envvar_a)
    )
  })
  expect_s3_class(res$unnamed, "error")
  expect_s3_class(res$partly_named, "error")
  expect_false(res$ran)
  expect_identical(unname(res$after), "outer")
})

test_that("local_envvar() sets variables until the calling function exits", {
  sets <- function(new) {
    local_envvar(new)
    envvar_state(c(envvar_a, envvar_b))
  }
  res <- with_envvar(
    c(RAVEPIPELINE_TEST_ENVVAR_A = NA, RAVEPIPELINE_TEST_ENVVAR_B = "old-b"),
    {
      during <- sets(c(
        RAVEPIPELINE_TEST_ENVVAR_A = "new-a",
        RAVEPIPELINE_TEST_ENVVAR_B = "new-b"
      ))
      after <- envvar_state(c(envvar_a, envvar_b))
      during_na <- sets(c(RAVEPIPELINE_TEST_ENVVAR_B = NA))
      after_na <- envvar_state(c(envvar_a, envvar_b))
      during_list <- sets(list(
        RAVEPIPELINE_TEST_ENVVAR_A = "first",
        RAVEPIPELINE_TEST_ENVVAR_B = 2L,
        RAVEPIPELINE_TEST_ENVVAR_A = "last"
      ))
      after_list <- envvar_state(c(envvar_a, envvar_b))
      no_change <- sets(NULL)
      list(
        during = during, after = after, during_na = during_na,
        after_na = after_na, during_list = during_list,
        after_list = after_list, no_change = no_change
      )
    }
  )
  expect_identical(unname(res$during), c("new-a", "new-b"))
  expect_identical(unname(res$after), c(NA_character_, "old-b"))
  expect_identical(unname(res$during_na), c(NA_character_, NA_character_))
  expect_identical(unname(res$after_na), c(NA_character_, "old-b"))
  expect_identical(unname(res$during_list), c("last", "2"))
  expect_identical(unname(res$after_list), c(NA_character_, "old-b"))
  expect_identical(unname(res$no_change), c(NA_character_, "old-b"))
})

test_that("local_envvar() unsets a variable that was empty when the function exits", {
  sets_a <- function() {
    local_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "new-a"))
    envvar_state(envvar_a)
  }
  res <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = ""), {
    list(during = sets_a(), after = envvar_state(envvar_a))
  })
  expect_identical(unname(res$during), "new-a")
  expect_identical(unname(res$after), NA_character_)
})

test_that("local_envvar() restores variables when the function stops with an error", {
  fails <- function() {
    local_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "inside"))
    stop("ravepipeline-test-error")
  }
  res <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "outer"), {
    error <- tryCatch(fails(), error = function(e) e)
    list(error = error, after = envvar_state(envvar_a))
  })
  expect_s3_class(res$error, "error")
  expect_identical(conditionMessage(res$error), "ravepipeline-test-error")
  expect_identical(unname(res$after), "outer")
})

test_that("local_envvar() keeps the variables set until the frame given as envir exits", {
  # The way `activate_pipeline()` uses it: the variables stay set in the
  # function that called `activate_pipeline()`, until that function exits
  activates <- function() {
    local_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "active"), envir = parent.frame())
    envvar_state(envvar_a)
  }
  uses <- function() {
    in_helper <- activates()
    list(in_helper = in_helper, in_caller = envvar_state(envvar_a))
  }
  res <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = NA), {
    c(uses(), list(after = envvar_state(envvar_a)))
  })
  expect_identical(unname(res$in_helper), "active")
  expect_identical(unname(res$in_caller), "active")
  expect_identical(unname(res$after), NA_character_)
})

test_that("local_envvar() keeps the exit code the function already has", {
  # `activate_pipeline()` adds its own exit code (working directory and
  # `TAR_PROJECT`) to the same function
  ran <- FALSE
  sets_a <- function() {
    on.exit({ ran <<- TRUE })
    local_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "inside"))
    invisible()
  }
  after <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "outer"), {
    sets_a()
    envvar_state(envvar_a)
  })
  expect_true(ran)
  expect_identical(unname(after), "outer")
})

test_that("local_envvar() called twice in one function restores the oldest value", {
  sets_twice <- function() {
    local_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "first"))
    first <- envvar_state(envvar_a)
    local_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "second"))
    list(first = first, second = envvar_state(envvar_a))
  }
  res <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "old-a"), {
    c(sets_twice(), list(after = envvar_state(envvar_a)))
  })
  expect_identical(unname(res$first), "first")
  expect_identical(unname(res$second), "second")
  expect_identical(unname(res$after), "old-a")
})

test_that("local_envvar() restores variables in a function that cannot see the package internals", {
  # Like the functions that run in `callr` children and call
  # `ravepipeline$activate_pipeline()`: their enclosure is the global
  # environment, where internal functions of ravepipeline are not visible.
  # This enclosure holds only what the function body uses.
  enclosure <- new.env(parent = emptyenv())
  enclosure$`{` <- base::`{`
  enclosure$c <- base::c
  enclosure$Sys.getenv <- base::Sys.getenv
  enclosure$local_envvar <- local_envvar
  sets_a <- function() {
    local_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "inside"))
    Sys.getenv("RAVEPIPELINE_TEST_ENVVAR_A", unset = NA)
  }
  environment(sets_a) <- enclosure
  res <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "outer"), {
    during <- tryCatch(sets_a(), error = function(e) e)
    list(during = during, after = envvar_state(envvar_a))
  })
  expect_identical(res$during, "inside")
  expect_identical(unname(res$after), "outer")
})

test_that("local_envvar() rejects values without names and changes nothing", {
  # The state is read before the function exits, so a variable that was set
  # before the error would show
  sets <- function(new) {
    error <- tryCatch(local_envvar(new), error = function(e) e)
    list(error = error, state = envvar_state(envvar_a))
  }
  res <- with_envvar(c(RAVEPIPELINE_TEST_ENVVAR_A = "outer"), {
    list(
      unnamed = sets("value"),
      partly_named = sets(c(RAVEPIPELINE_TEST_ENVVAR_A = "inside", "value")),
      after = envvar_state(envvar_a)
    )
  })
  expect_s3_class(res$unnamed$error, "error")
  expect_match(conditionMessage(res$unnamed$error), "must be a named vector")
  expect_identical(unname(res$unnamed$state), "outer")
  expect_s3_class(res$partly_named$error, "error")
  expect_match(conditionMessage(res$partly_named$error), "must be a named vector")
  expect_identical(unname(res$partly_named$state), "outer")
  expect_identical(unname(res$after), "outer")
})
