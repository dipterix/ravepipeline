# `with_envvar()` (R/commons.R) sets environment variables while code runs and
# restores them afterwards. These tests use variable names that nothing else
# reads, and set the outer state with `with_envvar()` itself, so the session's
# environment is the same after each test.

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
