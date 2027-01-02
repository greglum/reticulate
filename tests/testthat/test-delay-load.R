context("delay-load")

test_that("imported module can be customized via delay_load", {

  # ensure RETICULATE_PYTHON is set for sub-process so that
  # the expected version of Python is loaded
  config <- py_config()
  withr::local_envvar(RETICULATE_PYTHON = config$python)

  # run in a separate process, since we want the attempted module
  # load to trigger initialization of Python and so have get_module
  # handled specially
  result <- callr::r(function() {

    sys <- reticulate::import(
      "invalid_module_name",
      delay_load = list(get_module = function() { "sys" })
    )

    stopifnot(isTRUE(reticulate:::py_is_module_proxy(sys)))

    print(sys)
    stopifnot(isTRUE(reticulate:::py_is_module_proxy(sys)))
    stopifnot(isFALSE(reticulate::py_available()))

    out <- as.character(sys$byteorder)

    stopifnot(isFALSE(reticulate:::py_is_module_proxy(sys)))
    stopifnot(isTRUE(reticulate::py_available()))

    out
  })

  # validate expected result
  expect_true(result %in% c("little", "big"))

})


test_that("[[ loads delayed modules", {

  # https://github.com/rstudio/reticulate/issues/1688
  config <- py_config()
  withr::local_envvar(RETICULATE_PYTHON = config$python)

  result <- callr::r(function() {
    time <- reticulate::import('time', delay_load = TRUE)
    stopifnot(isFALSE(reticulate::py_available()))

    result <- time[['time']]()
    stopifnot(isTRUE(reticulate::py_available()))
    result
  })

  # validate expected result
  expect_true(typeof(result) %in% c("double", "integer"))
  expect_true((result - import("time")$time()) < 10)

})

test_that("the first assignment through py reaches Python", {
  result <- in_fresh_r({
    library(reticulate)
    invisible(names(py))
    stopifnot(!py_available())
    py$answer <- 42L
    py_eval("globals().get('answer')")
  }, python = py_exe())
  expect_identical(result, 42L)
})

test_that("names resolves explicitly delayed main modules", {
  loaded <- in_fresh_r({
    library(reticulate)
    m <- import_main(delay_load = function() py_run_string("added_by_hook = 41"))
    "added_by_hook" %in% names(m)
  }, python = py_exe())
  expect_true(loaded)
})

test_that("import_from_path preserves delay_load get_module and callbacks", {
  result <- in_fresh_r({
    library(reticulate)
    mod_dir <- tempfile("reticulate-delay-")
    dir.create(mod_dir)
    on.exit(unlink(mod_dir, recursive = TRUE), add = TRUE)
    writeLines("value = 42", file.path(mod_dir, "local_ok.py"))
    writeLines("raise RuntimeError('boom')", file.path(mod_dir, "local_bad.py"))

    has_path <- function() mod_dir %in% py_to_r(import("sys", convert = FALSE)$path)
    is_loaded <- function() py_to_r(import("sys", convert = FALSE)$modules$`__contains__`("local_ok"))
    events <- character()
    checks <- logical()
    on_error_msg <- NULL

    ok <- import_from_path("invalid_module_name", path = mod_dir, convert = FALSE, delay_load = list(
      get_module = function() "local_ok",
      before_load = function() {
        events <<- c(events, "before")
        checks[c("before_path", "before_loaded")] <<- c(has_path(), is_loaded())
      },
      on_load = function() {
        events <<- c(events, "on_load")
        checks[c("on_load_path", "on_load_loaded")] <<- c(has_path(), is_loaded())
      }
    ))
    bad <- import_from_path("invalid_bad_name", path = mod_dir, delay_load = list(
      get_module = function() "local_bad",
      on_error = function(error) {
        on_error_msg <<- conditionMessage(error)
        checks[["on_error_path"]] <<- has_path()
      }
    ))

    lazy <- isFALSE(py_available())
    val <- ok$value
    checks[["after_ok_path"]] <- has_path()
    err <- tryCatch(bad$x, error = identity)
    checks[["after_bad_path"]] <- has_path()
    list(lazy = lazy, is_py = inherits(val, "python.builtin.object"),
         val = py_to_r(val), events = events, checks = checks,
         errored = inherits(err, "error"), on_error_msg = on_error_msg)
  }, python = py_exe())

  expect_true(result$lazy)
  expect_true(result$is_py)
  expect_identical(result$val, 42L)
  expect_identical(result$events, c("before", "on_load"))
  expect_identical(result$checks, c(
    before_path = TRUE, before_loaded = FALSE,
    on_load_path = FALSE, on_load_loaded = TRUE,
    after_ok_path = FALSE, on_error_path = FALSE, after_bad_path = FALSE
  ))
  expect_true(result$errored)
  expect_match(result$on_error_msg, "boom", fixed = TRUE)
})

test_that("import_from_path preserves delay_load environment and priority", {
  result <- in_fresh_r({
    python <- Sys.getenv("RETICULATE_PYTHON")
    Sys.unsetenv(c("RETICULATE_PYTHON", "RETICULATE_PYTHON_ENV",
                   "PYTHON_SESSION_INITIALIZED", "VIRTUAL_ENV"))
    work <- tempfile("reticulate-priority-")
    dir.create(work)
    old_wd <- setwd(work)
    on.exit({ setwd(old_wd); unlink(work, recursive = TRUE) }, add = TRUE)
    Sys.setenv(RETICULATE_USE_MANAGED_VENV = "no",
               RETICULATE_VIRTUALENV_ROOT = tempfile(),
               RETICULATE_PYTHON_FALLBACK = python)

    probes <- character()
    testthat::local_mocked_bindings(
      py_resolve = function(envname = NULL, ...) {
        probes <<- c(probes, envname)
        stop("Missing environment")
      },
      .package = "reticulate"
    )

    reticulate::import("mod_mid", delay_load = list(environment = "env-mid", priority = 5L))
    reticulate::import_from_path("mod_low", path = work, delay_load = list(environment = "env-low", priority = 1L))
    reticulate::import_from_path("mod_high", path = work, delay_load = list(environment = c("env-high-1", "env-high-2"), priority = 10L))

    cfg <- reticulate::py_discover_config()
    list(probes = probes, required_module = cfg$required_module, lazy = isFALSE(reticulate::py_available()))
  }, python = py_exe())

  expect_true(result$lazy)
  expect_identical(result$required_module, "mod_high")
  expect_identical(result$probes, c("env-high-1", "env-high-2", "env-mid", "env-low", "r-mod_high", "r-mod_mid", "r-mod_low"))
})
