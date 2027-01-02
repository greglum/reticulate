context("py_initialize")

# When Python fails to initialize, the package's test_that() skips before
# entering testthat, which ends the file. Keep this test first so it still runs.
testthat::test_that("Python initializes with the same pointer width as R", {
  testthat::skip_if_not(nzchar(Sys.getenv("RETICULATE_PYTHON")),
                        "requires an explicitly configured interpreter")
  size <- py_eval("__import__('struct').calcsize('P')")
  expect_identical(size, .Machine$sizeof.pointer)
})

test_that("embedding a venv preserves its environment and base prefixes", {
  venv <- tempfile("venv")
  withr::defer(unlink(venv, recursive = TRUE))
  expect_equal(system2(py_exe(), c("-m", "venv", "--without-pip", shQuote(venv))), 0L)
  python <- virtualenv_python(venv)

  # The child must select the venv even if the user's startup file selects its parent.
  renviron <- withr::local_tempfile(lines = paste0('RETICULATE_PYTHON="', py_exe(), '"'))
  withr::local_envvar(R_ENVIRON_USER = renviron)

  code <- paste("import site, sys, sysconfig;",
                "print(sys.prefix, sys.exec_prefix, sys.base_prefix, sys.base_exec_prefix,",
                "sysconfig.get_path('purelib'), *site.getsitepackages(), sep='\\n')")
  standalone <- system2(python, c("-c", shQuote(code)), stdout = TRUE)

  launchers <- python
  if (!is_windows()) {
    shim <- withr::local_tempfile(pattern = "python-shim")
    writeLines(c("#!/bin/sh", paste("exec", shQuote(python), '"$@"')), shim)
    Sys.chmod(shim, "0755")
    launchers <- c(python, shim)
  }

  for (launcher in launchers) {
    embedded <- in_fresh_r({
      Sys.setenv(RETICULATE_CHECK_REQUIRED_PACKAGES = "false")
      sys <- reticulate::import("sys")
      sysconfig <- reticulate::import("sysconfig")
      c(sys$prefix, sys$exec_prefix, sys$base_prefix, sys$base_exec_prefix,
        sysconfig$get_path("purelib"), reticulate::import("site")$getsitepackages())
    }, python = launcher)
    expect_identical(normalizePath(embedded), normalizePath(standalone))
  }
})

test_that("virtualenv_create(packages = FALSE, requirements = ) uses the child Python", {
  starter <- Find(can_be_virtualenv_starter, virtualenv_starter(all = TRUE)$path)
  skip_if(is.null(starter), "requires a Python starter for virtual environments")

  root <- withr::local_tempdir()
  child <- file.path(root, "child venv")
  requirements <- withr::local_tempfile(fileext = ".txt", lines = "# offline")
  testthat::local_mocked_bindings(check_forbidden_install = function(...) NULL)
  run <- function(...) suppressMessages(capture.output(virtualenv_create(...)))

  calls <- list()
  record_pip <- function(python, packages = NULL, ..., requirements = NULL) {
    calls[[length(calls) + 1L]] <<- list(python = python, packages = packages, requirements = requirements)
    invisible(packages)
  }

  testthat::with_mocked_bindings(pip_install = record_pip, {
    run(child, python = starter, packages = FALSE, requirements = requirements)
    expect_identical(calls, list(list(python = virtualenv_python(child), packages = NULL, requirements = requirements)))
    expect_true(file.exists(calls[[1L]]$python))
    expect_false(identical(calls[[1L]]$python, starter))
    run(child, python = starter, packages = FALSE, requirements = requirements)
    expect_length(calls, 1L)
  })

  if (python_has_module(starter, "venv")) {
    no_pip <- file.path(root, "no pip venv")
    msgs <- character()
    err <- withCallingHandlers(
      tryCatch(capture.output(virtualenv_create(
        no_pip, python = starter, module = "venv",
        packages = FALSE, requirements = requirements, extra = "--without-pip"
      )), error = conditionMessage),
      message = function(m) { msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage") }
    )
    expect_match(err, "Error installing package\\(s\\):")
    pip_cmd <- grep(" -m pip ", msgs, fixed = TRUE, value = TRUE)
    expect_true(any(grepl(virtualenv_python(no_pip), pip_cmd, fixed = TRUE)))
    expect_false(any(grepl(starter, pip_cmd, fixed = TRUE)))
  }

  fake_starter <- file.path(root, "starter", "python3")
  testthat::local_mocked_bindings(
    check_can_be_virtualenv_starter = function(...) invisible(TRUE),
    system2t = function(...) 0L, pip_install = record_pip
  )
  for (windows in c(FALSE, TRUE)) {
    testthat::with_mocked_bindings(is_windows = function() windows, {
      for (module in c("venv", "virtualenv")) {
        calls <- list()
        env <- file.path(root, paste("mock", module, windows))
        run(env, python = fake_starter, module = module, packages = FALSE,
            requirements = requirements, pip_version = if (module == "virtualenv") FALSE)
        expect_identical(calls, list(list(python = virtualenv_python(env), packages = NULL, requirements = requirements)))
        expect_true(endsWith(calls[[1L]]$python, if (windows) "/Scripts/python.exe" else "/bin/python"))
      }
    })
  }
  calls <- list()
  run(file.path(root, "no install"), python = fake_starter, module = "venv", packages = FALSE)
  expect_length(calls, 0L)
  default_env <- file.path(root, "default pkgs")
  run(default_env, python = fake_starter, module = "venv")
  expect_identical(calls, list(
    list(python = virtualenv_python(default_env), packages = c("pip", "wheel", "setuptools"), requirements = NULL),
    list(python = virtualenv_python(default_env), packages = "numpy", requirements = NULL)
  ))
})

test_that("Windows Qt plugins are selected from the active venv", {
  skip_if_not(is_windows())
  venv <- withr::local_tempdir()
  expect_equal(system2(py_exe(), c("-m", "venv", "--without-pip", shQuote(venv))), 0L)
  plugins <- file.path(venv, "Library", "plugins", "platforms")
  dir.create(plugins, recursive = TRUE)

  selected <- in_fresh_r({
    Sys.unsetenv("QT_QPA_PLATFORM_PLUGIN_PATH")
    Sys.setenv(RETICULATE_CHECK_REQUIRED_PACKAGES = "false")
    reticulate::import("os")$environ$get("QT_QPA_PLATFORM_PLUGIN_PATH")
  }, python = virtualenv_python(venv))
  expect_identical(selected, normalizePath(plugins, winslash = "\\"))
})

test_that("embedded Windows Python keeps the launcher override out of child environments", {
  skip_if_not(is_windows())
  venv <- withr::local_tempdir()
  expect_equal(system2(py_exe(), c("-m", "venv", "--without-pip", shQuote(venv))), 0L)
  base_python <- file.path(import("sys")$base_prefix, "python.exe")

  for (python in c(base_python, virtualenv_python(venv))) {
    inherited <- in_fresh_r({
      Sys.unsetenv("__PYVENV_LAUNCHER__")
      Sys.setenv(RETICULATE_CHECK_REQUIRED_PACKAGES = "false")
      reticulate::py_eval("'__PYVENV_LAUNCHER__' in __import__('os').environ.copy()")
    }, python = python)
    expect_false(inherited, info = python)
  }
})

test_that("Python 2 is rejected before initialization changes the environment", {
  result <- in_fresh_r({
    testthat::local_mocked_bindings(
      py_discover_config = function(...) list(version = numeric_version("2.7")),
      .package = "reticulate"
    )
    variables <- c("VIRTUAL_ENV", "R_SESSION_INITIALIZED", "PATH", "PYTHONPATH")
    before <- Sys.getenv(variables, unset = NA_character_)
    error <- tryCatch(reticulate::py_config(), error = conditionMessage)

    list(error = error,
         initialized = reticulate::py_available(initialize = FALSE),
         before = before,
         after = Sys.getenv(variables, unset = NA_character_))
  })

  expect_identical(result$error, "Python 3 or newer is required; found Python 2.7.")
  expect_false(result$initialized)
  expect_identical(result$after, result$before)
})

test_that("an unusable RETICULATE_PYTHON is an error", {
  python <- file.path(withr::local_tempdir(), "unusable-python.exe")
  file.create(python)
  # An R session hosted by Python uses that Python and reads no variables.
  testthat::local_mocked_bindings(main_process_python_info = function() NULL)
  withr::local_envvar(RETICULATE_PYTHON = python, PYTHON_SESSION_INITIALIZED = NA)
  expect_error(suppressWarnings(py_discover_config()), "unusable-python.exe", fixed = TRUE)
})

test_that("the Python configuration prints NumPy only once when requested", {
  withr::local_envvar(RETICULATE_PYTHON = py_exe())
  config <- py_discover_config("numpy")
  lines <- capture.output(print(config))
  expect_equal(sum(startsWith(lines, "numpy:")), 1L)

  # Discovery can find NumPy even when its compiled extensions fail to load.
  config$numpy <- NULL
  config$required_module_path <- "/site-packages/numpy"
  expect_match(format(config), "/site-packages/numpy [IMPORT FAILED]", fixed = TRUE)
})

test_that("use_python reports an initialized interpreter conflict in the error", {
  active <- py_config()$python
  other <- file.path(withr::local_tempdir(), "other-python.exe")
  file.create(other)
  output <- capture.output(
    error <- tryCatch(use_python(other, required = TRUE), error = conditionMessage),
    type = "message"
  )
  expect_length(output, 0L)
  expect_match(error, active, fixed = TRUE)
  expect_match(error, other, fixed = TRUE)
  expect_match(error, "already been initialized")
  expect_match(error, "restart the R session")
})

test_that("sys.executable points to the correct python", {


  py_exe_stand_alone <-  system2(py_exe(), c("-c", shQuote("import sys; print(sys.executable)")), stdout = TRUE)
  py_exe_embedded <- import("sys")$executable

  if (is_windows())
    py_exe_embedded <- utils::shortPathName(py_exe_embedded)

   expect_identical(py_exe_stand_alone, py_exe_embedded)

})


test_that("__main__ initialized with only 'r'", {

  expect_identical(
    in_fresh_r(names(reticulate::import_main())),
    "r")
})

test_that("the temporary Python search path stays out of os.environ", {
  unset <- in_fresh_r({
    Sys.unsetenv("PYTHONPATH")
    os <- reticulate::import("os")
    list(Sys.getenv("PYTHONPATH", unset = NA_character_),
         os$environ$get("PYTHONPATH"))
  }, python = py_exe())
  expect_identical(unset, list(NA_character_, NULL))

  set <- in_fresh_r({
    Sys.setenv(PYTHONPATH = tempdir())
    os <- reticulate::import("os")
    list(path = tempdir(), r = Sys.getenv("PYTHONPATH"),
         python = os$environ$get("PYTHONPATH"))
  }, python = py_exe())
  expect_identical(set$r, set$path)
  expect_identical(set$python, set$path)
})
