# Tests for how the Connectome Workbench is found.

# Make a mock Workbench folder: "<dir>/workbench/<bin>/wb_command". The mock
# `wb_command` is a shell script which prints its arguments.
wbtest_mock_wb <- function(bin = "bin_macosxub") {
  # (`get_wb_cmd_path` removes repeated slashes.)
  top <- gsub("(/)+", "/", gsub("\\\\", "/", tempfile("wbtest_")))
  bin_dir <- file.path(top, "workbench", bin)
  dir.create(bin_dir, recursive = TRUE)
  wb_cmd <- file.path(bin_dir, "wb_command")
  writeLines(c("#!/bin/sh", "echo \"mock wb_command $@\""), wb_cmd)
  Sys.chmod(wb_cmd, "755")
  list(top = top, wb = file.path(top, "workbench"), bin_dir = bin_dir, wb_cmd = wb_cmd)
}

wbtest_empty_dir <- file.path(tempdir(), "wbtest_empty")
# The default install locations to use within `wbtest_clean`.
wbtest_defaults <- new.env()

# Run `code` with the option and the environment variables unset, an empty
# `PATH`, no default install locations, and nothing found yet. Restore all of
# these afterward.
wbtest_clean <- function(code) {
  env_names <- c("CIFTITOOLS_WB_PATH", "CARET7DIR", "PATH", "HOME")
  old_env <- Sys.getenv(env_names, unset = NA)
  old_opts <- options(ciftiTools_wb_path = NULL, ciftiTools_suppress_msgs = TRUE)
  wb_found <- ciftiTools:::.wb_found
  old_found <- as.list(wb_found)
  on.exit({
    for (nn in env_names) {
      if (is.na(old_env[[nn]])) {
        Sys.unsetenv(nn)
      } else {
        do.call(Sys.setenv, as.list(old_env[nn]))
      }
    }
    options(old_opts)
    rm(list = ls(wb_found), envir = wb_found)
    list2env(old_found, envir = wb_found)
    unlink(list.files(tempdir(), "^wbtest_", full.names = TRUE), recursive = TRUE)
  })

  dir.create(wbtest_empty_dir, showWarnings = FALSE)
  Sys.unsetenv(c("CIFTITOOLS_WB_PATH", "CARET7DIR"))
  Sys.setenv(PATH = wbtest_empty_dir)
  rm(list = ls(wb_found), envir = wb_found)
  wbtest_defaults$paths <- character(0)
  local_mocked_bindings(wb_default_paths = function() { wbtest_defaults$paths })
  code
}

test_that("the Workbench is not found silently when there is none", {
  skip_on_os("windows")
  wbtest_clean({
    expect_silent(found <- ciftiTools:::find_wb_cmd())
    expect_null(found)
    expect_null(ciftiTools.getOption("wb_path"))

    # Environment variables which do not lead to the Workbench are skipped.
    Sys.setenv(
      CIFTITOOLS_WB_PATH = file.path(tempdir(), "wbtest_does_not_exist"),
      CARET7DIR = tempdir()
    )
    expect_silent(found <- ciftiTools:::find_wb_cmd())
    expect_null(found)

    # The error explains all the ways to indicate the Workbench.
    err <- tryCatch(run_wb_cmd("-version"), error = function(e) conditionMessage(e))
    expect_match(err, "ciftiTools.setOption('wb_path'", fixed = TRUE)
    expect_match(err, "CIFTITOOLS_WB_PATH=", fixed = TRUE)
    expect_match(err, "PATH", fixed = TRUE)
    expect_match(err, "default install locations", fixed = TRUE)
    expect_match(err, "wbtest_does_not_exist", fixed = TRUE)

    # Attaching the package non-interactively does not print anything.
    if (!interactive()) { expect_silent(ciftiTools:::.onAttach()) }
    expect_match(ciftiTools:::welcome_msg(), "did not find it")
  })
})

test_that("the Workbench is found with the environment variables", {
  skip_on_os("windows")
  wbtest_clean({
    mock1 <- wbtest_mock_wb("bin_macosxub")
    mock2 <- wbtest_mock_wb("bin_linux64")

    # `CIFTITOOLS_WB_PATH`: the Workbench folder, a folder containing it, the
    #   folder containing the executable, or the executable.
    for (wb_path in c(mock1$wb, mock1$top, mock1$bin_dir, mock1$wb_cmd, paste0(mock1$wb, "/"))) {
      Sys.setenv(CIFTITOOLS_WB_PATH = wb_path)
      expect_silent(found <- ciftiTools:::find_wb_cmd())
      expect_equal(found$path, mock1$wb_cmd)
      expect_match(found$how, "CIFTITOOLS_WB_PATH")
      expect_equal(ciftiTools.getOption("wb_path"), mock1$wb_cmd)
    }
    # The search does not set the option.
    expect_null(getOption("ciftiTools_wb_path"))

    # `CARET7DIR` is used, but after `CIFTITOOLS_WB_PATH`.
    Sys.setenv(CARET7DIR = mock2$bin_dir)
    expect_equal(ciftiTools.getOption("wb_path"), mock1$wb_cmd)
    Sys.unsetenv("CIFTITOOLS_WB_PATH")
    found <- ciftiTools:::find_wb_cmd()
    expect_equal(found$path, mock2$wb_cmd)
    expect_match(found$how, "CARET7DIR")
    expect_no_match(ciftiTools:::wb_found_msg(found), "is set, but")
    expect_null(ciftiTools:::find_wb_cmd(c("PATH", "default")))

    # `listOptions` and the welcome message say what was found.
    opts <- ciftiTools.listOptions()
    expect_equal(opts$CurrentValue[opts$OptionName == "wb_path"], mock2$wb_cmd)
    expect_match(opts$Notes[opts$OptionName == "wb_path"], "CARET7DIR")
    welcome <- gsub("\\s+", "", ciftiTools:::welcome_msg(found))
    expect_match(welcome, gsub("\\s+", "", mock2$wb_cmd), fixed = TRUE)
    expect_match(welcome, "CARET7DIR", fixed = TRUE)
    expect_no_match(welcome, "didnotfindit", fixed = TRUE)
  })
})

test_that("the Workbench is found on the PATH, and then in the default locations", {
  skip_on_os("windows")
  wbtest_clean({
    empty_dir <- wbtest_empty_dir
    mock1 <- wbtest_mock_wb("bin_macosxub")
    mock2 <- wbtest_mock_wb("bin_linux64")

    wbtest_defaults$paths <- c(file.path(empty_dir, "workbench"), mock2$wb)
    found <- ciftiTools:::find_wb_cmd()
    expect_equal(found$path, mock2$wb_cmd)
    expect_match(found$how, "default install location")

    # A change to the `PATH` is noticed.
    Sys.setenv(PATH = paste(empty_dir, mock1$bin_dir, sep = .Platform$path.sep))
    found <- ciftiTools:::find_wb_cmd()
    expect_equal(normalizePath(found$path), normalizePath(mock1$wb_cmd))
    expect_match(found$how, "PATH")
    expect_equal(ciftiTools:::find_wb_cmd("default")$path, mock2$wb_cmd)

    # The message mentions an environment variable which could not be used.
    expect_no_match(ciftiTools:::wb_found_msg(found), "is set, but")
    Sys.setenv(CARET7DIR = empty_dir)
    found <- ciftiTools:::find_wb_cmd()
    expect_match(found$how, "PATH")
    expect_match(
      ciftiTools:::wb_found_msg(found),
      "`CARET7DIR` is set, but `wb_command` was not found there", fixed = TRUE
    )
  })

  # The default locations are for this operating system, and do not need to exist.
  expect_silent(def <- ciftiTools:::wb_default_paths())
  expect_type(def, "character")
  expect_true(length(def) > 0 && !anyNA(def))
  if (unname(Sys.info()["sysname"]) == "Darwin") {
    expect_true("/Applications/ConnectomeWorkbench.app" %in% def)
  }
})

test_that("the wb_path option always wins, and is not changed", {
  skip_on_os("windows")
  wbtest_clean({
    mock1 <- wbtest_mock_wb("bin_macosxub")
    mock2 <- wbtest_mock_wb("bin_linux64")
    Sys.setenv(
      CIFTITOOLS_WB_PATH = mock1$wb, CARET7DIR = mock1$bin_dir,
      PATH = mock1$bin_dir
    )

    capture.output(ciftiTools.setOption("wb_path", mock2$wb))
    expect_equal(ciftiTools.getOption("wb_path"), mock2$wb_cmd)
    expect_equal(getOption("ciftiTools_wb_path"), mock2$wb_cmd)
    expect_equal(run_wb_cmd("-a", ignore.stdout = FALSE), "mock wb_command -a")
    opts <- ciftiTools.listOptions()
    expect_equal(opts$CurrentValue[opts$OptionName == "wb_path"], mock2$wb_cmd)
    expect_equal(opts$Notes[opts$OptionName == "wb_path"], "")

    # Even if the option is not a valid path.
    options(ciftiTools_wb_path = "wbtest_not_a_path/wb_command")
    expect_equal(ciftiTools.getOption("wb_path"), "wbtest_not_a_path/wb_command")
    expect_equal(getOption("ciftiTools_wb_path"), "wbtest_not_a_path/wb_command")

    # Unsetting the option goes back to searching.
    ciftiTools.setOption("wb_path", NULL)
    expect_equal(ciftiTools.getOption("wb_path"), mock1$wb_cmd)
  })
})

test_that("the Workbench which was found is announced once, unless suppressed", {
  skip_on_os("windows")
  wbtest_clean({
    mock1 <- wbtest_mock_wb("bin_macosxub")
    Sys.setenv(CIFTITOOLS_WB_PATH = mock1$wb)

    # "suppress_msgs" is `TRUE`.
    expect_no_message(out <- run_wb_cmd("-a", ignore.stdout = FALSE))
    expect_equal(out, "mock wb_command -a")

    options(ciftiTools_suppress_msgs = FALSE)
    msgs <- character(0)
    withCallingHandlers(
      capture.output(out <- run_wb_cmd("-a", ignore.stdout = FALSE)),
      message = function(m) {
        msgs <<- c(msgs, conditionMessage(m)); invokeRestart("muffleMessage")
      }
    )
    expect_equal(out, "mock wb_command -a")
    # (Every call also has the message "Using the Connectome Workbench.")
    using_msg <- "^Using the Connectome Workbench\\.\n$"
    msgs <- msgs[!grepl(using_msg, msgs)]
    expect_length(msgs, 1)
    expect_match(msgs, "found the Connectome Workbench using the environment variable `CIFTITOOLS_WB_PATH`")
    expect_match(msgs, mock1$wb_cmd, fixed = TRUE)
    # Not the second time.
    expect_no_message(
      withCallingHandlers(
        run_wb_cmd("-a", ignore.stdout = FALSE),
        message = function(m) {
          if (grepl(using_msg, conditionMessage(m))) { invokeRestart("muffleMessage") }
        }
      )
    )

    # Not if the path was set by the user.
    rm(list = "told", envir = ciftiTools:::.wb_found)
    options(ciftiTools_wb_path = mock1$wb_cmd)
    expect_no_message(
      withCallingHandlers(
        run_wb_cmd("-a", ignore.stdout = FALSE),
        message = function(m) {
          if (grepl(using_msg, conditionMessage(m))) { invokeRestart("muffleMessage") }
        }
      )
    )
  })
})

test_that("get_wb_cmd_path only looks within the path it is given", {
  skip_on_os("windows")
  # A mock Workbench app in a mock "~/Applications".
  home <- gsub("(/)+", "/", tempfile("wbtest_home_"))
  bin_dir <- file.path(home, "Applications", "ConnectomeWorkbench.app", "Contents", "usr", "bin")
  dir.create(bin_dir, recursive = TRUE)
  file.create(file.path(bin_dir, "wb_command"))
  other <- file.path(home, "other")
  dir.create(other)

  with_home <- function(code) {
    old_home <- Sys.getenv("HOME", unset = NA)
    on.exit({
      if (is.na(old_home)) { Sys.unsetenv("HOME") } else { Sys.setenv(HOME = old_home) }
      unlink(home, recursive = TRUE)
    })
    Sys.setenv(HOME = home)
    code
  }
  with_home({
    skip_if_not(identical(path.expand("~"), home), "Could not mock the home folder.")

    # The Workbench in "~/Applications" is found if it is asked for...
    capture.output(out <- get_wb_cmd_path("~/Applications"))
    expect_equal(out, file.path(bin_dir, "wb_command"))
    expect_equal(ciftiTools:::wb_cmd_candidates(path.expand("~/Applications")), out)
    # ...but not for an unrelated folder.
    expect_warning(
      capture.output(out <- get_wb_cmd_path(other)),
      "does not seem to be the Workbench executable"
    )
    expect_equal(out, other)
    expect_length(ciftiTools:::wb_cmd_candidates(other), 0)
  })
})

test_that("the Workbench which is found can be used", {
  check_wb()
  wb_cmd <- ciftiTools.getOption("wb_path")
  skip_if_not(file.exists(wb_cmd))
  # (Not `wbtest_clean`: the Workbench may need the `PATH`.)
  use_found_wb <- function() {
    old_env <- Sys.getenv("CIFTITOOLS_WB_PATH", unset = NA)
    old_opts <- options(ciftiTools_wb_path = NULL)
    on.exit({
      options(old_opts)
      if (is.na(old_env)) {
        Sys.unsetenv("CIFTITOOLS_WB_PATH")
      } else {
        Sys.setenv(CIFTITOOLS_WB_PATH = old_env)
      }
    })
    Sys.setenv(CIFTITOOLS_WB_PATH = dirname(wb_cmd))
    expect_equal(ciftiTools.getOption("wb_path"), wb_cmd)
    out <- run_wb_cmd("-version", ignore.stdout = FALSE)
    expect_true(any(grepl("Connectome Workbench", out)))
  }
  use_found_wb()
})

test_that("on CRAN, check_wb skips unless the Workbench was indicated", {
  skip_on_os("windows")
  skip_if(interactive())
  old_not_cran <- Sys.getenv("NOT_CRAN", unset = NA)
  on.exit({
    if (is.na(old_not_cran)) { Sys.unsetenv("NOT_CRAN") } else { Sys.setenv(NOT_CRAN = old_not_cran) }
  })
  is_skipped <- function() {
    tryCatch({ check_wb(); FALSE }, skip = function(cond) { TRUE })
  }
  wbtest_clean({
    mock1 <- wbtest_mock_wb("bin_macosxub")
    mock2 <- wbtest_mock_wb("bin_linux64")
    wbtest_defaults$paths <- mock1$wb
    Sys.setenv(CARET7DIR = mock1$bin_dir, PATH = mock1$bin_dir)

    # A Workbench which happens to be on the machine is not used on CRAN...
    Sys.setenv(NOT_CRAN = "false")
    expect_true(is_skipped())
    expect_null(getOption("ciftiTools_wb_path"))
    # ...but one which was indicated is.
    Sys.setenv(CIFTITOOLS_WB_PATH = mock2$wb)
    expect_false(is_skipped())
    expect_equal(getOption("ciftiTools_wb_path"), mock2$wb_cmd)
    Sys.unsetenv("CIFTITOOLS_WB_PATH")
    expect_false(is_skipped())
    expect_equal(getOption("ciftiTools_wb_path"), mock2$wb_cmd)

    # Not on CRAN, the Workbench which is found is used.
    options(ciftiTools_wb_path = NULL)
    Sys.setenv(NOT_CRAN = "true")
    expect_false(is_skipped())
    expect_equal(getOption("ciftiTools_wb_path"), mock1$wb_cmd)

    # Skip if there is none.
    options(ciftiTools_wb_path = NULL)
    Sys.unsetenv("CARET7DIR")
    Sys.setenv(PATH = wbtest_empty_dir)
    wbtest_defaults$paths <- character(0)
    expect_true(is_skipped())
  })
})
