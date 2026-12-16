# Find the Connectome Workbench for the tests.
#
# The package itself only uses the "wb_path" option (see `run_wb_cmd`), so if
# the option is not set, `check_wb` looks for the Workbench and sets the option
# for the rest of the session. If the option is set, it is used as it is.
#
# In order, use:
#   1. The `ciftiTools_wb_path` option, e.g. from `ciftiTools.setOption`.
#   2. The `CIFTITOOLS_WB_PATH` environment variable: the path to the Workbench
#      executable, or to a folder containing it (as for the option).
#   3. The `wb_command` on the `PATH`, or in a default install location. These
#      are not searched on CRAN, where the Workbench tests should not run.

# The path to the `wb_command` executable for `wb_path`, or `NULL`.
test_wb_cmd <- function(wb_path) {
  if (length(wb_path) != 1 || is.na(wb_path) || !nzchar(wb_path)) { return(NULL) }
  if (!file.exists(wb_path)) { return(NULL) }
  # `get_wb_cmd_path` prints the path it found, and warns if it found none.
  utils::capture.output(
    wb_cmd <- suppressWarnings(try(get_wb_cmd_path(wb_path), silent=TRUE))
  )
  if (inherits(wb_cmd, "try-error")) { return(NULL) }
  is_wb_cmd <- grepl("wb_command$|wb_command\\.exe$", wb_cmd) &&
    file.exists(wb_cmd) && !dir.exists(wb_cmd)
  if (is_wb_cmd) { wb_cmd } else { NULL }
}

find_test_wb <- function() {
  wb_paths <- Sys.getenv("CIFTITOOLS_WB_PATH")
  # Same as `!testthat:::on_cran()`.
  not_cran <- interactive() || isTRUE(as.logical(Sys.getenv("NOT_CRAN", "false")))
  if (not_cran) {
    wb_paths <- c(
      wb_paths,
      unname(Sys.which("wb_command")),
      "/Applications/ConnectomeWorkbench.app/Contents/usr/bin/wb_command",
      "~/Applications/ConnectomeWorkbench.app/Contents/usr/bin/wb_command",
      "/Applications/wb_view.app/Contents/usr/bin/wb_command",
      "~/Applications/wb_view.app/Contents/usr/bin/wb_command",
      "/Applications/workbench",
      "~/Applications/workbench",
      "~/workbench",
      "/opt/workbench",
      "/usr/local/workbench",
      "C:/Program Files/workbench",
      "C:/workbench"
    )
  }
  for (wb_path in wb_paths) {
    wb_cmd <- test_wb_cmd(wb_path)
    if (!is.null(wb_cmd)) { return(wb_cmd) }
  }
  NULL
}

# Skip the test if the Connectome Workbench is not available.
#
# The Workbench is searched for by the first test which needs it, and not when
# this file is sourced, so that `devtools::load_all()` does not set the option.
test_wb_env <- new.env()
check_wb <- function() {
  if (is.null(ciftiTools.getOption("wb_path"))) {
    if (is.null(test_wb_env$searched)) {
      test_wb_env$searched <- TRUE
      wb_cmd <- find_test_wb()
      if (!is.null(wb_cmd)) { options(ciftiTools_wb_path = wb_cmd) }
    }
  }
  if (is.null(ciftiTools.getOption("wb_path"))) {
    testthat::skip("Connectome Workbench is not available.")
  }
}
