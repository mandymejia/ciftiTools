# Skip the test if the Connectome Workbench is not available.
#
# The package looks for the Workbench itself if the "wb_path" option is not
# set: see the "Connectome Workbench path" section of
# `help(ciftiTools.setOption)`. `check_wb` relies on that, with two additions:
#
#   * On CRAN (as for `testthat::skip_on_cran`: not interactive, and `NOT_CRAN`
#     is not true), the Workbench tests run only if the Workbench was indicated
#     explicitly, with the `ciftiTools_wb_path` option or the
#     `CIFTITOOLS_WB_PATH` environment variable. Otherwise, whether these
#     (slow) tests run during a CRAN check would depend on whether a Workbench
#     happens to be on the `PATH` or in a default location of that machine.
#   * The Workbench which was found is set as the option, so that all the tests
#     use the same one, and so that the tests are not affected by the message
#     which is printed the first time a Workbench which was found is used.
#
# The Workbench is looked for by the first test which needs it, and not when
# this file is sourced, so that `devtools::load_all()` does not set the option.
check_wb <- function() {
  if (is.null(getOption("ciftiTools_wb_path"))) {
    # Same as `testthat:::on_cran()`.
    on_cran <- !interactive() && !isTRUE(as.logical(Sys.getenv("NOT_CRAN", "false")))
    if (on_cran && !nzchar(Sys.getenv("CIFTITOOLS_WB_PATH"))) {
      testthat::skip("On CRAN, and the Connectome Workbench was not indicated.")
    }
    wb_cmd <- ciftiTools.getOption("wb_path")
    if (is.null(wb_cmd)) {
      testthat::skip("Connectome Workbench is not available.")
    }
    options(ciftiTools_wb_path = wb_cmd)
  }
}
