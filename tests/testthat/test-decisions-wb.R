# Tests for how the Connectome Workbench is found.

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
