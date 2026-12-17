# Build --> Install and Restart
# [Edit this] path to the Workbench for your computer.
my_wb <- "~/Applications"

library(testthat)
library(ciftiTools)

if (interactive()) { ciftiTools.setOption("wb_path", my_wb) }
tests_dir <- "testthat"
if (!endsWith(getwd(), "tests")) { tests_dir <- file.path("tests", tests_dir) }
# The helper functions used by the tests, e.g. `check_wb`.
for (helper_fname in list.files(tests_dir, "^helper.*\\.[rR]$", full.names=TRUE)) {
  source(helper_fname)
}
source(file.path(tests_dir, "test-reading.R"))
source(file.path(tests_dir, "test-writing.R"))
source(file.path(tests_dir, "test-resampling.R"))
source(file.path(tests_dir, "test-plotting_surf.R"))
source(file.path(tests_dir, "test-plotting_surf_dscalar.R"))
source(file.path(tests_dir, "test-plotting_surf_dlabel.R"))
source(file.path(tests_dir, "test-plotting_surf_dscalar_ones.R"))
source(file.path(tests_dir, "test-plotting_sub.R"))
source(file.path(tests_dir, "test-plotting_together.R"))
source(file.path(tests_dir, "test-plotting_together_subcortex.R"))
source(file.path(tests_dir, "test-misc.R"))
source(file.path(tests_dir, "test-misc_dtseries.R"))
source(file.path(tests_dir, "test-misc_dscalar.R"))
source(file.path(tests_dir, "test-misc_dlabel.R"))
source(file.path(tests_dir, "test-misc_dscalar_ones.R"))
# The other test files in "testthat" (e.g. "test-audit-*.R") are not run here:
#   some of them use internal functions and mocking, which need the package
#   namespace. Run all the tests with `devtools::test()`.
# Other recommended tests
#       Read a v1 CIFTI
