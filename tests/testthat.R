library(testthat)
library(ciftiTools)

# The test files run in parallel (see `Config/testthat/parallel` in
# DESCRIPTION), with two R processes by default. Use four, except on CRAN
# (which allows two cores), unless `TESTTHAT_CPUS` says how many to use.
if (!nzchar(Sys.getenv("TESTTHAT_CPUS")) && isTRUE(as.logical(Sys.getenv("NOT_CRAN", "false")))) {
  Sys.setenv(TESTTHAT_CPUS = 4)
}

test_check("ciftiTools")
