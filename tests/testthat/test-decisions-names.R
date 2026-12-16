# Regression tests for the argument renames and for `select_xifti` on dtseries.

names_xii <- function(nT=6, mwall=TRUE) {
  dat <- matrix(as.numeric(seq(4*nT)), nrow=4)
  if (mwall) {
    as.xifti(
      cortexL = dat, cortexL_mwall = c(TRUE, TRUE, FALSE, TRUE, TRUE),
      mwall_values = NULL
    )
  } else {
    as.xifti(cortexL = dat, mwall_values = NULL)
  }
}

test_that("merge_xifti uses `xii_list`, and `xifti_list` is deprecated", {
  x <- names_xii(2)
  y <- x + 100
  out <- merge_xifti(x, y)
  expect_identical(merge_xifti(xii_list = list(x, y)), out)
  # `xii_list` takes precedence over `...`, as before.
  expect_identical(merge_xifti(x, x, x, xii_list = list(x, y)), out)
  # The old name still works, but warns.
  expect_warning(
    out2 <- merge_xifti(xifti_list = list(x, y)),
    "`xifti_list` argument of `merge_xifti` is deprecated"
  )
  expect_identical(out2, out)
  # If both are given, the new name is used.
  expect_warning(
    out3 <- merge_xifti(xii_list = list(x, y), xifti_list = list(y, x)),
    "deprecated"
  )
  expect_identical(out3, out)
  expect_error(merge_xifti(xii_list = list()), "No `'xifti'` objects")
})
