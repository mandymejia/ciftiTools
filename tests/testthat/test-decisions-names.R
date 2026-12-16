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

test_that("apply_parc uses `mwall_values`, and `mwall_value` is deprecated", {
  x <- names_xii(2)
  # Five vertices, of which the third is in the medial wall.
  parc <- c(1, 1, 2, 2, 2)
  # By default the medial wall is filled with `NA`.
  expect_equal(unname(apply_parc(x, parc)), rbind(c(1.5, 5.5), c(NA_real_, NA)))
  out <- apply_parc(x, parc, mwall_values = 0)
  expect_equal(unname(out), rbind(c(1.5, 5.5), c(7/3, 15/3)))
  # Still the fourth argument.
  expect_identical(apply_parc(x, parc, colMeans, 0), out)
  # Arguments to `FUN` are still passed on.
  expect_equal(
    unname(apply_parc(x, parc, mwall_values = NA, na.rm = TRUE)),
    rbind(c(1.5, 5.5), c(3.5, 7.5))
  )
  # The old name still works, but warns.
  expect_warning(
    out2 <- apply_parc(x, parc, mwall_value = 0),
    "`mwall_value` argument of `apply_parc` is deprecated"
  )
  expect_identical(out2, out)
  # If both are given, the new name is used.
  expect_warning(
    out3 <- apply_parc(x, parc, mwall_values = 0, mwall_value = 100),
    "deprecated"
  )
  expect_identical(out3, out)
  # It is the fill value for the medial wall, so it must be a single value.
  expect_error(apply_parc(x, parc, mwall_values = c(NA, NaN)), "single value")
  expect_error(apply_parc(x, parc, mwall_values = NULL), "single value")
  expect_error(
    suppressWarnings(apply_parc(x, parc, mwall_value = c(0, 1))), "single value"
  )
})
