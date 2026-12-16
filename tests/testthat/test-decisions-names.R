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

names_dtseries <- function(nT=10, time_start=3, time_step=0.5) {
  convert_xifti(
    names_xii(nT), "dtseries", time_start=time_start, time_step=time_step
  )
}

test_that("select_xifti updates the time metadata of a dtseries", {
  x <- names_dtseries()
  time_of <- function(xii) {
    xii$meta$cifti$time_start +
      xii$meta$cifti$time_step * (seq(ncol(xii)) - 1)
  }
  times <- time_of(x)

  # The first columns: nothing changes.
  y <- select_xifti(x, 1:4)
  expect_equal(y$meta$cifti$time_start, 3)
  expect_equal(y$meta$cifti$time_step, 0.5)

  # Contiguous columns which do not start at the first.
  expect_silent(y <- select_xifti(x, 4:8))
  expect_equal(y$meta$cifti$time_start, 4.5)
  expect_equal(y$meta$cifti$time_step, 0.5)
  expect_equal(time_of(y), times[4:8])
  expect_equal(as.matrix(y), as.matrix(x)[, 4:8])
  expect_equal(y$meta$cifti$intent, 3002)
  expect_equal(y$meta$cifti$misc$select, 4:8)

  # A single column.
  y <- select_xifti(x, 6)
  expect_equal(y$meta$cifti$time_start, times[6])
  expect_equal(y$meta$cifti$time_step, 0.5)

  # Evenly spaced columns: the step changes too.
  expect_silent(y <- select_xifti(x, seq(3, 9, 2)))
  expect_equal(y$meta$cifti$time_step, 1)
  expect_equal(time_of(y), times[seq(3, 9, 2)])
  y <- select_xifti(x, seq(1, 10, 3))
  expect_equal(time_of(y), times[seq(1, 10, 3)])

  # Selecting twice is the same as selecting once.
  y <- select_xifti(select_xifti(x, seq(2, 10, 2)), 2:4)
  expect_equal(time_of(y), times[c(4, 6, 8)])
  expect_true(is.xifti(y))
})

test_that("select_xifti drops the time metadata of an irregular selection", {
  x <- names_dtseries()
  for (idx in list(c(1, 2, 4), 5:1, c(2, 2, 2), c(1, 1), c(1:10, 1:10))) {
    expect_message(
      y <- select_xifti(x, idx),
      "not a regular time series"
    )
    # Still a valid dtseries, but without the start and the step.
    expect_true(is.xifti(y))
    expect_equal(y$meta$cifti$intent, 3002)
    expect_null(y$meta$cifti$time_start)
    expect_null(y$meta$cifti$time_step)
    expect_equal(y$meta$cifti$time_unit, "second")
    expect_equal(as.matrix(y), as.matrix(x)[, idx])
    # Nothing more to drop.
    expect_silent(select_xifti(y, c(2, 1)))
  }
})

test_that("select_xifti handles a dtseries with only one time field", {
  x <- names_dtseries()
  x$meta$cifti["time_start"] <- list(NULL)
  # The first columns, in order: nothing to change.
  expect_silent(y <- select_xifti(x, 1:3))
  expect_equal(y$meta$cifti$time_step, 0.5)
  # Otherwise the times cannot be worked out; the message says why.
  expect_message(y <- select_xifti(x, 2:4), "Only one of `time_start`")
  expect_null(y$meta$cifti$time_start)
  expect_null(y$meta$cifti$time_step)
  expect_true(is.xifti(y))
  expect_message(select_xifti(x, c(3, 1)), "not a regular time series")
})

test_that("select_xifti leaves other intents alone", {
  x <- names_xii(4)
  expect_silent(y <- select_xifti(x, c(3, 1)))
  expect_null(y$meta$cifti$time_start)
  ds <- convert_xifti(x, "dscalar")
  expect_silent(y <- select_xifti(ds, c(3, 1)))
  expect_equal(y$meta$cifti$names, ds$meta$cifti$names[c(3, 1)])
  expect_false("time_start" %in% names(y$meta$cifti))
})

test_that("newdata_xifti keeps the time metadata for a new number of columns", {
  x <- names_dtseries()
  # (`newdata_xifti` has an unrelated message about `names`.)
  expect_no_message(
    y <- newdata_xifti(x, matrix(0, nrow(x), 3)),
    message = "not a regular time series"
  )
  expect_equal(dim(y), c(nrow(x), 3))
  expect_equal(y$meta$cifti$time_start, 3)
  expect_equal(y$meta$cifti$time_step, 0.5)
  # No time metadata fields are added to a `xifti` without them.
  x <- names_xii(4)
  y <- newdata_xifti(x, matrix(0, nrow(x), 2))
  expect_false(any(c("time_start", "time_step") %in% names(y$meta$cifti)))
})

test_that("read_cifti with `idx` updates the time metadata of a dtseries", {
  check_wb()
  # A small dtseries file with six columns.
  x <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"], brainstructures = "left")
  x <- newdata_xifti(x, matrix(rep(as.numeric(1:6), each = nrow(x)), ncol = 6))
  x <- convert_xifti(x, "dtseries", time_start = 3, time_step = 0.5)
  fname <- tempfile(fileext = ".dtseries.nii")
  on.exit(unlink(fname))
  write_cifti(x, fname, verbose = FALSE)

  y <- read_cifti(fname)
  expect_equal(y$meta$cifti$time_start, 3)
  expect_equal(y$meta$cifti$time_step, 0.5)

  # `read_cifti_convert`
  y <- read_cifti(fname, idx = 3:5)
  expect_equal(unique(c(as.matrix(y)[1, ])), 3:5)
  expect_equal(y$meta$cifti$time_start, 4)
  expect_equal(y$meta$cifti$time_step, 0.5)
  y <- read_cifti(fname, idx = c(2, 4, 6))
  expect_equal(y$meta$cifti$time_start, 3.5)
  expect_equal(y$meta$cifti$time_step, 1)
  expect_message(
    y <- read_cifti(fname, idx = c(1, 2, 5)), "not a regular time series"
  )
  expect_true(is.xifti(y))
  expect_equal(y$meta$cifti$intent, 3002)
  expect_null(y$meta$cifti$time_start)
  expect_null(y$meta$cifti$time_step)

  # `read_cifti_separate`
  y <- read_cifti_separate(fname, idx = c(2, 4, 6), verbose = FALSE)
  expect_equal(unique(c(as.matrix(y)[1, ])), c(2, 4, 6))
  expect_equal(y$meta$cifti$time_start, 3.5)
  expect_equal(y$meta$cifti$time_step, 1)
  expect_message(
    y <- read_cifti_separate(fname, idx = c(6, 1), verbose = FALSE),
    "not a regular time series"
  )
  expect_null(y$meta$cifti$time_start)

  # The selection of a selection which was written out.
  fname2 <- tempfile(fileext = ".dtseries.nii")
  on.exit(unlink(fname2), add = TRUE)
  write_cifti(select_xifti(x, 2:6), fname2, verbose = FALSE)
  y <- read_cifti(fname2, idx = 2)
  expect_equal(c(as.matrix(y)[1, ]), 3)
  expect_equal(y$meta$cifti$time_start, 4)

  # A dtseries without the start and the step can be written.
  fname3 <- tempfile(fileext = ".dtseries.nii")
  on.exit(unlink(fname3), add = TRUE)
  suppressMessages(write_cifti(select_xifti(x, c(3, 1)), fname3, verbose = FALSE))
  y <- read_cifti(fname3)
  expect_equal(unique(c(as.matrix(y)[1, ])), c(3, 1))
  expect_equal(y$meta$cifti$time_start, 0)
  expect_equal(y$meta$cifti$time_step, 1)
})
