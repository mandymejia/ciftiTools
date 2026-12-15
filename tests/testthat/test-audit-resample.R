test_that("fix_gifti_mwall works for a ROI whose data array is not named 'normal'", {
  dat <- matrix(c(NA, NA, 1, 2, 3, NA, NA, 4, 5, 6), ncol = 2)
  metric_fname <- tempfile(fileext = ".func.gii")
  ROI_fname <- tempfile(fileext = ".func.gii")
  on.exit(unlink(c(metric_fname, ROI_fname)))
  write_metric_gifti(dat, metric_fname, "left")
  write_metric_gifti(matrix(1, nrow = 5), ROI_fname, "left")
  expect_false("normal" %in% names(gifti::readgii(ROI_fname)$data))
  suppressWarnings(fix_gifti_mwall(metric_fname, metric_fname, ROI_fname, ROI_fname))
  expect_equal(c(gifti::readgii(ROI_fname)$data[[1]]), c(0, 0, 1, 1, 1))
  expect_equal(
    do.call(cbind, unname(gifti::readgii(metric_fname)$data)),
    cbind(c(0, 0, 1, 2, 3), c(0, 0, 4, 5, 6))
  )
})

test_that("transform_xifti with a dlabel and a matrix only warns about the result", {
  x <- load_parc("Schaefer_100")
  # 500 is not in the label table, but the result has the original labels.
  m <- matrix(500, nrow = nrow(x), ncol = ncol(x))
  expect_no_warning(y <- transform_xifti(x, pmin, m))
  expect_equal(y$meta$cifti$intent, 3007)
  expect_equal(as.matrix(y), as.matrix(x))
  expect_no_warning(y <- transform_xifti(m, pmin, x))
  expect_equal(y$meta$cifti$intent, 3007)
  expect_equal(as.matrix(y), as.matrix(x))
  # One warning, rather than two, if the result is not in the label table.
  w <- NULL
  y <- withCallingHandlers(
    x + (m / 1000),
    warning = function(cond) {
      w <<- c(w, conditionMessage(cond))
      invokeRestart("muffleWarning")
    }
  )
  expect_length(w, 1)
  expect_match(w, "Changing the xifti intent from dlabel to dscalar")
  expect_equal(y$meta$cifti$intent, 3006)
})
