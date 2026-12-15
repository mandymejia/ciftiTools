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
