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

test_that("make_cortex keeps the label table of a label GIFTI with one label", {
  label_fname <- tempfile(fileext = ".label.gii")
  metric_fname <- tempfile(fileext = ".func.gii")
  on.exit(unlink(c(label_fname, metric_fname)))
  label_table <- data.frame(
    Key = 1, Red = 0.2, Green = 0.4, Blue = 0.6, Alpha = 1, row.names = "A"
  )
  write_metric_gifti(
    matrix(1L, nrow = 4), label_fname, "left",
    intent = "LABEL", data_type = "INT32", label_table = label_table
  )
  out <- make_cortex(label_fname)
  expect_equal(out$label_table, label_table)
  x <- make_xifti(cortexL = label_fname)
  expect_equal(x$meta$cifti$labels[[1]], label_table)

  # The default one-label table of a metric GIFTI is still not used.
  write_metric_gifti(matrix(c(1.5, 2.5, 3.5, 4.5), ncol = 1), metric_fname, "left")
  expect_equal(nrow(gifti::readgii(metric_fname)$label), 1)
  expect_null(make_cortex(metric_fname)$label_table)

  # Nor is the default table of a label GIFTI.
  default_table <- data.frame(
    Key = 0, Red = 1, Green = 1, Blue = 1, Alpha = 0, row.names = "???"
  )
  write_metric_gifti(
    matrix(0L, nrow = 4), label_fname, "left",
    intent = "LABEL", data_type = "INT32", label_table = default_table
  )
  expect_equal(nrow(gifti::readgii(label_fname)$label), 1)
  expect_null(make_cortex(label_fname)$label_table)
})
