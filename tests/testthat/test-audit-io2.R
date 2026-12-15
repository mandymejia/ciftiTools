# Regression tests for I/O fixes which do not require the Connectome Workbench.

test_that("write_xifti2 writes a valid label GIFTI without the ROI", {
  x <- load_parc()
  mwall <- rep(TRUE, nrow(x$data$cortex_left))
  mwall[seq(10)] <- FALSE
  x$data$cortex_left <- x$data$cortex_left[mwall,,drop=FALSE]
  x$meta$cortex$medial_wall_mask$left <- mwall
  stopifnot(is.xifti(x, messages=FALSE))
  tdir <- tempfile("audit_io2_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))

  # The medial wall used to be written as `NA`, which is not valid.
  expect_warning(
    sep <- write_xifti2(
      x, brainstructures="left", ROI_brainstructures=NULL,
      write_dir=tdir, verbose=FALSE
    ),
    "medial wall"
  )
  expect_false(any(grepl("NA", readLines(sep["cortexL"]), fixed=TRUE)))
  gii <- gifti::readgii(sep["cortexL"])
  expect_false(anyNA(gii$data[[1]]))
  expect_equal(
    as.vector(gii$data[[1]])[mwall], as.vector(x$data$cortex_left)
  )

  # With the ROI: no warning.
  expect_warning(
    write_xifti2(x, brainstructures="left", write_dir=tdir, verbose=FALSE), NA
  )
})
