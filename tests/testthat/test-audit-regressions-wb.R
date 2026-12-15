
check_wb <- function() {
  if (is.null(ciftiTools.getOption("wb_path"))) {
    skip("Connectome Workbench is not available.")
  }
}

test_that("convert_to_dscalar keeps the map names of a CIFTI file", {
  check_wb()
  dlabel_fname <- ciftiTools.files()$cifti["dlabel"]
  out_fname <- tempfile(fileext = ".dscalar.nii")
  on.exit(unlink(out_fname))
  convert_to_dscalar(dlabel_fname, out_fname)
  expect_identical(
    info_cifti(out_fname)$cifti$names, info_cifti(dlabel_fname)$cifti$names
  )
})

test_that("resample_cifti keeps the dtseries time metadata", {
  check_wb()
  x <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"], brainstructures = "left")
  x <- convert_xifti(x, "dtseries")
  x$meta$cifti$time_start <- 3
  x$meta$cifti$time_step <- 0.72
  out <- resample_xifti(x, resamp_res = 400, verbose = FALSE)
  expect_equal(out$meta$cifti$time_start, 3)
  expect_equal(out$meta$cifti$time_step, 0.72)
})
