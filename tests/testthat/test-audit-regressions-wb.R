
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
