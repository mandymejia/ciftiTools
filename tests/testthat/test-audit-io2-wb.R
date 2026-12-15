# Regression tests for I/O fixes which require the Connectome Workbench.

check_wb <- function() {
  if (is.null(ciftiTools.getOption("wb_path"))) {
    skip("Connectome Workbench is not available.")
  }
}

test_that("write_subcort_nifti accepts numeric subcortical labels", {
  check_wb()
  x <- read_cifti(
    ciftiTools.files()$cifti["dscalar_ones"], brainstructures="subcortical"
  )
  tdir <- tempfile("audit_io2_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))
  labs <- x$meta$subcort$labels
  mask <- x$meta$subcort$mask

  write_subcort_nifti(
    x$data$subcort, as.numeric(labs), mask, x$meta$subcort$trans_mat,
    subcortVol_fname=file.path(tdir, "v.nii"),
    subcortLabs_fname=file.path(tdir, "l.nii")
  )
  written <- RNifti::readNifti(file.path(tdir, "l.nii"))
  expect_equal(as.numeric(written[mask]), as.numeric(labs))

  # Invalid indices are an error rather than a file of zeroes.
  expect_error(
    write_subcort_nifti(
      x$data$subcort, rep(99, length(labs)), mask, x$meta$subcort$trans_mat,
      subcortVol_fname=file.path(tdir, "v.nii"),
      subcortLabs_fname=file.path(tdir, "l2.nii")
    ),
    "substructure_table"
  )
})
