# Regression tests for the I/O fixes from the package audit.

check_wb <- function() {
  if (is.null(ciftiTools.getOption("wb_path"))) {
    skip("Connectome Workbench is not available.")
  }
}

test_that("resample_cifti_from_template handles single-hemisphere CIFTI files", {
  check_wb()
  tdir <- tempfile(); dir.create(tdir); on.exit(unlink(tdir, recursive = TRUE))
  fnames <- ciftiTools.files()$cifti
  xii6 <- read_cifti(fnames["dscalar"])
  xii1 <- remove_xifti(read_cifti(fnames["dscalar_ones"]), "subcortical")
  f <- function(x) file.path(tdir, paste0(x, ".dscalar.nii"))
  write_cifti(xii6, f("B6"), verbose = FALSE)
  write_cifti(remove_xifti(xii6, "cortex_right"), f("L6"), verbose = FALSE)
  write_cifti(xii1, f("B1"), verbose = FALSE)
  write_cifti(remove_xifti(xii1, "cortex_right"), f("L1"), verbose = FALSE)
  write_cifti(remove_xifti(xii1, "cortex_left"), f("R1"), verbose = FALSE)

  # No Workbench command should fail (they used to, for the absent hemisphere).
  expect_no_warning(resample_cifti_from_template(f("L6"), f("L1"), f("out")))
  out <- read_cifti(f("out"))
  expect_equal(nrow(out$data$cortex_left), nrow(xii1$data$cortex_left))
  expect_null(out$data$cortex_right)

  # The result has the brainstructures of the template.
  resample_cifti_from_template(f("B6"), f("R1"), f("out2"))
  out <- read_cifti(f("out2"))
  expect_null(out$data$cortex_left)
  expect_equal(nrow(out$data$cortex_right), nrow(xii1$data$cortex_right))
  expect_error(
    resample_cifti_from_template(f("L6"), f("B1"), f("out3")),
    "in the template CIFTI but not in the original"
  )
})
