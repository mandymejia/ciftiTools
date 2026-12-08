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

test_that("run_wb_cmd raises an error when the Workbench command fails", {
  check_wb()
  expect_error(run_wb_cmd("-not-a-command"), "failed with exit status")
  expect_error(run_wb_cmd("-not-a-command", intern = FALSE), "-not-a-command")
  # The Workbench error message is included.
  expect_error(
    run_wb_cmd("-nifti-information /not/a/file.nii -print-header"),
    "The Workbench output was"
  )

  # Successful commands.
  f <- ciftiTools.files()$cifti["dscalar"]
  out <- run_wb_cmd(
    paste("-nifti-information", sys_path(f), "-print-header"),
    ignore.stdout = FALSE, ignore.stderr = TRUE
  )
  expect_true(any(grepl("intent_code", out)))
  expect_true(run_wb_cmd("-version", intern = FALSE, ignore.stdout = TRUE))
  expect_identical(run_wb_cmd("-version", ignore.stdout = TRUE), character(0))
})
