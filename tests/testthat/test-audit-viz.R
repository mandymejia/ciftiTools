# Regression tests for the visualization functions.

check_wb <- function() {
  if (is.null(ciftiTools.getOption("wb_path"))) {
    skip("Connectome Workbench is not available.")
  }
}

# A small subcortical `xifti` on the grid of the MNI structural image. `vals`
# are the values of the voxels in the large (left) and small (right) blob.
viz_sub_xifti <- function(vals = NULL, ncol = 1) {
  d <- dim(RNifti::readNifti(
    system.file("extdata/MNI152_T1_2mm_crop.nii.gz", package = "ciftiTools")
  ))
  labs <- array(0, d)
  labs[10:20, 20:30, 20:28] <- 5
  labs[30:36, 20:26, 22:26] <- 6
  mask <- labs > 0
  n <- sum(mask)
  dat <- if (is.null(vals)) {
    matrix(seq(-1, 1, length.out = n * ncol), n, ncol)
  } else {
    matrix(vals[labs[mask] - 4], n, ncol)
  }
  as.xifti(subcortVol = dat, subcortLabs = labs[mask], subcortMask = mask)
}

test_that("view_xifti_surface checks the render backend for the requested file", {
  local_mocked_bindings(
    check_render_backend = function(fname = FALSE) {
      stop("backend checked for: ", paste(fname, collapse = " "))
    }
  )
  xii <- as.xifti(cortexL = matrix(1, 10, 1))
  expect_error(
    view_xifti_surface(xii, fname = file.path(tempdir(), "abc.png")),
    "backend checked for: .*abc\\.png"
  )
  expect_error(
    view_xifti_surface(xii, fname = TRUE),
    "backend checked for: TRUE"
  )
})
