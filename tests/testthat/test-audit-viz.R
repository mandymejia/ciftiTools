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

test_that("automatic color mode and limits handle sparse data and no data", {
  cm <- function(...) view_xifti.color_mode(...)
  zl <- function(...) suppressMessages(view_xifti.zlim(...))

  # Sparse (thresholded) data: the 5th and 95th percentiles are both zero.
  pos <- c(rep(0, 970), seq(1, 5, length.out = 30))
  expect_equal(
    cm(pos, "auto", NULL, NULL),
    list(color_mode = "sequential", colors = "ROY_BIG_BL_pos")
  )
  expect_equal(zl(pos, "sequential"), c(0, 5))
  expect_equal(
    cm(-pos, "auto", NULL, NULL),
    list(color_mode = "sequential", colors = "ROY_BIG_BL_neg")
  )
  expect_equal(zl(-pos, "sequential"), c(-5, 0))
  expect_equal(cm(-pos, "sequential", NULL, NULL)$colors, "ROY_BIG_BL_neg")
  both <- c(rep(0, 940), seq(1, 5, length.out = 30), -seq(1, 4, length.out = 30))
  expect_equal(
    cm(both, "auto", NULL, NULL),
    list(color_mode = "diverging", colors = "ROY_BIG_BL")
  )
  expect_equal(zl(both, "diverging"), c(-5, 0, 5))
  expect_equal(zl(both, "sequential"), c(-5, 5))
  expect_message(view_xifti.zlim(-pos, "sequential"), "color range -5 - 0")

  # Dense data: percentile-based, as before.
  dense <- seq(-1, 3, length.out = 1001)
  expect_equal(
    cm(dense, "auto", NULL, NULL),
    list(color_mode = "diverging", colors = "ROY_BIG_BL")
  )
  expect_equal(zl(dense, "diverging"), c(-2.8, 0, 2.8))
  expect_equal(
    cm(dense + 2, "auto", NULL, NULL),
    list(color_mode = "sequential", colors = "ROY_BIG_BL_pos")
  )
  expect_equal(zl(dense + 2, "sequential"), c(0, 4.8))
  expect_equal(zl(dense - 4, "sequential"), c(-4.8, 0))

  # `zlim` and `colors` from the user.
  expect_equal(cm(dense, "auto", NULL, c(0, 1))$color_mode, "sequential")
  expect_equal(cm(dense + 2, "auto", NULL, c(-1, 0, 1))$color_mode, "diverging")
  expect_equal(
    cm(pos, "auto", "viridis", NULL),
    list(color_mode = "sequential", colors = "viridis")
  )

  # No data: an explicit color mode used to cause an error.
  for (v in list(NULL, rep(NA_real_, 5))) {
    expect_equal(
      cm(v, "sequential", NULL, NULL),
      list(color_mode = "sequential", colors = "ROY_BIG_BL")
    )
    expect_equal(cm(v, "auto", NULL, NULL)$color_mode, "diverging")
  }
})

test_that("view_xifti_volume plots sparse negative data", {
  xii <- viz_sub_xifti()
  xii$data$subcort[] <- 0
  xii$data$subcort[seq(20), ] <- -3
  fname <- tempfile(fileext = ".png")
  on.exit(unlink(fname))
  suppressMessages(expect_message(
    view_xifti_volume(xii, fname = fname), "color range -3 - 0"
  ))
  expect_true(file.exists(fname))
})
