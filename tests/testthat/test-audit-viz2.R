# More regression tests for the visualization functions.

check_wb <- function() {
  if (is.null(ciftiTools.getOption("wb_path"))) {
    skip("Connectome Workbench is not available.")
  }
}

# A small subcortical `xifti` on the grid of the MNI structural image, with
# data from -1 to 1.
viz2_sub_xifti <- function(ncol = 1) {
  d <- dim(RNifti::readNifti(
    system.file("extdata/MNI152_T1_2mm_crop.nii.gz", package = "ciftiTools")
  ))
  labs <- array(0, d)
  labs[10:20, 20:30, 20:28] <- 5
  labs[30:36, 20:26, 22:26] <- 6
  mask <- labs > 0
  n <- sum(mask)
  dat <- matrix(seq(-1, 1, length.out = n * ncol), n, ncol)
  as.xifti(subcortVol = dat, subcortLabs = labs[mask], subcortMask = mask)
}

# Have `view_xifti_surface` write PNG files without rendering the rgl scene
# (taking a snapshot needs headless Chrome or an OpenGL window). The mocked
# snapshot writes a white image and records the scene in `scenes`.
viz2_mock_surf_png <- function(scenes = new.env(), env = parent.frame()) {
  local_mocked_bindings(
    check_render_backend = function(fname = FALSE) { invisible(NULL) },
    web_render_active = function() { TRUE },
    web_snapshot = function(fname) {
      assign(fname, rgl::scene3d(), envir = scenes)
      png::writePNG(array(1, c(40, 60, 3)), fname)
    },
    .env = env
  )
  scenes
}

test_that("view_xifti_surface does not return the name of a legend it did not write", {
  skip_if_not_installed("png")
  viz2_mock_surf_png()
  d <- tempfile("viz_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  # More than 200 labels: the color legend is skipped.
  xii <- load_parc("Schaefer_400")
  expect_warning(
    out <- view_xifti_surface(
      xii, fname = file.path(d, "parc.png"), hemisphere = "left", view = "lateral"
    ),
    "Too many labels"
  )
  expect_equal(basename(out), "parc.png")
  expect_true(file.exists(out))
})

test_that("view_xifti_volume writes one pdf file with a page for each `idx`", {
  d <- tempfile("viz_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  out <- suppressMessages(view_xifti_volume(
    viz2_sub_xifti(ncol = 2), idx = 1:2, fname = file.path(d, "vol.pdf"),
    structural_img = NULL
  ))
  expect_equal(basename(out), "vol.pdf")
  expect_equal(list.files(d), "vol.pdf")
  pdf_lines <- suppressWarnings(readLines(out, warn = FALSE, encoding = "bytes"))
  expect_equal(sum(grepl("/Type /Page ", pdf_lines, fixed = TRUE, useBytes = TRUE)), 2)
  expect_null(grDevices::dev.list())
})

test_that("view_xifti_surface passes on its arguments if there is no `xifti`", {
  skip_if_not_installed("png")
  scenes <- viz2_mock_surf_png()
  d <- tempfile("viz_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  out <- view_xifti_surface(
    surfL = load_surf("left"), NA_color = "red", shadows = .5,
    fname = file.path(d, "surf.png"), hemisphere = "left", view = "lateral"
  )
  expect_equal(basename(out), "surf.png")
  objs <- scenes[[out]]$objects
  obj_type <- vapply(objs, function(x) { x$type }, "")
  # `NA_color`
  mesh_colors <- objs[[which(obj_type == "triangles")]]$colors
  expect_equal(unique(unname(mesh_colors[, 1:3, drop = FALSE])), matrix(c(1, 0, 0), 1))
  # `shadows`: four lights are added to the default one.
  expect_equal(sum(obj_type == "light"), 5)
})
