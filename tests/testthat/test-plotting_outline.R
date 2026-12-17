# Tests for the `outline` argument of `view_xifti_surface` (#67).

# Have `view_xifti_surface` write PNG files without rendering the rgl scene,
# and record the scene of each file in `scenes`. (As in "test-audit-viz2.R".)
outline_mock_surf_png <- function(scenes = new.env(), env = parent.frame()) {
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

# The colors of the mesh in a recorded scene, as hex codes.
outline_mesh_colors <- function(scene) {
  objs <- scene$objects
  obj_type <- vapply(objs, function(x) { x$type }, "")
  cols <- objs[[which(obj_type == "triangles")]]$colors
  grDevices::rgb(cols[, 1], cols[, 2], cols[, 3])
}

test_that("outline rings alternate outside and inside the border", {
  # A strip of triangles: vertices 1 to 10, in a row. Each vertex neighbors
  #   the two vertices on either side, so each ring is two vertices wide.
  faces <- cbind(1:8, 2:9, 3:10)
  ov <- function(vals, width) { which(view_xifti_surface.outline_verts(vals, faces, width)) }

  # The mask is vertices 6 to 10.
  mask <- rep(c(0, 1), each = 5)
  expect_identical(ov(mask, 1), 4:5) # outside
  expect_identical(ov(mask, 2), 4:7) # outside, inside
  expect_identical(ov(mask, 3), 2:7) # 2 outside, 1 inside
  expect_identical(ov(mask, 4), 2:9) # 2 outside, 2 inside
  expect_identical(ov(mask, 5), 1:9)

  # The outer side is the side with the lower value.
  expect_identical(ov(as.logical(mask), 1), 4:5)
  expect_identical(ov(1 - mask, 1), 6:7)
  expect_identical(ov(1 - mask, 3), 4:9)

  # The rings stay within their region.
  vals <- c(0, 0, 0, 0, 0, 1, 1, 2, 2, 2)
  expect_identical(ov(vals, 1), 4:7)
  expect_identical(ov(vals, 3), 2:9)

  # No border next to `NA`, nor in a constant region.
  expect_length(ov(c(NA, rep(0, 9)), 2), 0)
  expect_length(ov(rep(c(0, NA), each = 5), 2), 0)
})

test_that("outline data can be a xifti or a matrix, and is unmasked", {
  xii <- as.xifti(
    cortexL = matrix(1:3), cortexL_mwall = c(TRUE, FALSE, TRUE, TRUE),
    cortexR = matrix(4:5)
  )
  expected <- list(left = matrix(c(1, NA, 0, 1)), right = matrix(c(0, 1)))

  out <- view_xifti_surface.outline_data(c(1, 0, 1, 0, 1), xii, idx = 1)
  expect_equal(out, expected)
  out <- view_xifti_surface.outline_data(newdata_xifti(xii, c(1, 0, 1, 0, 1)), xii, idx = 1)
  expect_equal(out, expected)

  # One column for each `idx`.
  out <- view_xifti_surface.outline_data(cbind(1:5, 5:1), xii, idx = 1:2)
  expect_equal(ncol(out$left), 2)

  # One column for each column of `xifti`: the `idx` columns are used.
  xii3 <- newdata_xifti(xii, matrix(1:15, 5, 3))
  out <- view_xifti_surface.outline_data(matrix(1:15, 5, 3), xii3, idx = c(3, 1))
  expect_equal(out$right, matrix(c(14, 15, 4, 5), 2))
  out <- view_xifti_surface.outline_data(xii3 > 7, xii3, idx = 2)
  expect_equal(out$left, matrix(c(0, NA, 0, 1)))

  expect_error(view_xifti_surface.outline_data(1:4, xii, idx = 1), "rows")
  expect_error(view_xifti_surface.outline_data(cbind(1:5, 5:1), xii, idx = 1), "columns")
  expect_error(view_xifti_surface.outline_data(cbind(1:5, 5:1), xii3, idx = 1), "columns")
  expect_error(view_xifti_surface.outline_data("a", xii, idx = 1), "should be")
})

test_that("view_xifti_surface draws the outline over continuous data", {
  skip_if_not_installed("png")
  scenes <- outline_mock_surf_png()
  d <- tempfile("outline_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  xii <- convert_to_dscalar(load_parc())
  green <- "#00FF00" # not in the "Greys" palette
  plot_it <- function(name, ...) {
    out <- view_xifti_surface(
      xii, colors = "Greys", fname = file.path(d, name), hemisphere = "left",
      view = "lateral", legend_embed = FALSE, legend_fname = FALSE, ...
    )
    outline_mesh_colors(scenes[[out]])
  }

  no_outline <- plot_it("none.png")
  expect_false(green %in% no_outline)

  thin <- plot_it("thin.png", outline = xii > 8, outline_color = green)
  thick <- plot_it("thick.png", outline = xii > 8, outline_color = green, outline_width = 3)
  expect_true(green %in% thin)
  expect_gt(sum(thick == green), sum(thin == green))
  # Elsewhere, the colors are the same as without the outline.
  expect_identical(thin[thin != green], no_outline[thin != green])

  # A matrix works as well as a `xifti`.
  thin2 <- plot_it("thin2.png", outline = as.matrix(xii) > 8, outline_color = green)
  expect_identical(thin2, thin)

  expect_error(plot_it("bad.png", outline = xii > 8, outline_width = 0), "outline_width")
})
