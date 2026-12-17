# Regression tests for decisions about the viewers and the graphics devices.
# The helpers are in "helper-decisions-viewers.R", and the tests of
# `view_xifti_surface` are in "test-decisions-viewers_surface.R".

test_that("view_xifti_volume does not draw a legend which is not embedded or saved", {
  skip_on_cran() # slow
  skip_if_not_installed("fields")
  skip_if_not_installed("ggpubr")
  skip_if_not_installed("gridExtra")
  d <- tempfile("dv_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  for (qual in c(FALSE, TRUE)) {
    xii <- dv_sub_xifti(qual, ncol = 2)
    for (ext in c(".png", ".pdf")) {
      for (together in list(NULL, "idx", "leg")) {
        res <- dv_user_devs(out <- view_xifti_volume(
          xii, idx = 1:2, fname = file.path(d, paste0("vol", ext)),
          together = together, legend_embed = FALSE, legend_fname = FALSE,
          structural_img = NULL
        ))
        expect_equal(res$drawn, 0, info = paste(qual, ext, together))
        expect_true(all(file.exists(out)))
        expect_false(any(grepl("legend", out)))
        unlink(out)
      }
    }
  }
  expect_false(any(grepl("legend", list.files(d))))

  # With `legend_fname`, the legend is written and still not drawn.
  for (qual in c(FALSE, TRUE)) {
    res <- dv_user_devs(out <- view_xifti_volume(
      dv_sub_xifti(qual), fname = file.path(d, "vol.png"), legend_embed = FALSE,
      structural_img = NULL
    ))
    expect_equal(res$drawn, 0)
    expect_equal(basename(out), c("vol.png", "vol_legend.png"))
    expect_true(all(file.exists(out)))
    unlink(out)
  }
})

test_that("view_xifti_volume still draws the legend if no file is written", {
  skip_on_cran() # slow
  skip_if_not_installed("fields")
  skip_if_not_installed("ggpubr")
  skip_if_not_installed("gridExtra")
  # Continuous data: a page for the slices, and with the color bar embedded.
  n_embed <- dv_user_devs(view_xifti_volume(
    dv_sub_xifti(), legend_embed = TRUE, structural_img = NULL
  ))$drawn
  expect_gt(n_embed, 0)
  # The separate color bar is drawn too, even if `legend_fname` is `FALSE`.
  for (legend_fname in list("[fname]_legend", FALSE)) {
    n_sep <- dv_user_devs(view_xifti_volume(
      dv_sub_xifti(), legend_embed = FALSE, legend_fname = legend_fname,
      structural_img = NULL
    ))$drawn
    expect_gt(n_sep, n_embed)
  }
  # Qualitative data: the color legend is a `grid` page.
  grid_pages <- 0
  old_hook <- getHook("before.grid.newpage")
  setHook("before.grid.newpage", function(...) { grid_pages <<- grid_pages + 1 }, "append")
  on.exit(setHook("before.grid.newpage", old_hook, "replace"), add = TRUE)
  dv_user_devs(view_xifti_volume(
    dv_sub_xifti(TRUE), legend_fname = FALSE, structural_img = NULL
  ))
  expect_gt(grid_pages, 0)
  # A composite which is not written to a file is drawn, with its legend.
  for (qual in c(FALSE, TRUE)) {
    res <- dv_user_devs(view_xifti_volume(
      dv_sub_xifti(qual, ncol = 2), idx = 1:2, together = "idx",
      legend_fname = FALSE, structural_img = NULL
    ))
    expect_gt(res$drawn, 1)
  }
})

test_that("view_xifti_volume leaves the user's graphics devices alone", {
  skip_on_cran() # slow
  skip_if_not_installed("fields")
  skip_if_not_installed("ggpubr")
  skip_if_not_installed("gridExtra")
  d <- tempfile("dv_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  for (qual in c(FALSE, TRUE)) {
    xii <- dv_sub_xifti(qual, ncol = 2)
    # Writing files: nothing is drawn on the user's devices either.
    for (ext in c(".png", ".pdf")) {
      for (together in list(NULL, "idx", "leg", c("idx", "leg"))) {
        for (legend_fname in list("[fname]_legend", FALSE)) {
          res <- dv_user_devs(out <- view_xifti_volume(
            xii, idx = 1:2, fname = file.path(d, paste0("vol", ext)),
            together = together, legend_fname = legend_fname, structural_img = NULL
          ))
          info <- paste(qual, ext, paste(together, collapse = "+"), legend_fname)
          expect_true(res$same_devs, info = info)
          expect_equal(res$drawn, 0, info = info)
          expect_true(all(file.exists(out)), info = info)
        }
      }
    }
    # Drawing on the active device.
    for (together in list(NULL, "idx", "leg")) {
      res <- dv_user_devs(view_xifti_volume(
        xii, idx = 1:2, together = together, structural_img = NULL
      ))
      expect_true(res$same_devs)
      expect_gt(res$drawn, 0)
      expect_equal(res$drawn_other, 0)
    }
  }
})

test_that("view_comp leaves the other graphics devices alone when it writes a file", {
  skip_if_not_installed("png")
  skip_if_not_installed("gridExtra")
  d <- tempfile("dv_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  imgs <- file.path(d, paste0("img", 1:2, ".png"))
  for (img in imgs) { png::writePNG(array(.5, c(100, 200, 3)), img) }

  for (ext in c(".png", ".pdf")) {
    res <- dv_user_devs(out <- view_comp(
      imgs, title = "Title", fname = file.path(d, paste0("comp", ext))
    ))
    expect_true(res$same_devs)
    expect_equal(res$drawn, 0)
    expect_true(file.exists(out))
  }
  # The device of the file is closed if there is an error.
  local_mocked_bindings(grid.draw = function(...) { stop("grid.draw failed") }, .package = "grid")
  res <- dv_user_devs(expect_error(
    view_comp(imgs, fname = file.path(d, "comp2.png")), "grid.draw failed"
  ))
  expect_true(res$same_devs)
})

test_that("the viewers close the graphics devices they opened if there is an error", {
  skip_if_not_installed("fields")
  skip_if_not_installed("gridExtra")
  skip_if_not_installed("png")
  dv_mock_surf_png()
  # `view_comp` is called with the device of the composite file open.
  n_devs <- NULL
  local_mocked_bindings(view_comp = function(...) {
    n_devs <<- length(grDevices::dev.list())
    stop("view_comp failed")
  })
  d <- tempfile("dv_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  res <- dv_user_devs(expect_error(
    view_xifti_volume(
      dv_sub_xifti(ncol = 2), idx = 1:2, fname = file.path(d, "vol.png"),
      together = "idx", structural_img = NULL
    ),
    "view_comp failed"
  ))
  expect_equal(n_devs, 3)
  expect_true(res$same_devs)

  n_devs <- NULL
  res <- dv_user_devs(expect_error(
    view_xifti_surface(
      dv_surf_xifti(ncol = 2), idx = 1:2, fname = file.path(d, "surf.png"),
      hemisphere = "left", view = "lateral", together = "idx"
    ),
    "view_comp failed"
  ))
  expect_equal(n_devs, 3)
  expect_true(res$same_devs)
})

test_that("the viewers do not leave a graphics device open after writing files", {
  skip_if_not_installed("fields")
  skip_if_not_installed("png")
  dv_mock_surf_png()
  d <- tempfile("dv_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  grDevices::graphics.off()
  suppressMessages(view_xifti_volume(
    dv_sub_xifti(), fname = file.path(d, "vol.png"), structural_img = NULL
  ))
  expect_null(grDevices::dev.list())
  suppressWarnings(suppressMessages(view_xifti_surface(
    dv_surf_xifti(), fname = file.path(d, "surf.png"), hemisphere = "left",
    view = "lateral", legend_embed = FALSE
  )))
  expect_null(grDevices::dev.list())
})

test_that("the tests of the viewers restore the functions which they mock", {
  # Otherwise the tests which run after these would use the mocked functions.
  expect_identical(mget(dv_mocked, envir = asNamespace("ciftiTools")), dv_not_mocked)
})
