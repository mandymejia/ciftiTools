# Regression tests for decisions about `view_xifti_surface` and the graphics
# devices. See "test-decisions-viewers.R"; the helpers are in
# "helper-decisions-viewers.R".

test_that("view_xifti_surface does not draw a legend which is not embedded or saved", {
  skip_on_cran() # slow
  skip_if_not_installed("fields")
  skip_if_not_installed("ggpubr")
  skip_if_not_installed("gridExtra")
  skip_if_not_installed("png")
  dv_mock_surf_png()
  d <- tempfile("dv_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  for (qual in c(FALSE, TRUE)) {
    xii <- dv_surf_xifti(qual)
    for (together in list(NULL, "idx", "leg")) {
      res <- dv_user_devs(out <- view_xifti_surface(
        xii, fname = file.path(d, "surf.png"), hemisphere = "left", view = "lateral",
        together = together, legend_embed = FALSE, legend_fname = FALSE
      ))
      expect_equal(res$drawn, 0, info = paste(qual, together))
      expect_equal(basename(out), "surf.png")
      expect_true(file.exists(out))
      unlink(out)
    }
  }
  expect_length(list.files(d), 0)

  # With `legend_fname`, the legend is written and still not drawn.
  for (qual in c(FALSE, TRUE)) {
    res <- dv_user_devs(out <- view_xifti_surface(
      dv_surf_xifti(qual), fname = file.path(d, "surf.png"), hemisphere = "left",
      view = "lateral", legend_embed = FALSE
    ))
    expect_equal(res$drawn, 0)
    expect_equal(basename(out), c("surf.png", "surf_legend.png"))
    expect_true(all(file.exists(out)))
    unlink(out)
  }
})

test_that("view_xifti_surface still draws the legend if no file is written", {
  skip_on_cran() # slow
  skip_if_not_installed("fields")
  skip_if_not_installed("ggpubr")
  skip_if_not_installed("rmarkdown")
  dv_mock_surf_png()
  for (qual in c(FALSE, TRUE)) {
    for (legend_fname in list("[fname]_legend", FALSE)) {
      res <- dv_user_devs(w <- view_xifti_surface(
        dv_surf_xifti(qual), hemisphere = "left", view = "lateral", widget = TRUE,
        legend_embed = FALSE, legend_fname = legend_fname
      ))
      expect_gt(res$drawn, 0)
      expect_false(is.null(w))
    }
  }
})

test_that("view_xifti_surface leaves the user's graphics devices alone", {
  skip_on_cran() # slow
  skip_if_not_installed("fields")
  skip_if_not_installed("ggpubr")
  skip_if_not_installed("gridExtra")
  skip_if_not_installed("png")
  dv_mock_surf_png()
  d <- tempfile("dv_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE), add = TRUE)

  for (qual in c(FALSE, TRUE)) {
    xii <- dv_surf_xifti(qual, ncol = ifelse(qual, 1, 2))
    idx <- seq_len(ncol(xii))
    for (together in list(NULL, "idx", "leg", c("idx", "leg"))) {
      for (legend_embed in list(NULL, FALSE)) {
        res <- dv_user_devs(out <- view_xifti_surface(
          xii, idx = idx, fname = file.path(d, "surf.png"), hemisphere = "left",
          view = "lateral", together = together, legend_embed = legend_embed
        ))
        info <- paste(qual, paste(together, collapse = "+"), legend_embed)
        expect_true(res$same_devs, info = info)
        expect_equal(res$drawn, 0, info = info)
        expect_true(all(file.exists(out)), info = info)
      }
    }
  }

  # Printing the legend on the active device.
  skip_if_not_installed("rmarkdown")
  for (qual in c(FALSE, TRUE)) {
    res <- dv_user_devs(view_xifti_surface(
      dv_surf_xifti(qual), hemisphere = "left", view = "lateral", widget = TRUE,
      legend_embed = FALSE
    ))
    expect_true(res$same_devs)
    expect_gt(res$drawn, 0)
    expect_equal(res$drawn_other, 0)
  }
})

test_that("the tests of the viewers restore the functions which they mock", {
  # Otherwise the tests which run after these would use the mocked functions.
  expect_identical(mget(dv_mocked, envir = asNamespace("ciftiTools")), dv_not_mocked)
})
