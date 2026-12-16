# Regression tests for decisions about the viewers and the graphics devices.

# A small subcortical `xifti` on the grid of the MNI structural image, with
# continuous data or (`qual`) with labels.
dv_sub_xifti <- function(qual = FALSE, ncol = 1) {
  d <- dim(RNifti::readNifti(
    system.file("extdata/MNI152_T1_2mm_crop.nii.gz", package = "ciftiTools")
  ))
  labs <- array(0, d)
  labs[10:20, 20:30, 20:28] <- 5
  labs[30:36, 20:26, 22:26] <- 6
  mask <- labs > 0
  n <- sum(mask)
  dat <- if (qual) {
    matrix(c(2, 3)[labs[mask] - 4], n, ncol)
  } else {
    matrix(seq(-1, 1, length.out = n * ncol), n, ncol)
  }
  xii <- as.xifti(subcortVol = dat, subcortLabs = labs[mask], subcortMask = mask)
  if (qual) { xii <- convert_xifti(xii, "dlabel") }
  xii
}

# A cortical `xifti` with labels or (`qual = FALSE`) with continuous data.
dv_surf_xifti <- function(qual = FALSE, ncol = 1) {
  xii <- load_parc()
  if (qual) { return(xii) }
  xii <- convert_xifti(xii, "dscalar")
  n <- nrow(as.matrix(xii))
  newdata_xifti(xii, matrix(seq(-1, 1, length.out = n * ncol), n, ncol))
}

# Make `view_xifti_surface` write PNG files without rgl or Chrome.
# (The mocked functions are restored when the test exits: any `on.exit` in the
# test after this needs `add = TRUE`, or it replaces that and the mocks stay.)
dv_mock_surf_png <- function(env = parent.frame()) {
  local_mocked_bindings(
    check_render_backend = function(fname = FALSE) { invisible(NULL) },
    web_render_active = function() { TRUE },
    web_snapshot = function(fname) { png::writePNG(array(1, c(40, 60, 3)), fname) },
    .env = env
  )
}

# Evaluate `code` as a user who has two graphics devices open, the first one
# being the active one. Return what happened to the user's devices:
#   `drawn`: the number of pages started on a user's device, or on a default
#     device which was opened.
#   `same_devs`: are the same devices open, and is the same one active?
# The user's devices, and the default device, are "postscript" devices, to
# tell them apart from the "png" and "pdf" devices of the view functions.
dv_user_devs <- function(code) {
  grDevices::graphics.off()
  ps_dev <- function(...) { grDevices::postscript(file = tempfile(fileext = ".ps")) }
  drawn <- 0
  old_opt <- options(device = function(...) { drawn <<- drawn + 1; ps_dev() })
  hook <- function(...) {
    # (A default device which gets opened was counted already.)
    if (names(grDevices::dev.cur()) == "postscript") { drawn <<- drawn + 1 }
  }
  old_hooks <- list(
    before.plot.new = getHook("before.plot.new"),
    before.grid.newpage = getHook("before.grid.newpage")
  )
  for (hh in names(old_hooks)) { setHook(hh, hook, "append") }
  on.exit({
    for (hh in names(old_hooks)) { setHook(hh, old_hooks[[hh]], "replace") }
    options(old_opt)
    grDevices::graphics.off()
  })
  ps_dev(); ps_dev()
  grDevices::dev.set(2)
  devs <- grDevices::dev.list()
  suppressWarnings(suppressMessages(force(code)))
  list(
    drawn = drawn,
    same_devs = identical(grDevices::dev.list(), devs) &&
      identical(grDevices::dev.cur(), devs[1])
  )
}

test_that("view_xifti_volume does not draw a legend which is not embedded or saved", {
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

test_that("view_xifti_surface does not draw a legend which is not embedded or saved", {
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
