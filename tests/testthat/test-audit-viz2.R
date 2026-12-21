# More regression tests for the visualization functions.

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
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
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
  # (A device left open by another test would make the last check fail.)
  grDevices::graphics.off()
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
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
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

# Replace the two viewers by functions with the same arguments, which record
# the arguments they were called with in `calls`.
viz2_mock_viewers <- function(calls = new.env(), env = parent.frame()) {
  get_args <- function(the_call, env) { lapply(as.list(the_call)[-1], eval, env) }
  mock_surface <- function() {
    calls$surface <- get_args(match.call(), parent.frame()); "surface"
  }
  formals(mock_surface) <- formals(view_xifti_surface)
  mock_volume <- function() {
    calls$volume <- get_args(match.call(), parent.frame()); "volume"
  }
  formals(mock_volume) <- formals(view_xifti_volume)
  local_mocked_bindings(
    view_xifti_surface = mock_surface, view_xifti_volume = mock_volume,
    .env = env
  )
  calls
}

# A `xifti` with cortical and subcortical data.
viz2_both_xifti <- function() {
  xii <- viz2_sub_xifti()
  xii$data$cortex_left <- matrix(seq(-1, 1, length.out = 10))
  xii
}

test_that("view_xifti passes the arguments of one viewer to that viewer only", {
  calls <- viz2_mock_viewers()
  xii <- viz2_both_xifti()
  fname <- file.path(tempdir(), "both")
  out <- suppressMessages(view_xifti(
    xii, fname = fname, crop = FALSE, structural_img_colors = gray(0:9/9),
    NA_color = "red", shadows = .5
  ))
  expect_equal(out, list(surface = "surface", volume = "volume"))
  expect_true(all(c("NA_color", "shadows") %in% names(calls$surface)))
  expect_false(any(c("crop", "structural_img_colors") %in% names(calls$surface)))
  expect_true(all(c("crop", "structural_img_colors") %in% names(calls$volume)))
  expect_false(any(c("NA_color", "shadows") %in% names(calls$volume)))
})

test_that("view_xifti passes the outline arguments to the surface viewer only", {
  calls <- viz2_mock_viewers()
  xii <- viz2_both_xifti()
  out <- suppressMessages(view_xifti(
    xii, fname = file.path(tempdir(), "both"),
    outline = xii > 0, outline_color = "red", outline_width = 2
  ))
  outline_args <- c("outline", "outline_color", "outline_width")
  expect_true(all(outline_args %in% names(calls$surface)))
  expect_false(any(outline_args %in% names(calls$volume)))
})

test_that("view_xifti uses `fname_sub` for the volume plot", {
  calls <- viz2_mock_viewers()
  xii <- viz2_both_xifti()
  fname <- file.path(tempdir(), "sub")
  view_xifti(xii, what = "volume", fname = fname, fname_sub = TRUE)
  expect_true(calls$volume$fname_sub)
  view_xifti(xii, what = "volume", fname = fname)
  expect_false(calls$volume$fname_sub)
  # Always used if both are plotted, so that the file names differ.
  suppressMessages(view_xifti(xii, what = "both", fname = fname))
  expect_true(calls$volume$fname_sub)
})

test_that("view_xifti accepts legend_embed=NULL when plotting both", {
  calls <- viz2_mock_viewers()
  xii <- viz2_both_xifti()
  fname <- file.path(tempdir(), "leg")
  out <- suppressMessages(view_xifti(xii, fname = fname, legend_embed = NULL))
  expect_equal(out, list(surface = "surface", volume = "volume"))
  expect_equal(calls$volume$legend_fname, "[fname]_legend")
  # The volume legend is still only written to a temporary file if the
  # surface legend is saved.
  suppressMessages(view_xifti(xii, fname = fname, legend_embed = FALSE))
  # (On Windows, `tempdir()` uses backslashes but `dirname()` returns slashes.)
  expect_equal(
    normalizePath(dirname(calls$volume$legend_fname), winslash = "/"),
    normalizePath(tempdir(), winslash = "/")
  )
})

test_that("view_xifti_volume plots data which are all `NA`", {
  skip_if_not_installed("png")
  d <- tempfile("viz_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  # Colored pixels: not gray (nor black or white). Only count those at the
  # center of a 9 x 9 block of colored pixels, to ignore the colored fringes of
  # text drawn with ClearType anti-aliasing (the default of the `png` device on
  # Windows), which can be a few pixels wide. The plotted data are blocks tens
  # of pixels wide: about 23,000 pixels of the first plot below pass.
  n_colored <- function(fname, r = 4) {
    im <- png::readPNG(fname)
    m <- abs(im[, , 1] - im[, , 2]) > .1 | abs(im[, , 2] - im[, , 3]) > .1
    rr <- (1 + r):(nrow(m) - r); kk <- (1 + r):(ncol(m) - r)
    keep <- m[rr, kk]
    for (i in -r:r) for (j in -r:r) { keep <- keep & m[rr + i, kk + j] }
    sum(keep)
  }

  # No data at all.
  xii <- viz2_sub_xifti()
  xii$data$subcort[] <- NA
  expect_no_warning(out <- suppressMessages(view_xifti_volume(
    xii, fname = file.path(d, "none.png"), structural_img = NULL
  )))
  expect_equal(basename(out), "none.png")
  expect_true(file.exists(out))
  expect_equal(n_colored(out), 0)
  out <- suppressMessages(view_xifti_volume(xii, fname = file.path(d, "none2.png")))
  expect_true(file.exists(out))

  # No data in one of the columns: no colors there, besides the color bar.
  xii <- viz2_sub_xifti(ncol = 2)
  xii$data$subcort[] <- xii$data$subcort[] + 2 # 1 to 3
  xii$data$subcort[, 2] <- NA
  out <- suppressMessages(view_xifti_volume(
    xii, idx = 1:2, fname = file.path(d, "col"), legend_embed = FALSE,
    zlim = c(0, 3), colors = c("red", "yellow")
  ))
  expect_gt(n_colored(out[1]), 100)
  expect_equal(n_colored(out[2]), 0)
})

# Write `n` PNG images, 100 pixels tall and 200 pixels wide, to `dir`.
viz2_write_imgs <- function(dir, n = 2) {
  fnames <- file.path(dir, paste0("img", seq(n), ".png"))
  for (fname in fnames) { png::writePNG(array(.5, c(100, 200, 3)), fname) }
  fnames
}

test_that("view_comp does not leave a graphics device open", {
  skip_if_not_installed("png")
  skip_if_not_installed("gridExtra")
  d <- tempfile("viz_"); dir.create(d)
  old_wd <- setwd(d)
  on.exit({ setwd(old_wd); unlink(d, recursive = TRUE) })
  grDevices::graphics.off()
  out <- view_comp(viz2_write_imgs(d), title = "Title", fname = "comp.png")
  expect_true(file.exists(out))
  expect_null(grDevices::dev.list())
  expect_false(file.exists("Rplots.pdf"))
})

test_that("view_comp adds the title and legend heights relative to the plots", {
  skip_if_not_installed("png")
  skip_if_not_installed("gridExtra")
  d <- tempfile("viz_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  imgs <- viz2_write_imgs(d, 3)
  # Two plots, one above the other: 200 pixels tall.
  out <- view_comp(
    imgs[1:2], nrow = 2, legend = imgs[3], title = "Title",
    legend_height = .3, title_height = .1, fname = file.path(d, "comp.png")
  )
  expect_equal(dim(png::readPNG(out))[1:2], c(200 * (1 + .3 + .1), 200))
})

test_that("view_comp sizes a PDF file like the PNG file", {
  skip_if_not_installed("png")
  skip_if_not_installed("gridExtra")
  d <- tempfile("viz_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  out <- view_comp(viz2_write_imgs(d), nrow = 2, fname = file.path(d, "comp.pdf"))
  # The PDF page size is in points: 72 per inch. The plots are 200 by 200 pixels.
  pdf_lines <- suppressWarnings(readLines(out, warn = FALSE, encoding = "bytes"))
  media_box <- grep("/MediaBox", pdf_lines, fixed = TRUE, useBytes = TRUE, value = TRUE)
  expect_match(media_box, "/MediaBox [0 0 200 200]", fixed = TRUE, useBytes = TRUE)
})

test_that("expand_color_pal returns the requested number of colors", {
  pals <- list(
    # Very unevenly spaced.
    data.frame(color = c("red", "blue", "green"), value = c(0, .001, 1)),
    data.frame(color = c("red", "blue", "green", "black"), value = c(0, .9, .95, 1)),
    # Duplicate value.
    data.frame(color = c("red", "blue", "green"), value = c(0, 0, 1)),
    make_color_pal(color_mode = "diverging", zlim = c(-1, .9, 1))
  )
  for (pal in pals) {
    for (n in c(nrow(pal) + 1, 5, 20, 21, 100, 255, 1000)) {
      expect_no_warning(x <- expand_color_pal(pal, n))
      expect_equal(nrow(x), max(n, nrow(pal)))
      expect_false(is.unsorted(x$value))
      expect_equal(range(x$value), range(pal$value))
    }
  }
  # A color at a duplicate value is kept: the palette changes abruptly there.
  pal <- expand_color_pal(make_color_pal(c("black", "red", "yellow"), "sequential", zlim = c(0, 0, 1)))
  expect_equal(nrow(pal), 255)
  expect_equal(use_color_pal(c(-1, 0, 1), pal), c("#000000", "#FF0000", "yellow"))
})

test_that("expand_color_pal sorts a palette whose values are not ascending", {
  pal <- data.frame(color = c("#FF0000", "#00FF00", "#0000FF"), value = c(0, 1, 2))
  expected <- expand_color_pal(pal, 9)
  # Descending, and unsorted.
  for (ii in list(c(3, 2, 1), c(2, 3, 1))) {
    expect_equal(expand_color_pal(pal[ii, ], 9), expected)
    expect_equal(expand_color_pal(pal[ii, ], 3), pal, ignore_attr = TRUE)
  }
})

test_that("use_color_pal accepts a palette whose values are not ascending", {
  pal <- data.frame(color = c("red", "green", "blue"), value = c(0, 1, 2))
  x <- c(-5, 0, .4, .6, 1, 1.7, 2, 9, NA)
  for (ii in list(c(3, 2, 1), c(2, 3, 1))) {
    expect_equal(use_color_pal(x, pal[ii, ]), use_color_pal(x, pal))
    # The indices are of the rows of the palette provided.
    idx <- use_color_pal(x, pal[ii, ], indices = TRUE)
    expect_equal(
      c("white", pal$color[ii])[idx + 1], use_color_pal(x, pal)
    )
  }
})

test_that("make_color_pal handles diverging palettes with one color or a bad `zlim`", {
  # One color: at the midpoint. (Formerly four rows, one with an `NA` value.)
  expect_equal(
    make_color_pal("blue", color_mode = "diverging", zlim = c(-1, 3)),
    data.frame(color = "blue", value = 1)
  )
  expect_equal(
    make_color_pal(c("blue", "white", "red"), color_mode = "diverging", zlim = c(-1, 0, 3)),
    data.frame(color = c("blue", "white", "red"), value = c(-1, 0, 3))
  )
  # `zlim` of the wrong length. (Formerly "object 'min_val' not found".)
  expect_error(
    make_color_pal(
      c("blue", "white", "red", "black", "green"),
      color_mode = "diverging", zlim = c(-1, 0, 1, 2)
    ),
    "requires `zlim` to be length 2"
  )
})

test_that("the directory of `fname` must be a directory", {
  not_a_dir <- tempfile("viz_")
  file.create(not_a_dir)
  on.exit(unlink(not_a_dir))
  expect_error(
    suppressMessages(view_xifti_volume(
      viz2_sub_xifti(), fname = file.path(not_a_dir, "vol.png"),
      structural_img = NULL
    )),
    "directories for `fname` do not exist"
  )
})

test_that("view_xifti_volume warnings name the arguments of the user", {
  d <- tempfile("viz_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  xii <- viz2_sub_xifti()
  expect_warning(
    suppressMessages(view_xifti_volume(
      xii, fname = file.path(d, "a.png"), n_slices = c(2, 3), structural_img = NULL
    )),
    "first entry of `n_slices`"
  )
  skip_if_not_installed("png")
  skip_if_not_installed("gridExtra")
  xii$data$subcort[] <- NA
  expect_warning(
    suppressMessages(view_xifti_volume(
      xii, fname = file.path(d, "b.png"), together = "leg", structural_img = NULL
    )),
    "`together` includes `\"leg\"`", fixed = TRUE
  )
})
