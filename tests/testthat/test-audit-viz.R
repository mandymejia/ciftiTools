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

# Counts of the red, green, blue and yellow pixels in a PNG file.
viz_png_colors <- function(fname, rows = c(0, 1), cols = c(0, 1)) {
  im <- png::readPNG(fname)
  # Optionally, only look at part of the image (fractions from the top left).
  im <- im[
    seq(max(1, round(rows[1] * nrow(im))), round(rows[2] * nrow(im))),
    seq(max(1, round(cols[1] * ncol(im))), round(cols[2] * ncol(im))), ,
    drop = FALSE
  ]
  r <- im[, , 1] > .8; g <- im[, , 2] > .8; b <- im[, , 3] > .8
  lo <- function(k) im[, , k] < .2
  c(
    red = sum(r & lo(2) & lo(3)), green = sum(lo(1) & g & lo(3)),
    blue = sum(lo(1) & lo(2) & b), yellow = sum(r & g & lo(3))
  )
}

# A label table with the colors red, green, blue and yellow.
viz_label_table <- function(keys, names = paste0("key", keys)) {
  data.frame(
    Key = keys, Red = c(1, 0, 0, 1), Green = c(0, 1, 0, 1), Blue = c(0, 0, 1, 0),
    Alpha = 1, row.names = names
  )
}

test_that("dlabel colors follow the keys of the label table", {
  # Surface: keys which are not sorted, nor contiguous.
  labs <- viz_label_table(c(2, 0, 7, 3))
  meta <- list(cifti = list(intent = 3007, labels = list(a = labs)))
  vals <- list(left = matrix(c(0, 2, 3, 7, 7, NA), ncol = 1), right = NULL)
  x <- view_xifti_surface.color(
    "left", vals, 1, NULL, "qualitative", NULL, NULL, meta, NULL, NULL
  )
  expect_equal(
    c(NA, x$pal$color)[x$color_vals$left[, 1] + 1],
    c("#00FF00FF", "#FF0000FF", "#FFFF00FF", "#0000FFFF", "#0000FFFF", NA)
  )

  # Volume: the colors are evenly spaced, but these keys are not.
  skip_if_not_installed("png")
  xii <- viz_sub_xifti(c(10, 1)) # large blob: 10. small blob: 1.
  xii$data$subcort[seq(300), ] <- 11
  xii$meta$cifti$intent <- 3007
  xii$meta$cifti$names <- NULL
  xii$meta$cifti$labels <- list(lab = viz_label_table(c(11, 2, 10, 1)))
  expect_true(is.xifti(xii, messages = FALSE))
  fname <- tempfile(fileext = ".png")
  on.exit(unlink(fname))
  suppressMessages(view_xifti_volume(
    xii, fname = fname, structural_img = NULL, legend_fname = FALSE
  ))
  n_px <- viz_png_colors(fname)
  expect_gt(n_px[["blue"]], 1000)   # key 10
  expect_gt(n_px[["red"]], 100)     # key 11
  expect_gt(n_px[["yellow"]], 100)  # key 1
  expect_equal(n_px[["green"]], 0)  # key 2 (not in the data)
})

test_that("`colors` for dlabel data gives one color per label, matching the legend", {
  labs <- viz_label_table(c(0, 1, 2, 3))
  meta <- list(cifti = list(intent = 3007, labels = list(a = labs)))
  # Only some of the labels are in the data.
  vals <- list(left = matrix(c(2, 3, 3, NA), ncol = 1), right = NULL)
  my_colors <- c("#111111", "#222222", "#333333", "#444444")
  x <- view_xifti_surface.color(
    "left", vals, 1, my_colors, "qualitative", NULL, NULL, meta, NULL, NULL
  )
  # The legend pairs row i of the palette with label i.
  expect_equal(as.character(x$pal_base$color), my_colors)
  expect_equal(
    c(NA, as.character(x$pal$color))[x$color_vals$left[, 1] + 1],
    c("#333333", "#444444", "#444444", NA)
  )
  # So that `legend_alllevels` works, as when using the label table colors.
  expect_null(x$unique_vals)
})

test_that("an embedded color bar is drawn for qualitative data", {
  skip_if_not_installed("png")
  xii <- viz_sub_xifti(c(2, 3))
  xii$meta$cifti$intent <- 3007
  xii$meta$cifti$names <- NULL
  xii$meta$cifti$labels <- list(lab = viz_label_table(c(0, 1, 2, 3)))
  fname <- tempfile(fileext = ".png")
  on.exit(unlink(fname))
  suppressMessages(expect_warning(
    view_xifti_volume(xii, fname = fname, legend_embed = TRUE, structural_img = NULL),
    "Embedding a color bar"
  ))
  # The color bar is at the bottom center, and has every color in the table.
  n_px <- viz_png_colors(fname, rows = c(.9, .96), cols = c(.4, .6))
  expect_true(all(n_px > 50))
})

test_that("the values of a `colors` data.frame set the color limits", {
  pal <- data.frame(color = c("blue", "white", "red"), value = c(-100, 0, 100))

  # Surface. Also, the values do not need to be sorted.
  vals <- list(left = matrix(c(-100, -50, 0, 100), ncol = 1), right = NULL)
  for (pal_ii in list(pal, pal[c(3, 1, 2), ])) {
    x <- view_xifti_surface.color(
      "left", vals, 1, pal_ii, "diverging", NULL, NULL, list(), NULL, NULL
    )
    cols <- as.character(x$pal$color)[x$color_vals$left[, 1]]
    expect_equal(
      unname(grDevices::col2rgb(cols[c(1, 3, 4)])),
      unname(grDevices::col2rgb(c("blue", "white", "red")))
    )
  }

  # Volume: data between -1 and 1 should be nearly white, not saturated.
  skip_if_not_installed("png")
  xii <- viz_sub_xifti()
  fname <- tempfile(fileext = ".png")
  on.exit(unlink(fname))
  suppressMessages(view_xifti_volume(
    xii, colors = pal, fname = fname, structural_img = NULL, legend_embed = FALSE,
    legend_fname = FALSE
  ))
  n_px <- viz_png_colors(fname)
  expect_equal(n_px[["red"]], 0)
  expect_equal(n_px[["blue"]], 0)
})

test_that("only real file extensions are stripped from `fname`", {
  d <- tempfile("viz_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  out <- suppressMessages(view_xifti_volume(
    viz_sub_xifti(), fname = file.path(d, "figpng"), structural_img = NULL
  ))
  expect_equal(basename(out[1]), "figpng.png")
  expect_true(file.exists(out[1]))
})

test_that("view_xifti_surface accepts view=NULL and draws borders", {
  skip_if_not_installed("rmarkdown")
  xii <- load_parc()
  # The color legend is printed: don't let it make "Rplots.pdf".
  grDevices::pdf(NULL); on.exit(grDevices::dev.off(), add = TRUE)
  w <- suppressWarnings(suppressMessages(
    view_xifti_surface(xii, view = NULL, borders = "black", widget = TRUE)
  ))
  expect_false(is.null(w))
})

test_that("view_xifti_volume writes the legend for qualitative data", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("ggpubr")
  xii <- viz_sub_xifti(c(2, 3))
  xii$meta$cifti$intent <- 3007
  xii$meta$cifti$names <- NULL
  xii$meta$cifti$labels <- list(lab = viz_label_table(c(0, 1, 2, 3)))
  d <- tempfile("viz_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  out <- suppressWarnings(suppressMessages(view_xifti_volume(
    xii, fname = file.path(d, "lab.png"), structural_img = NULL
  )))
  expect_length(out, 2)
  expect_true(all(file.exists(out)))
})

test_that("the separately saved volume color bar has a white background", {
  skip_if_not_installed("png")
  d <- tempfile("viz_"); dir.create(d)
  on.exit(unlink(d, recursive = TRUE))
  out <- suppressMessages(view_xifti_volume(
    viz_sub_xifti(), fname = file.path(d, "cbar.png"), legend_embed = FALSE,
    structural_img = NULL
  ))
  expect_length(out, 2)
  img <- png::readPNG(out[2])
  expect_equal(img[1, 1, 1:3], c(1, 1, 1))
  # But in a composite figure it has the background color of the figure.
  out <- suppressMessages(view_xifti_volume(
    viz_sub_xifti(), fname = file.path(d, "tog.png"), together = "leg",
    structural_img = NULL
  ))
  img <- png::readPNG(out[1])
  expect_equal(img[nrow(img), 1, 1:3], c(0, 0, 0))
  expect_lt(mean(img[seq(floor(nrow(img) * .85), nrow(img)), , 1:3] == 1), .2)
})

test_that("making a color legend does not leave an Rplots.pdf", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("ggpubr")
  xii <- viz_sub_xifti(c(2, 3))
  xii$meta$cifti$intent <- 3007
  xii$meta$cifti$names <- NULL
  xii$meta$cifti$labels <- list(lab = viz_label_table(c(0, 1, 2, 3)))
  d <- tempfile("viz_"); dir.create(d)
  old_wd <- setwd(d)
  on.exit({ setwd(old_wd); unlink(d, recursive = TRUE) })
  # Fail if a default graphics device gets opened.
  grDevices::graphics.off()
  old_opt <- options(device = function(...) stop("A default graphics device was opened."))
  on.exit(options(old_opt), add = TRUE)
  out <- suppressWarnings(suppressMessages(view_xifti_volume(
    xii, fname = "lab.png", structural_img = NULL
  )))
  expect_false(file.exists("Rplots.pdf"))
})
