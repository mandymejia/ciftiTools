# `impute_xifti(subcortical_merged=FALSE)`: do not impute across the
#   subcortical structure boundaries.

# A line of voxels. `labs` are the subcortical label keys: 5 is the left
#   amygdala, 6 the right amygdala, and 10 the left cerebellum.
imp_line_xii <- function(vals, labs) {
  vals <- as.matrix(vals)
  as.xifti(
    subcortVol = vals, subcortLabs = labs,
    subcortMask = array(TRUE, dim = c(nrow(vals), 1, 1))
  )
}

# A small volume with three structures: two interleaved, and one at an edge.
imp_vol_xii <- function() {
  set.seed(42)
  smask <- array(TRUE, dim = c(4, 3, 2))
  smask[1, 1, 1] <- FALSE
  smask[4, 3, 2] <- FALSE
  nV <- sum(smask)
  xyz <- which(smask, arr.ind = TRUE)
  labs <- ifelse(xyz[, 1] <= 2, 5, 6)
  labs[xyz[, 3] == 2 & xyz[, 2] == 3] <- 10
  svol <- matrix(round(rnorm(nV * 3), 3), ncol = 3)
  svol[sample(nV, 8), 1] <- NA
  svol[sample(nV, 12), 2] <- NA
  svol[c(1, 2, 3, 7), 3] <- NA
  list(svol = svol, labs = labs, smask = smask)
}

imp_octa <- function(hemi) {
  structure(list(
    vertices = rbind(c(1,0,0), c(-1,0,0), c(0,1,0), c(0,-1,0), c(0,0,1), c(0,0,-1)),
    faces = rbind(
      c(1,3,5), c(3,2,5), c(2,4,5), c(4,1,5), c(3,1,6), c(2,3,6), c(4,2,6), c(1,4,6)
    ),
    hemisphere = hemi
  ), class = "surf")
}

imp_methods <- c("laplacian", "layerwise")

test_that("impute_xifti imputes across the structures by default, as before", {
  skip_if_not_installed("Matrix")
  expect_true(formals(impute_xifti)$subcortical_merged)

  # The values are from before `subcortical_merged` was added.
  x <- imp_line_xii(c(2, NA, NA, 100, 100), c(5, 5, 5, 6, 6))
  out <- impute_xifti(x, method = "laplacian")
  expect_equal(c(out$data$subcort), c(2, 2 + 98/3, 2 + 196/3, 100, 100))
  out <- impute_xifti(x, method = "layerwise", smooth = FALSE)
  expect_equal(c(out$data$subcort), c(2, 2, 100, 100, 100))
  x <- imp_line_xii(c(NA, NA, 8, 8), c(5, 5, 6, 6))
  for (method in imp_methods) {
    out <- impute_xifti(x, method = method, smooth = FALSE)
    expect_equal(c(out$data$subcort), rep(8, 4))
  }

  v <- imp_vol_xii()
  x <- as.xifti(subcortVol = v$svol, subcortLabs = v$labs, subcortMask = v$smask)
  out <- impute_xifti(x, method = "laplacian")$data$subcort
  expect_equal(
    out[is.na(v$svol[, 1]), 1],
    c(0.06527723, 0.43289109, -0.26782178, 1.32366667, 0.7245, 0.32794059,
      -0.75651485, 0.989),
    tolerance = 1e-7
  )
  out <- impute_xifti(x, method = "layerwise", smooth = FALSE)$data$subcort
  expect_equal(
    out[is.na(v$svol[, 1]), 1],
    c(-0.565, 0.789, -0.443, 1.323667, 0.7245, 1.0015, -1.118, 0.989),
    tolerance = 1e-6
  )

  # The default, and `subcortical_merged=TRUE`, are the same.
  xc <- as.xifti(
    cortexL = v$svol[1:6, ], cortexR = v$svol[7:12, ],
    surfL = imp_octa("left"), surfR = imp_octa("right"),
    subcortVol = v$svol, subcortLabs = v$labs, subcortMask = v$smask,
    mwall_values = NULL
  )
  vmask <- seq(nrow(xc)) %% 3 == 0
  for (method in imp_methods) {
    for (xx in list(x, xc)) {
      expect_identical(
        impute_xifti(xx, method = method, smooth = FALSE),
        impute_xifti(xx, method = method, smooth = FALSE, subcortical_merged = TRUE)
      )
    }
    expect_identical(
      impute_xifti(xc, mask = vmask, method = method, smooth = FALSE),
      impute_xifti(
        xc, mask = vmask, method = method, smooth = FALSE, subcortical_merged = TRUE
      )
    )
  }
})

test_that("impute_xifti checks subcortical_merged", {
  x <- imp_line_xii(c(2, NA, 6), c(5, 5, 5))
  expect_error(impute_xifti(x, method = "layerwise", smooth = FALSE, subcortical_merged = NA))
  expect_error(impute_xifti(x, method = "layerwise", smooth = FALSE, subcortical_merged = "no"))
  expect_error(
    impute_xifti(x, method = "layerwise", smooth = FALSE, subcortical_merged = c(TRUE, FALSE))
  )
})

test_that("subcortical_merged=FALSE does not impute from another structure", {
  skip_if_not_installed("Matrix")

  # The only values are in another structure: not imputed.
  x <- imp_line_xii(c(NA, NA, 8, 8), c(5, 5, 6, 6))
  for (method in imp_methods) {
    out <- impute_xifti(x, method = method, smooth = FALSE, subcortical_merged = FALSE)
    expect_true(all(is.nan(out$data$subcort[1:2])))
    expect_equal(out$data$subcort[3:4], c(8, 8))
  }
  # The same, with a value which is not `NaN` for an empty vector.
  out <- impute_xifti(
    x, method = "layerwise", smooth = FALSE, subcortical_merged = FALSE,
    layerwise_FUN = function(x){ if (length(x) < 1) { NA } else { max(x) } }
  )
  expect_equal(c(out$data$subcort), c(NA, NA, 8, 8))

  # The two hemispheres of a structure have different labels.
  x <- imp_line_xii(c(1, NA, NA, 9), c(5, 5, 6, 6))
  for (method in imp_methods) {
    out <- impute_xifti(x, method = method, smooth = FALSE, subcortical_merged = FALSE)
    expect_equal(c(out$data$subcort), c(1, 1, 9, 9))
  }

  # There are values in both the same and another structure: only the former
  #   are used, including for the voxel which only borders the latter.
  x <- imp_line_xii(c(2, NA, NA, 100, 100), c(5, 5, 5, 6, 6))
  for (method in imp_methods) {
    out <- impute_xifti(x, method = method, smooth = FALSE, subcortical_merged = FALSE)
    expect_equal(c(out$data$subcort), c(2, 2, 2, 100, 100))
  }
  x <- imp_line_xii(c(2, 6, NA, 100, 100), c(5, 5, 5, 6, 6))
  for (method in imp_methods) {
    out <- impute_xifti(x, method = method, smooth = FALSE, subcortical_merged = FALSE)
    expect_equal(c(out$data$subcort), c(2, 6, 6, 100, 100))
    out <- impute_xifti(x, method = method, smooth = FALSE)
    expect_equal(c(out$data$subcort), c(2, 6, 53, 100, 100))
  }
  # A structure between two parts of another structure does not connect them.
  x <- imp_line_xii(c(4, NA, 50, NA, 8), c(5, 5, 6, 5, 5))
  for (method in imp_methods) {
    out <- impute_xifti(x, method = method, smooth = FALSE, subcortical_merged = FALSE)
    expect_equal(c(out$data$subcort), c(4, 4, 50, 8, 8))
  }

  # With a mask. The `NA` value which is not in the mask is not imputed, and
  #   is not imputed from.
  x <- imp_line_xii(c(2, 6, 7, 100, NA, 30), c(5, 5, 5, 6, 6, 6))
  vmask <- c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE)
  for (method in imp_methods) {
    out <- impute_xifti(
      x, mask = vmask, method = method, smooth = FALSE, subcortical_merged = FALSE
    )
    expect_equal(c(out$data$subcort), c(2, 6, 6, NaN, NA, 30))
    expect_true(is.nan(out$data$subcort[4]))
  }

  # In a volume, the values imputed in a structure do not depend on the values
  #   in the other structures.
  v <- imp_vol_xii()
  x <- as.xifti(subcortVol = v$svol, subcortLabs = v$labs, subcortMask = v$smask)
  for (method in imp_methods) {
    out <- impute_xifti(x, method = method, smooth = FALSE, subcortical_merged = FALSE)
    out_merged <- impute_xifti(x, method = method, smooth = FALSE)
    # Only the imputed values change, and some do change.
    expect_identical(out$data$subcort[!is.na(v$svol)], v$svol[!is.na(v$svol)])
    expect_false(isTRUE(all.equal(out$data$subcort, out_merged$data$subcort)))
    for (lab in unique(v$labs)) {
      svol2 <- v$svol
      svol2[v$labs != lab, ] <- svol2[v$labs != lab, ] * 7 + 1000
      x2 <- as.xifti(subcortVol = svol2, subcortLabs = v$labs, subcortMask = v$smask)
      out2 <- impute_xifti(x2, method = method, smooth = FALSE, subcortical_merged = FALSE)
      expect_equal(
        out2$data$subcort[v$labs == lab, ], out$data$subcort[v$labs == lab, ]
      )
      # Each imputed value is within the range of the values of its structure.
      for (cc in seq(ncol(v$svol))) {
        imputed <- out$data$subcort[v$labs == lab & is.na(v$svol[, cc]), cc]
        from <- range(v$svol[v$labs == lab, cc], na.rm = TRUE)
        expect_true(all(is.nan(imputed) | (imputed >= from[1] & imputed <= from[2])))
      }
      # (By default, they do depend on the values in the other structures.)
      if (lab == 5) {
        out2_merged <- impute_xifti(x2, method = method, smooth = FALSE)
        expect_false(isTRUE(all.equal(
          out2_merged$data$subcort[v$labs == lab, ],
          out_merged$data$subcort[v$labs == lab, ]
        )))
      }
    }
  }
})

test_that("subcortical_merged=FALSE works for multiple columns", {
  skip_if_not_installed("Matrix")
  # Each column has different locations to impute.
  vals <- cbind(
    c(2, NA, NA, 100, 100),
    c(NA, 3, NA, NA, 40),
    c(NA, NA, NA, 7, NA),
    c(1, 2, 3, 4, 5)
  )
  x <- imp_line_xii(vals, c(5, 5, 5, 6, 6))
  expect_equal(ncol(x), 4)
  for (method in imp_methods) {
    out <- impute_xifti(x, method = method, smooth = FALSE, subcortical_merged = FALSE)
    expect_equal(out$data$subcort[, 1], c(2, 2, 2, 100, 100))
    expect_equal(out$data$subcort[, 2], c(3, 3, 3, 40, 40))
    expect_equal(out$data$subcort[, 3], c(NaN, NaN, NaN, 7, 7))
    expect_equal(out$data$subcort[, 4], c(1, 2, 3, 4, 5))
    # Each column is imputed like it is on its own.
    for (cc in seq(ncol(x))) {
      out_cc <- impute_xifti(
        select_xifti(x, cc), method = method, smooth = FALSE, subcortical_merged = FALSE
      )
      expect_equal(out_cc$data$subcort[, 1], out$data$subcort[, cc])
    }
  }
})

test_that("subcortical_merged=FALSE works for label data", {
  # The most common value. The larger value, for a tie.
  mode_FUN <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) < 1) { return(NA) }
    tab <- table(x)
    max(as.numeric(names(tab)[tab == max(tab)]))
  }
  vals <- cbind(c(1, 1, NA, 3, 3, 3), c(2, NA, NA, NA, 3, 1))
  x <- convert_to_dlabel(imp_line_xii(vals, c(5, 5, 5, 6, 6, 6)), nsig = 3)
  expect_equal(x$meta$cifti$intent, 3007)
  keys <- unique(x$meta$cifti$labels[[1]]$Key)

  expect_warning(
    out <- impute_xifti(
      x, method = "layerwise", layerwise_FUN = mode_FUN, smooth = FALSE,
      subcortical_merged = FALSE
    ),
    "label data"
  )
  # The keys from `convert_to_dlabel` are the values minus one, here.
  expect_equal(sort(keys), c(0, 1, 2))
  expect_equal(out$data$subcort[, 1], c(1, 1, 1, 3, 3, 3) - 1)
  expect_equal(out$data$subcort[, 2], c(2, 2, 2, 3, 3, 1) - 1)
  expect_true(all(out$data$subcort %in% keys))
  expect_identical(out$meta, x$meta)

  # By default, the label of the other structure is used.
  out <- suppressWarnings(impute_xifti(
    x, method = "layerwise", layerwise_FUN = mode_FUN, smooth = FALSE
  ))
  expect_equal(out$data$subcort[, 1], c(1, 1, 3, 3, 3, 3) - 1)
  expect_equal(out$data$subcort[, 2], c(2, 2, 3, 3, 3, 1) - 1)
})

test_that("subcortical_merged does not affect the cortex", {
  skip_if_not_installed("Matrix")
  set.seed(7)
  cl <- matrix(round(rnorm(18), 3), ncol = 3)
  cl[c(1, 3), 1] <- NA
  cl[2, 2] <- NA
  cr <- matrix(round(rnorm(18), 3), ncol = 3)
  cr[c(4, 5, 6), 1] <- NA
  cr[1, 3] <- NA
  # All `NA`: there is nothing in the right cortex to impute from.
  cr[, 2] <- NA

  # Only the cortex.
  x <- as.xifti(
    cortexL = cl, cortexR = cr, surfL = imp_octa("left"), surfR = imp_octa("right"),
    mwall_values = NULL
  )
  for (method in imp_methods) {
    out <- impute_xifti(x, method = method, smooth = FALSE, subcortical_merged = FALSE)
    expect_identical(out, impute_xifti(x, method = method, smooth = FALSE))
    expect_false(anyNA(out$data$cortex_left))
    # A hemisphere is not imputed from the other one.
    expect_true(all(is.na(out$data$cortex_right[, 2])))
    expect_false(anyNA(out$data$cortex_right[, -2]))
  }

  # With a medial wall, which is not imputed from.
  xm <- as.xifti(
    cortexL = cl[-6, ], cortexL_mwall = c(rep(TRUE, 5), FALSE),
    surfL = imp_octa("left"), mwall_values = NULL
  )
  for (method in imp_methods) {
    out <- impute_xifti(xm, method = method, smooth = FALSE, subcortical_merged = FALSE)
    expect_identical(out, impute_xifti(xm, method = method, smooth = FALSE))
    expect_equal(dim(out$data$cortex_left), c(5, 3))
    expect_identical(out$meta$cortex$medial_wall_mask$left, c(rep(TRUE, 5), FALSE))
  }

  # With the subcortex too: the cortex is the same, and the subcortex is not
  #   imputed from the cortex.
  v <- imp_vol_xii()
  v$svol[v$labs == 10, 2] <- NA
  xc <- as.xifti(
    cortexL = cl, cortexR = cr, surfL = imp_octa("left"), surfR = imp_octa("right"),
    subcortVol = v$svol, subcortLabs = v$labs, subcortMask = v$smask,
    mwall_values = NULL
  )
  xs <- as.xifti(subcortVol = v$svol, subcortLabs = v$labs, subcortMask = v$smask)
  for (method in imp_methods) {
    out <- impute_xifti(xc, method = method, smooth = FALSE, subcortical_merged = FALSE)
    out_merged <- impute_xifti(xc, method = method, smooth = FALSE)
    expect_identical(out$data$cortex_left, out_merged$data$cortex_left)
    expect_identical(out$data$cortex_right, out_merged$data$cortex_right)
    expect_identical(
      out$data$subcort,
      impute_xifti(xs, method = method, smooth = FALSE, subcortical_merged = FALSE)$data$subcort
    )
    expect_true(all(is.nan(out$data$subcort[v$labs == 10, 2])))
    expect_false(anyNA(out_merged$data$subcort))
  }
})

test_that("subcortical_merged=FALSE works with the smoothing", {
  check_wb()
  skip_if_not_installed("Matrix")
  x <- read_cifti(
    ciftiTools.files()$cifti["dscalar_ones"], brainstructures = "all",
    surfL_fname = ciftiTools.files()$surf["left"],
    surfR_fname = ciftiTools.files()$surf["right"]
  )
  set.seed(3)
  dat <- matrix(rnorm(nrow(x)), ncol = 1)
  dat[sample(nrow(x), 4000), 1] <- NA
  labs <- x$meta$subcort$labels
  # Make each structure differ, and remove all the values of one structure.
  dat[-seq(nrow(x) - length(labs)), 1] <- dat[-seq(nrow(x) - length(labs)), 1] +
    as.numeric(labs) * 100
  x <- newdata_xifti(x, dat)
  x$data$subcort[labs == "Accumbens-L", 1] <- NA
  dat <- as.matrix(x)

  for (smooth in c(FALSE, TRUE)) {
    out <- impute_xifti(x, method = "layerwise", smooth = smooth, subcortical_merged = FALSE)
    # Only the `NA` values change.
    expect_identical(as.matrix(out)[!is.na(dat)], dat[!is.na(dat)])
    expect_identical(out$meta, x$meta)
    out <- out$data$subcort[, 1]
    # A structure without any value is not imputed.
    expect_true(all(is.na(out[labs == "Accumbens-L"])))
    # The values are from the same structure.
    imputed <- is.na(x$data$subcort[, 1]) & !is.na(out)
    expect_gt(sum(imputed), 1000)
    expect_true(all(abs(out[imputed] - as.numeric(labs[imputed]) * 100) < 10))
  }
  # By default, the structure without any value is imputed.
  out <- impute_xifti(x, method = "layerwise", smooth = FALSE)$data$subcort[, 1]
  expect_false(anyNA(out[labs == "Accumbens-L"]))
  out <- impute_xifti(x, method = "laplacian", subcortical_merged = FALSE)$data$subcort[, 1]
  expect_true(all(is.nan(out[labs == "Accumbens-L"])))
  imputed <- is.na(x$data$subcort[, 1]) & !is.na(out)
  expect_true(all(abs(out[imputed] - as.numeric(labs[imputed]) * 100) < 10))
})
