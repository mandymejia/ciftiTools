# Tests for internal functions which are not (yet) used or exported:
# `crop_vol`, `uncrop_vol`, `vox_locations`, `merge_kwargs`, and
# `mask_with_boundary_surf`.

test_that("crop_vol crops to the bounding box of the non-empty voxels", {
  x <- array(0, dim=c(5, 6, 7))
  x[2:3, 3:5, 4:5] <- seq(12)
  out <- crop_vol(x)
  expect_equal(out$data, array(seq(12), dim=c(2, 3, 2)))
  expect_equal(
    out$padding,
    matrix(c(1, 2, 3, 2, 1, 2), ncol=2, dimnames=list(c("i", "j", "k"), NULL))
  )

  # Logical arrays stay logical.
  out <- crop_vol(x > 0)
  expect_equal(out$data, array(TRUE, dim=c(2, 3, 2)))

  # `NA` is empty too.
  x2 <- x; x2[x2 == 0] <- NA
  expect_equal(crop_vol(x2), crop_vol(x))
})

test_that("crop_vol keeps three dimensions", {
  # A single voxel.
  x <- array(0, dim=c(5, 6, 7))
  x[2, 3, 4] <- 9
  out <- crop_vol(x)
  expect_equal(out$data, array(9, dim=c(1, 1, 1)))
  expect_equal(unname(out$padding), cbind(c(1, 2, 3), c(3, 3, 3)))

  # A single slice.
  x <- array(0, dim=c(5, 6, 7))
  x[2:3, 3:5, 4] <- 1
  expect_equal(dim(crop_vol(x)$data), c(2, 3, 1))
})

test_that("crop_vol handles data at the edges of the array", {
  # Touching some of the edges.
  x <- array(0, dim=c(5, 6, 7))
  x[1:5, 1, 7] <- 1
  out <- crop_vol(x)
  expect_equal(dim(out$data), c(5, 1, 1))
  expect_equal(unname(out$padding), cbind(c(0, 0, 6), c(0, 5, 0)))

  # Nothing to crop.
  x <- array(1, dim=c(2, 3, 4))
  out <- crop_vol(x)
  expect_equal(out$data, x)
  expect_equal(unname(out$padding), matrix(0, nrow=3, ncol=2))
})

test_that("crop_vol only removes slices which are empty", {
  # Values which sum to zero are not empty.
  x <- array(0, dim=c(4, 4, 4))
  x[2, 2, 2] <- 1; x[2, 3, 2] <- -1; x[3, 3, 3] <- 2
  out <- crop_vol(x)
  expect_equal(out$data, x[2:3, 2:3, 2:3])
  expect_equal(unname(out$padding), cbind(c(1, 1, 1), c(1, 1, 1)))

  # Empty slices between non-empty slices are kept.
  x <- array(0, dim=c(6, 4, 4))
  x[2, 2, 2] <- 1; x[5, 2, 2] <- 1
  out <- crop_vol(x)
  expect_equal(out$data, x[2:5, 2, 2, drop=FALSE])
  expect_equal(unname(out$padding), cbind(c(1, 1, 1), c(1, 2, 2)))
})

test_that("crop_vol crops the spatial dimensions of a 4D array", {
  x <- array(0, dim=c(4, 5, 6, 3))
  x[2, 2, 3, 1] <- 1
  x[3, 2, 3, 2] <- 2
  out <- crop_vol(x)
  expect_equal(out$data, x[2:3, 2, 3, , drop=FALSE])
  expect_equal(dim(out$data), c(2, 1, 1, 3))
  expect_equal(
    out$padding,
    matrix(c(1, 1, 2, 1, 3, 3), ncol=2, dimnames=list(c("i", "j", "k"), NULL))
  )
})

test_that("crop_vol rejects empty arrays and other inputs", {
  expect_error(crop_vol(array(0, dim=c(3, 3, 3))), "The array is empty")
  expect_error(crop_vol(array(FALSE, dim=c(3, 3, 3))), "The array is empty")
  expect_error(crop_vol(array(NA, dim=c(3, 3, 3))), "The array is empty")
  expect_error(crop_vol(matrix(1, 2, 2)), "3D or 4D")
  expect_error(crop_vol(seq(3)), "3D or 4D")
  expect_error(crop_vol(array("a", dim=c(2, 2, 2))), "numeric or logical")
})

test_that("uncrop_vol and pad_vol undo crop_vol", {
  set.seed(0)
  x <- array(0, dim=c(7, 8, 9))
  x[3:5, 2:8, 4] <- rnorm(21)
  x1 <- array(0, dim=c(7, 8, 9)); x1[7, 1, 5] <- 1
  x4 <- array(0, dim=c(4, 5, 6, 3)); x4[2:3, 2, 3:6, 2:3] <- rnorm(16)
  for (vol in list(x, x > 0, x1, array(1, dim=c(2, 2, 2)), x4)) {
    fill <- if (is.logical(vol)) { FALSE } else { 0 }
    cropped <- crop_vol(vol)
    expect_identical(uncrop_vol(cropped$data, cropped$padding, fill=fill), vol)
    expect_identical(pad_vol(cropped$data, cropped$padding, fill=fill), vol)
    # And cropping the padded array gives the same crop.
    expect_identical(crop_vol(pad_vol(cropped$data, cropped$padding, fill=fill)), cropped)
  }

  # With the default fill, the padding is `NA`.
  cropped <- crop_vol(x)
  y <- uncrop_vol(cropped$data, cropped$padding)
  expect_equal(dim(y), dim(x))
  expect_identical(y[3:5, 2:8, 4], x[3:5, 2:8, 4])
  expect_equal(sum(is.na(y)), length(x) - 21)
})

test_that("pad_vol pads each side of each dimension as asked", {
  x <- array(seq(24), dim=c(2, 3, 4))
  padding <- cbind(c(1, 0, 2), c(0, 3, 1))
  y <- pad_vol(x, padding, fill=-1)
  expect_equal(dim(y), c(3, 6, 7))
  expect_identical(y[2:3, 1:3, 3:6], array(as.numeric(seq(24)), dim=c(2, 3, 4)))
  expect_equal(sum(y == -1), 3*6*7 - 24)
  expect_equal(uncrop_vol(x, padding, fill=-1), y)

  # No padding.
  expect_equal(pad_vol(x, matrix(0, nrow=3, ncol=2)), x)

  # 4D: the fourth dimension is not padded.
  x4 <- array(seq(48), dim=c(2, 3, 4, 2))
  y4 <- pad_vol(x4, padding, fill=0)
  expect_equal(dim(y4), c(3, 6, 7, 2))
  expect_equal(y4[,,,2], pad_vol(x4[,,,2], padding, fill=0))
})

test_that("pad_vol checks its arguments", {
  x <- array(1, dim=c(2, 2, 2))
  expect_error(pad_vol(matrix(1, 2, 2), matrix(0, 3, 2)), "3D or 4D")
  expect_error(pad_vol(x, 1), "three rows and two columns")
  expect_error(pad_vol(x, matrix(0, 2, 3)), "three rows and two columns")
  expect_error(pad_vol(x, cbind(c(-1, 0, 0), 0)), "non-negative integers")
  expect_error(pad_vol(x, cbind(c(0.5, 0, 0), 0)), "non-negative integers")
  expect_error(uncrop_vol(x, cbind(c(NA, 0, 0), 0)), "non-negative integers")
})

test_that("vox_locations applies the transformation to zero-based indices", {
  mask <- array(FALSE, dim=c(4, 5, 6))
  mask[2, 3, 4] <- TRUE; mask[1, 1, 1] <- TRUE; mask[4, 5, 6] <- TRUE
  # An oblique transformation, so a mix-up of the axes would show.
  trans_mat <- rbind(
    c(-2, 0.1, 0, 90),
    c(0.2, 2, -0.3, -126),
    c(0, 0.4, 3, -72),
    c(0, 0, 0, 1)
  )
  out <- vox_locations(mask, trans_mat, "mm")
  expect_named(out, c("coords", "trans_units"))
  expect_equal(out$trans_units, "mm")
  expect_equal(dim(out$coords), c(3, 3))
  expect_equal(colnames(out$coords), c("x", "y", "z"))

  # An independent computation, one voxel at a time. Voxels are in the order
  # of the mask: the first index varies fastest.
  ijk1 <- rbind(c(1, 1, 1), c(2, 3, 4), c(4, 5, 6))
  expected <- t(apply(ijk1, 1, function(q){ (trans_mat %*% c(q - 1, 1))[seq(3)] }))
  expect_equal(unname(out$coords), expected)
  # The first voxel (zero-based index 0, 0, 0) is at the origin of the matrix.
  expect_equal(unname(out$coords[1,]), c(90, -126, -72))

  # `trans_units` is optional, and is returned as it is.
  expect_null(vox_locations(mask, trans_mat)$trans_units)
  # The last row of the matrix is optional.
  expect_equal(vox_locations(mask, trans_mat[seq(3),])$coords, out$coords)
  # A numeric mask works too.
  expect_equal(vox_locations(mask * 1, trans_mat)$coords, out$coords)

  if (requireNamespace("RNifti", quietly=TRUE)) {
    expect_equal(
      unname(out$coords),
      unname(RNifti::voxelToWorld(ijk1, trans_mat))
    )
  }
})

test_that("vox_locations returns a matrix for one voxel or no voxels", {
  trans_mat <- rbind(c(-2, 0, 0, 90), c(0, 2, 0, -126), c(0, 0, 2, -72), c(0, 0, 0, 1))
  mask <- array(FALSE, dim=c(4, 5, 6))

  out <- expect_warning(vox_locations(mask, trans_mat), NA)
  expect_equal(dim(out$coords), c(0, 3))

  mask[2, 3, 4] <- TRUE
  out <- vox_locations(mask, trans_mat)
  expect_equal(out$coords, matrix(c(88, -122, -66), nrow=1, dimnames=list(NULL, c("x", "y", "z"))))

  # The whole volume, including the voxels at its border.
  out <- vox_locations(array(TRUE, dim=c(4, 5, 6)), trans_mat)
  expect_equal(nrow(out$coords), 120)
  expect_equal(unname(apply(out$coords, 2, range)), cbind(c(84, 90), c(-126, -118), c(-72, -62)))
})

test_that("vox_locations checks its arguments", {
  trans_mat <- diag(4)
  mask <- array(TRUE, dim=c(2, 2, 2))
  expect_error(vox_locations(mask, NULL), "trans_mat")
  expect_error(vox_locations(mask, diag(3)), "trans_mat")
  expect_error(vox_locations(matrix(TRUE, 2, 2), trans_mat))
  expect_error(vox_locations(array(TRUE, dim=c(2, 2, 2, 2)), trans_mat))
  expect_error(vox_locations(array(2, dim=c(2, 2, 2)), trans_mat))
})

test_that("vox_locations agrees with the Connectome Workbench", {
  check_wb()
  skip_if_not_installed("RNifti")

  xii <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"], brainstructures="subcortical")
  sub <- xii$meta$subcort
  out <- vox_locations(sub$mask, sub$trans_mat, sub$trans_units)
  expect_equal(out$trans_units, "mm")
  expect_equal(nrow(out$coords), nrow(xii$data$subcort))

  # Write the locations as the data, and have the Workbench make the volume.
  xii <- newdata_xifti(xii, out$coords)
  tdir <- tempfile(); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))
  cii_fname <- file.path(tdir, "xyz.dscalar.nii")
  vol_fname <- file.path(tdir, "xyz.nii")
  roi_fname <- file.path(tdir, "roi.nii")
  write_cifti(xii, cii_fname, verbose=FALSE)
  run_wb_cmd(paste(
    "-cifti-separate", sys_path(cii_fname), "COLUMN",
    "-volume-all", sys_path(vol_fname), "-roi", sys_path(roi_fname)
  ))

  # In the volume the Workbench made, the value of each voxel should be its
  # location according to the NIFTI header.
  vol <- RNifti::readNifti(vol_fname)
  roi <- RNifti::readNifti(roi_fname)
  ijk1 <- which(array(roi, dim=dim(roi)[seq(3)]) > 0, arr.ind=TRUE)
  expect_equal(nrow(ijk1), nrow(out$coords))
  wb_xyz <- RNifti::voxelToWorld(ijk1, vol)
  vol <- array(vol, dim=dim(vol))
  for (dd in seq(3)) {
    expect_equal(vol[cbind(ijk1, dd)], wb_xyz[,dd], tolerance=1e-5)
  }
  # And the locations are the same set of voxels, in the same order.
  expect_equal(unname(out$coords), unname(wb_xyz), tolerance=1e-5)
})

test_that("merge_kwargs returns the union of the kwargs, visibly", {
  out <- withVisible(merge_kwargs(list(a=1, b="x"), list(b="x", c=NULL, d=3)))
  expect_true(out$visible)
  expect_identical(out$value, list(a=1, b="x", c=NULL, d=3))

  # Empty lists.
  expect_identical(merge_kwargs(list(a=1), list()), list(a=1))
  expect_identical(merge_kwargs(list(), list(b=2)), list(b=2))
  expect_identical(merge_kwargs(list(), list()), list())
  expect_identical(merge_kwargs(NULL, NULL), list())
  expect_identical(merge_kwargs(NULL, list(b=2)), list(b=2))

  # `NULL` values are kept, and can agree.
  expect_identical(merge_kwargs(list(a=NULL), list(a=NULL, b=NULL)), list(a=NULL, b=NULL))
})

test_that("merge_kwargs keeps the entries without names", {
  expect_identical(merge_kwargs(list(a=1), list(2)), list(a=1, 2))
  expect_identical(merge_kwargs(list(1, a=2), list(3, a=2)), list(1, a=2, 3))
  expect_identical(merge_kwargs(list(1), list(1)), list(1, 1))
})

test_that("merge_kwargs names the kwargs in disagreement", {
  err <- tryCatch(
    merge_kwargs(list(a=1, b=2, c=1:3, d="x"), list(b=3, d="x", c=list(1, 2), e=4)),
    error=function(e){ conditionMessage(e) }
  )
  expect_equal(err, paste0(
    "A keyword argument(s) was provided twice with different values. ",
    "Here is the kwarg(s) in disagreement:\n",
    "The first kwarg(s) was:\n\"b = 2\", \"c = 1:3\".\n",
    "The second kwarg(s) was:\n\"b = 3\", \"c = list(1, 2)\".\n",
    "Note that a kwarg only has to be provided to one of these. ",
    "Place the correct value in the first location and remove the kwarg ",
    "from the second location"
  ))

  # The values are compared with `identical`, and the message shows how they
  # differ.
  expect_error(merge_kwargs(list(a=1), list(a=1L)), "\"a = 1\".*\"a = 1L\"")
  expect_error(merge_kwargs(list(a="1"), list(a=1)), "\"a = \"1\"\".*\"a = 1\"")

  # A kwarg which is twice in the second list: both are compared.
  expect_error(merge_kwargs(list(a=1), list(a=1, a=2)), "\"a = 1\".*\"a = 2\"")
  expect_identical(merge_kwargs(list(a=1), list(a=1, a=1, b=2)), list(a=1, b=2))

  # Labels and the extra message.
  expect_error(
    merge_kwargs(list(a=1), list(a=2), labelA="legend kwarg", labelB="`...` kwarg", extraMsg="Fix it."),
    "The legend kwarg was:\n\"a = 1\".\nThe `...` kwarg was:\n\"a = 2\".\nFix it.$"
  )

  # Long values are cut short.
  err <- tryCatch(
    merge_kwargs(list(a=seq(1000)/7), list(a=2)), error=function(e){ conditionMessage(e) }
  )
  expect_lt(nchar(err), 400)
})
