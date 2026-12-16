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
