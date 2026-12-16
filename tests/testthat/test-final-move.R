# `crop_vol`, `uncrop_vol` and `vox_locations` were moved to fMRItools.
# `pad_vol` stays, because `info_cifti` uses it.

test_that("crop_vol, uncrop_vol and vox_locations are no longer in ciftiTools", {
  ns <- asNamespace("ciftiTools")
  for (fn in c("crop_vol", "uncrop_vol", "vox_locations")) {
    expect_false(exists(fn, envir=ns, inherits=FALSE), info=fn)
  }
  expect_true(exists("pad_vol", envir=ns, inherits=FALSE))
  expect_true(exists("merge_kwargs", envir=ns, inherits=FALSE))
})

test_that("pad_vol still pads 3D and 4D arrays", {
  x <- array(seq(24), dim=c(2, 3, 4))
  padding <- cbind(c(1, 0, 2), c(0, 3, 1))
  y <- pad_vol(x, padding, fill=0)
  expect_equal(dim(y), c(3, 6, 7))
  expect_equal(y[2:3, 1:3, 3:6], array(seq(24), dim=c(2, 3, 4)))
  expect_equal(sum(y), sum(x))
  x4 <- array(seq(48), dim=c(2, 3, 4, 2))
  expect_equal(dim(pad_vol(x4, padding)), c(3, 6, 7, 2))
})

test_that("ciftiTools does not depend on fMRItools", {
  desc <- utils::packageDescription("ciftiTools")
  deps <- unlist(desc[c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances")])
  expect_false(any(grepl("fMRItools", deps)))
})
