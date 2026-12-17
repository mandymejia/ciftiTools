# See "test-misc.R".
test_that("Miscellaneous functions are working (dscalar_ones)", {
  check_wb()
  check_misc_cifti(ciftiTools.files()$cifti["dscalar_ones"])
})
