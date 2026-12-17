# See "test-misc.R".
test_that("Miscellaneous functions are working (dtseries)", {
  check_wb()
  check_misc_cifti(ciftiTools.files()$cifti["dtseries"])
})
