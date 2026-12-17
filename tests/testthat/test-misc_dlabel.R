# See "test-misc.R".
test_that("Miscellaneous functions are working (dlabel)", {
  check_wb()
  check_misc_cifti(ciftiTools.files()$cifti["dlabel"])
})
