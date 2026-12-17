# See "test-plotting_surf.R".
test_that("plot_xifti_surface and related functions are working (dscalar_ones)", {
  check_wb()
  check_plot_surf_cifti(ciftiTools.files()$cifti["dscalar_ones"])
})
