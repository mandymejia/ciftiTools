# The same checks are done for the other CIFTI files in "test-plotting_surf_*.R".
test_that("plot_xifti_surface and related functions are working (dtseries)", {
  check_wb()
  check_plot_surf_cifti(ciftiTools.files()$cifti["dtseries"])
})

test_that("plot_xifti_surface and related functions are working (surfaces)", {
  check_wb()

  plot2 <- function(...){plot(...); rgl::close3d()}

  plot2(read_surf(ciftiTools.files()$surf["left"]))
  plot2(load_surf("left", name="midthickness"))
  testthat::expect_warning(
    plot2(as.xifti(surfR=make_surf(ciftiTools.files()$surf["right"])), hemisphere="both", title="My Awesome Surfs")
  )
})
