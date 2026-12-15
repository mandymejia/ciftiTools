check_wb <- function() {
  if (is.null(ciftiTools.getOption("wb_path"))) {
    skip("Connectome Workbench is not available.")
  }
}

test_that("resample_cifti_components generates each sphere resolution once", {
  check_wb()
  fnames <- ciftiTools.files()
  tdir <- tempfile()
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE))
  sphere_res <- NULL
  write_spheres_original <- write_spheres
  local_mocked_bindings(write_spheres = function(sphereL_fname, sphereR_fname, resamp_res, ...) {
    sphere_res <<- c(sphere_res, resamp_res)
    write_spheres_original(sphereL_fname, sphereR_fname, resamp_res, ...)
  })
  # 6k data with 32k surfaces.
  out <- resample_cifti(
    fnames$cifti["dscalar"], resamp_res = 1000,
    surfL_original_fname = fnames$surf["left"],
    surfR_original_fname = fnames$surf["right"],
    write_dir = tdir, verbose = FALSE
  )
  # One call for each of: data resolution, surface resolution, target resolution.
  expect_equal(sort(sphere_res), c(1000, 5762, 32492))
  expect_equal(infer_resolution(info_cifti(out["cifti"])), c(left = 1002, right = 1002))
  expect_equal(nrow(read_surf(out["surfL"])$vertices), 1002)
  expect_equal(nrow(read_surf(out["surfR"])$vertices), 1002)
})
