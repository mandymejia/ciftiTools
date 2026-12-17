test_that("Miscellaneous functions are working", {
  check_wb()

  tdir <- tempdir()

  fnames <- ciftiTools.files()

  surfL_6k_fname <- file.path(tdir, "L_6k.surf.gii")
  resample_gifti(
    fnames$surf["left"], surfL_6k_fname,
    hemisphere="left", resamp_res=6000
  )
  surfR_6k_fname <- file.path(tdir, "R_6k.surf.gii")
  resample_gifti(
    fnames$surf["right"], surfR_6k_fname,
    hemisphere="right", resamp_res=6000
  )

  surfL_1k_fname <- file.path(tdir, "L_1k.surf.gii")
  resample_gifti(
    fnames$surf["left"], surfL_1k_fname,
    hemisphere="left", resamp_res=1000
  )
  surfR_1k_fname <- file.path(tdir, "R_1k.surf.gii")
  resample_gifti(
    fnames$surf["right"], surfR_1k_fname,
    hemisphere="right", resamp_res=1000
  )

  # List Options
  ciftiTools.listOptions()

  # Surface mask manipulation
  cii_fname <- fnames$cifti[1]
  cii <- read_cifti(cii_fname, brainstructures="left", surfL_fname="inflated", idx=1)
  cii <- cii > 1.5
  cii2 <- dilate_mask_surf(
    cii$data$cortex_left[,1],
    cii$meta$cortex$medial_wall_mask$left,
    cii$surf$cortex_left,
    hemisphere="left"
  )
  plot(cii+as.matrix(as.numeric(cii2))); rgl::close3d()
  cii2 <- edit_mask_surf(
    cii$data$cortex_left[,1],
    cii$meta$cortex$medial_wall_mask$left,
    cii$surf$cortex_left,
    hemisphere="left",
    depth=4
  )
  plot(cii+as.matrix(as.numeric(cii2)), zlim=c(0, 2)); rgl::close3d()
  plot(cii); rgl::close3d()
  plot(make_surf(
    mask_surf(
      cii$surf$cortex_left,
      move_from_mwall(cii)$data$cortex_left[,1]
    )
  )); rgl::close3d()

  # The checks for each CIFTI file are in "test-misc_*.R" (see "helper-misc.R").
  # `cii1` as the last of them (for "ones_1k.dscalar.nii") left it:
  cii_fname <- fnames$cifti["dscalar_ones"]
  cii1 <- combine_xifti(
    read_xifti(cii_fname, brainstructures="left"),
    read_xifti(cii_fname, brainstructures="right")
  )

  scale_xifti(cii1, scale=FALSE)
  newdata_xifti(cii1, as.matrix(cii1)[,rep(seq(ncol(cii1)), 2)])

  # surf_area
  mySurf <- read_surf(ciftiTools.files()$surf["left"])
  surf_area_ours <- surf_area(mySurf)
  tfile <- tempfile(fileext=".func.gii")
  ciftiTools:::run_wb_cmd(paste(
    "-surface-vertex-areas",
    ciftiTools:::ciftiTools.files()$surf["left"],
    tfile
  ))
  surf_area_wb <- read_xifti2(tfile)$data$cortex_left[,]
  testthat::expect_lt(max(abs(surf_area_ours-surf_area_wb)), 1e-5)

  x <- read_cifti(fnames$cifti[1], surfL_fname=fnames$surf["left"], brainstructures="left")
  y <- read_cifti(fnames$cifti[2], surfR_fname=fnames$surf["right"], brainstructures="right")
  z <- combine_xifti(x,y)

  # parcellation matrix
  parc <- parc_add_subcortex(load_parc())
  z <- rowSums(ciftiTools:::parc_mean_mat(parc)>0)
  stopifnot(all(table(c(as.matrix(parc))) - z[!is.na(z)] == 0))

  # parcellation functions
  ### dummy data
  cii <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"], resamp_res=32000)
  cii <- newdata_xifti(cii, cbind(as.matrix(cii), as.matrix(cii)+rnorm(prod(dim(cii)))))
  cii <- newdata_xifti(cii, cbind(as.matrix(cii), as.matrix(cii)+rnorm(prod(dim(cii)))))
  # tests
  q <- apply_parc(cii, parc, FUN=mean)
  dim(parc_vals_to_xifti(parc, q))
  q <- cbind(q,q); colnames(q) <- c("a", "b")
  summary(parc_vals_to_xifti(parc, q))

  # unmask_subcortex
  q <- unmask_subcortex(cii)

  # More `impute_xifti` tests
  cii <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"])
  cii <- add_surf(cii, surfL="inflated")
  my_vec <- c(0, rep(NA, 98), 1, NA, .1, NA, NA)
  cii$data$cortex_left[] <- rep(my_vec, 500)[seq(nrow(cii$data$cortex_left))]
  cii$data$subcort[] <- rep(my_vec, 5000)[seq(nrow(cii$data$subcort))]
  cii2 <- impute_xifti(cii, method="layerwise")
  #plot(cii); plot(cii2)

  # `subcort_by_bs`
  cii <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"])
  cii <- newdata_xifti(cii, seq(prod(dim(cii))))
  testthat::expect_equal(
    cii$data,
    newdata_xifti(cii, as.matrix(cii))$data
  )
  testthat::expect_equal(
    cii$data,
    newdata_xifti(cii, as.matrix(cii, subcortex_by_bs=TRUE), subcortex_by_bs=TRUE)$data
  )

  cii <- as.xifti(cortexL = matrix(as.integer(rep(0, 29696)), ncol = 1),
                  cortexR = matrix(as.integer(rep(0, 29716)), ncol = 1),
                  HCP_32k_auto_mwall = TRUE)
})
