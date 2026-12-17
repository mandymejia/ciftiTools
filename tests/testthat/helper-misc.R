# The checks of `test-misc*.R` for one CIFTI file. They are split into one test
# file per CIFTI file, so that the test files can run in parallel.

# The inflated surfaces of `ciftiTools.files()`, resampled to 6k. They are made
# once per R session.
misc_surf_6k_fnames <- function() {
  out <- list(
    left = file.path(tempdir(), "L_6k.surf.gii"),
    right = file.path(tempdir(), "R_6k.surf.gii")
  )
  for (h in c("left", "right")) {
    if (!file.exists(out[[h]])) {
      resample_gifti(
        ciftiTools.files()$surf[h], out[[h]],
        hemisphere=h, resamp_res=6000
      )
    }
  }
  out
}

check_misc_cifti <- function(cii_fname) {
  tdir <- tempdir()
  fnames <- ciftiTools.files()

  cat("\n\n"); cat(cii_fname); cat("\n\n")

  brainstructures <- info_cifti(cii_fname)$cifti$brainstructures

  # (`ones_1k.dscalar.nii` has the "dscalar" extension, so it gets the 6k
  # surfaces too.)
  surf_fnames <- switch(gsub(".nii", "", ciftiTools:::get_cifti_extn(cii_fname), fixed=TRUE),
    dscalar = misc_surf_6k_fnames(),
    dtseries = list(left=fnames$surf["left"], right=fnames$surf["right"]),
    dlabel = misc_surf_6k_fnames()
  )

  # smooth_cifti
  # not sure why it doesn't work for ones_1k (because all data are equal?)
  if (!grepl("ones_1k", cii_fname) && !grepl("dlabel", cii_fname)) {
    testthat::expect_warning(cii <- read_cifti(
      smooth_cifti(
        cii_fname, file.path(tdir, basename(cii_fname)),
        surf_FWHM=3, vol_FWHM=3,
        surfL_fname=surf_fnames$left,
        surfR_fname=surf_fnames$right,
        subcortical_zeroes_as_NA=TRUE
      ),
      brainstructures = "all" #warning should happen if not all are present
    ))
    cii <- smooth_cifti(
      cii, file.path(tdir, basename(cii_fname)),
      surf_FWHM=5, vol_FWHM=5,
      surfL_fname=surf_fnames$left,
      surfR_fname=surf_fnames$right,
      subcortical_zeroes_as_NA=TRUE
    )
    cii <- smooth_cifti(
      cii, file.path(tdir, basename(cii_fname)),
      surf_FWHM=7, vol_FWHM=7
    )
  }

  cii <- read_cifti(cii_fname, brainstructures = brainstructures)
  if (!is.null(cii$meta$cortex$medial_wall_mask$left)) {
    cii <- add_surf(cii, surfL=resample_surf(surf_fnames$left, resamp_res=length(cii$meta$cortex$medial_wall_mask$left)))
  }

  cii_s <- convert_xifti(cii, "dscalar")
  cii_t <- convert_xifti(cii, "dtseries")
  if (!grepl("ones", cii_fname)) {
    cii_l <- convert_xifti(cii, "dlabel", nsig=2)
    cii_l1 <- select_xifti(cii, 1)
    cii_l1$data$cortex_left[1,] <- NA; cii_l1$data$cortex_left[seq(2, 100),] <- NaN
    cii_l1 <- convert_xifti(cii_l1, "dlabel", nsig=1, colors=c("grey", "blue"), add_white=FALSE)
    cii_l1 <- read_xifti(convert_xifti(cii_fname, "dlabel", file.path(tdir, "cii.dlabel.nii"), nsig=3), brainstructures = brainstructures)
  } else {
    cii$data$cortex_left[seq(5),] <- seq(5)
    cii_l <- convert_to_dlabel(cii, return_conversion_table = TRUE)
    cii_l <- convert_to_dlabel(
      cii_l$xifti,
      levels_old=c(0, 4, 3, 2, 1),
      levels = c(99, 1, 1, 1, 1),
      labels=c("a", "w", "x", "y", "z"),
      return_conversion_table = TRUE
    )
    testthat::expect_equal(sum(c(as.matrix(cii_l$xifti))==99), 33705)
    testthat::expect_equal(sum(c(as.matrix(cii_l$xifti))==1), 4)
    testthat::expect_equal(cii_l$xifti$meta$cifti$labels$ones$Key, c(1, 99))
    testthat::expect_equal(rownames(cii_l$xifti$meta$cifti$labels$ones), c("w", "a"))
    cii_l$xifti$data$cortex_left[seq(2),] <- c(NA, NaN)
    cii_l <- convert_to_dlabel(
      cii_l$xifti,
      levels = c(3, -1),
      colors=c("red", "blue"),
      add_white=FALSE,
      return_conversion_table = TRUE
    )
    testthat::expect_equal(cii_l$xifti$data$cortex_left[seq(2),], c(NA, NaN))
  }
  cii_s1 <- read_xifti(convert_xifti(cii_fname, "dscalar", file.path(tdir, "cii.dscalar.nii")), brainstructures = brainstructures)
  cii_t1 <- read_xifti(convert_xifti(cii_fname, "dtseries", file.path(tdir, "cii.dtseries.nii")), brainstructures = brainstructures)
  testthat::expect_equal(as.matrix(cii_s), as.matrix(cii_s1))
  testthat::expect_equal(as.matrix(cii_t), as.matrix(cii_t1))
  testthat::expect_equal(as.matrix(cii_s), as.matrix(cii_t))
  # testthat::expect_equal(as.matrix(cii_l), as.matrix(cii_l1)) # [TO DO]: off by one due to l1 having `???` key at 0

  # unvec_vol, make_subcort, and move_*_submask
  # (Only "ones_1k.dscalar.nii" has the subcortex.)
  if (!is.null(cii$data$subcort)) {
    vol2 <- ciftiTools:::unvec_vol(cii$data$subcort, cii$meta$subcort$mask)
    labs2 <- ciftiTools:::unvec_vol(
      as.numeric(cii$meta$subcort$labels),
      cii$meta$subcort$mask
    )
    sub2 <- ciftiTools:::make_subcort(vol2, labs2)
    testthat::expect_equal(sub2$data, cii$data$subcort)
    testthat::expect_equal(sub2$labels, cii$meta$subcort$labels)
    testthat::expect_equal(sub2$mask, cii$meta$subcort$mask)

    cii2 <- cii
    cii2$data$subcort[seq(3),] <- 0
    cii3 <- move_to_submask(cii2, 0)
    testthat::expect_equal(nrow(cii3$data$subcort), nrow(cii$data$subcort) - 3)
    testthat::expect_equal(sum(cii3$meta$subcort$mask), nrow(cii$data$subcort) - 3)
    cii3 <- move_from_submask(cii3, cii$meta$subcort$mask, value=0)
    testthat::expect_true(is.xifti(cii3, messages=FALSE))
    testthat::expect_equal(cii3$data$subcort, cii2$data$subcort)
    testthat::expect_equal(cii3$meta$subcort$mask, cii$meta$subcort$mask)
    testthat::expect_equal(
      cii3$meta$subcort$labels[-seq(3)], cii$meta$subcort$labels[-seq(3)]
    )
  }

  # remove_xifti (not exported)
  cii <- ciftiTools:::remove_xifti(cii, c("cortex_left", "sub", "surf_right"))

  # move_*_mwall
  if (grepl("label", cii_fname)) {
    x <- cii$meta$cifti$labels[[1]][1,]
    cii2 <- move_to_mwall(cii, 0, TRUE)
    cii2 <- move_from_mwall(cii2, 0, rownames(x), x[,c("Red", "Green", "Blue", "Alpha")])
    cii3 <- move_to_mwall(cii, 1)
  } else {
    cii2 <- move_to_mwall(move_from_mwall(cii, NA), NA)
  }
  testthat::expect_equal(cii, cii2)

  # # fMRItools::unmask_mat
  # if (!is.null(cii$data$cortex_left)) {
  #   cor2 <- fMRItools::unmask_mat(
  #     cii$data$cortex_left,
  #     cii$meta$cortex$medial_wall_mask$left
  #   )
  # }
  # if (!is.null(cii$data$cortex_right)) {
  #   cor2 <- fMRItools::unmask_mat(
  #     cii$data$cortex_right,
  #     cii$meta$cortex$medial_wall_mask$right
  #   )
  # }

  # `impute_xifti`
  cii <- read_cifti(cii_fname)
  #if (grepl("ones_1k", cii_fname)) { cii <- newdata_xifti(cii, seq(prod(dim(cii)))) }
  if (ncol(cii) < 2) { cii <- select_xifti(cii, c(1,1)) }
  cii <- add_surf(cii, "midthickness", "midthickness")
  cii_x <- cii
  cii_x$data$cortex_left[,2] <- ifelse(
    rnorm(nrow(cii_x$data$cortex_left)) > 0,
    NA, cii_x$data$cortex_left[,2]
  )
  cii_x$data$cortex_right[seq(floor(nrow(cii_x$data$cortex_right)/5)),] <- NA
  if (!is.null(cii_x$data$subcort)) {
    cii_x$data$subcort[,1] <- ifelse(
      rnorm(nrow(cii_x$data$subcort)) > 1,
      NA, cii_x$data$subcort[,1]
    )
  }

  if (grepl("label", cii_fname)) {
    testthat::expect_warning(
      cii_i <- impute_xifti(cii_x, method="layerwise", layerwise_FUN = length, smooth=FALSE)
    )
  } else {
    cii_i <- impute_xifti(cii_x, method="layerwise", layerwise_FUN = length, smooth=FALSE)
  }

  z <- merge_xifti(select_xifti(cii_x, 2), select_xifti(cii_i, 2))
  if (can_write_surf_png()) {
    plt <- plot(
      z, idx=seq(2), together="idx", widget=FALSE,
      fname=file.path(tempdir(), "x.png"),
      material=list(lit=FALSE, smooth=FALSE), edge_color="black"
    )
  }

  cii_xi <- select_xifti(cii, 2)
  cii_xi <- remove_xifti(cii_xi, "cortex_left")
  i_mask <- !(as.matrix(cii_xi) %in% c(min(cii_xi), max(cii_xi)))
  if (grepl("label", cii_fname)) {
    cii_i <- impute_xifti(cii_xi, method="layerwise", smooth=FALSE,
                          layerwise_FUN=function(x){x[which(!is.na(x))[1]]}, mask=i_mask)
  } else {
    cii_i <- impute_xifti(cii_xi, method="layerwise", smooth=FALSE, mask=i_mask)
    cii_xi <- newdata_xifti(cii_xi, ifelse(!i_mask, as.matrix(cii_xi), NA))
    cii_i2 <- impute_xifti(cii_xi, method="layerwise", smooth=FALSE)
    print(summary(cii_i2))
    testthat::expect_equal(max(cii_i- cii_i2), 0)
    cii_i <- impute_xifti(cii_xi, method="layerwise", smooth=TRUE, mask=i_mask)
    cii_i <- impute_xifti(cii_xi, method="laplacian")
  }

  # Operations
  # warnings should happen for dlabel file
  if (grepl("label", cii_fname)) {
    testthat::expect_warning(is.xifti(cii + cii + cii))
    testthat::expect_warning(is.xifti(cii - cii / (abs(cii) + 1)))
    testthat::expect_warning(is.xifti((5*cii) %% round(cii, 1)))
    testthat::expect_warning(cii_exp_log <- (exp(1)^log(cii) + 0)$data)
    testthat::expect_equal(cii_exp_log, (cii*1)$data)
  } else {
    is.xifti(cii + cii + cii)
    is.xifti(cii - cii / (abs(cii) + 1))
    is.xifti((5*cii) %% round(cii, 1))
    testthat::expect_equal((exp(1)^log(cii) + 0)$data, (cii*1)$data)
  }

  # Select
  L <- ciftiTools:::ncol_xifti(cii)
  if (L > 1) {
    cii <- select_xifti(cii, seq(2,1))
    # Concat
    cii <- merge_xifti(xii_list=list(merge_xifti(cii, cii), cii))
    testthat::expect_equal(
      select_xifti(cii, rep(seq(ciftiTools:::ncol_xifti(cii)), 2))$data,
      merge_xifti(cii, cii)$data
    )
  }

  # set_names_xifti
  if (grepl("label|scalar", cii_fname)) {
    cii1 <- set_names_xifti(cii, paste0("Column ", seq(ncol(cii))))
  }

  # combine_xifti
  cii1 <- combine_xifti(
    read_xifti(cii_fname, brainstructures="left"),
    read_xifti(cii_fname, brainstructures="right")
  )
  cii2 <- read_xifti(cii_fname, brainstructures=c("left", "right"))
  testthat::expect_equal(cii1, cii2)
  # [TO DO]: test with different intents; test expected errors

  cii2 <- newdata_xifti(cii2, as.matrix(cii2))
  stopifnot(max(abs(as.matrix(
    newdata_xifti(cii2, 17) - newdata_xifti(cii2, 10) - newdata_xifti(cii2, 7)
  ))) == 0)
  stopifnot(max(abs(as.matrix(
    newdata_xifti(cii2, 17) - 10
  ) - 7)) == 0)
  stopifnot(max(abs(as.matrix(
    newdata_xifti(cii2, 17) - matrix(10, nrow=nrow(as.matrix(cii2)), ncol=ncol(as.matrix(cii2))) - 7
  ))) == 0)


  if (!grepl("dlabel", cii_fname)) {
    # Smooth metric GIFTI
    fnames_sep <- separate_cifti(cii_fname, write_dir=tdir)
    smooth_gifti(fnames_sep[1], file.path(tdir, "sm.func.gii"), hemisphere="left")
    smg1 <- gifti::readgii(
      smooth_gifti(
        fnames_sep[3], file.path(tdir, "sm.func.gii"),
        ROI_fname=fnames_sep[4], hemisphere="right"
      )
    )
    smg2 <- gifti::readgii(separate_cifti(
      smooth_cifti(cii_fname, file.path(tdir, paste0("smooth.", basename(cii_fname)))),
      write_dir=tdir
    )[3])
    testthat::expect_equal(smg1$data$normal, smg2$data$normal)
  }

  # apply
  testthat::expect_equal(
    c(apply_xifti(cii1, 2, quantile, c(.1, .2, .5))),
    c(apply(cii1, 2, quantile, c(.1, .2, .5)))
  )

  cii2 <- select_xifti(cii2, idx=1)
  cii2$data$cortex_left <- as.vector(cii2$data$cortex_left)
  cii2 <- fix_xifti(cii2)
  stopifnot(is.xifti(cii2))

  cii2 <- add_surf(cii2, "midthickness", "very inflated")
  cii2$data$cortex_left[seq(5, 450),] <- NA

  if (!grepl("dlabel", cii_fname)) {
    cii3 <- impute_xifti(cii2)
    cii3 <- impute_xifti(cii2, method="laplacian", mask=
                           c(rep(TRUE,200), rep(FALSE, nrow(cii2)-200)))
    cii3 <- select_xifti(cii2, rep(1, 4))
    cii3$data$cortex_left[seq(550, 805),2] <- NA
    cii3$data$cortex_left[seq(895),3] <- mean(c(as.matrix(cii3)), na.rm=TRUE)
    cii3 <- impute_xifti(cii3, method="layerwise", smooth=FALSE)
  } else {
    testthat::expect_warning(impute_xifti(cii2))
  }
  invisible(NULL)
}
