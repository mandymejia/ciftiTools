# The orientation of the subcortical data which the documentation of
# `view_xifti_volume` describes: first index right to left, second index
# posterior to anterior, third index inferior to superior.

test_that("The subcortical data is stored right-to-left, posterior-to-anterior, inferior-to-superior", {
  check_wb()

  xii <- suppressWarnings(read_cifti(
    ciftiTools.files()$cifti["dscalar_ones"], brainstructures="subcortical"
  ))
  mask <- xii$meta$subcort$mask
  trans_mat <- xii$meta$subcort$trans_mat
  labs <- as.character(xii$meta$subcort$labels)

  # The transformation matrix: x decreases with the first index.
  testthat::expect_equal(sign(diag(trans_mat)[seq(3)]), c(-1, 1, 1))
  testthat::expect_equal(sum(abs(trans_mat[seq(3), seq(3)]) > 0), 3)

  # The anatomical labels agree.
  ijk <- which(mask, arr.ind=TRUE)
  mean_ijk <- function(pattern) { colMeans(ijk[grepl(pattern, labs),,drop=FALSE]) }
  ## Left structures have the larger first index.
  for (ss in c("Thalamus", "Putamen", "Hippocampus", "Cerebellum")) {
    testthat::expect_gt(
      mean_ijk(paste0(ss, "-L"))[1], mean_ijk(paste0(ss, "-R"))[1]
    )
  }
  ## The cerebellum is behind and below the thalamus.
  testthat::expect_lt(mean_ijk("Cerebellum")[2], mean_ijk("Thalamus")[2])
  testthat::expect_lt(mean_ijk("Cerebellum")[3], mean_ijk("Thalamus")[3])
  ## The brain stem is below the thalamus.
  testthat::expect_lt(mean_ijk("Brain Stem")[3], mean_ijk("Thalamus")[3])

  # The MNI template included in the package is stored in the same way.
  #   (It is not in the CRAN version of the package.)
  mni_fname <- system.file("extdata", "MNI152_T1_2mm.nii.gz", package="ciftiTools")
  testthat::skip_if(mni_fname == "", "The MNI template is not available.")
  mni <- RNifti::readNifti(mni_fname)
  testthat::expect_equal(RNifti::orientation(mni), "LAS")
  testthat::expect_equal(RNifti::xform(mni)[seq(4), seq(4)], trans_mat, ignore_attr=TRUE)
})

test_that("view_xifti_volume shows the subject's left where `convention` says", {
  check_wb()
  testthat::skip_if_not_installed("oro.nifti")
  testthat::skip_if_not_installed("png")

  xii <- suppressWarnings(read_cifti(
    ciftiTools.files()$cifti["dscalar_ones"], brainstructures="subcortical"
  ))
  is_left <- grepl("-L$", as.character(xii$meta$subcort$labels))
  xii <- newdata_xifti(xii, matrix(ifelse(is_left, 1, NA)))

  # The mean horizontal position, from 0 (left) to 1 (right), of the red pixels.
  red_xpos <- function(...) {
    fname <- tempfile(fileext=".png")
    suppressWarnings(suppressMessages(view_xifti_volume(
      xii, fname=fname, structural_img=NULL, colors="red", zlim=c(0, 1),
      legend_embed=FALSE, crop=FALSE, orientation_labels=FALSE, title="", ...
    )))
    img <- png::readPNG(fname)
    red <- img[,,1] > .6 & img[,,2] < .4 & img[,,3] < .4
    if (!any(red)) { return(NA) }
    mean(col(red)[red]) / ncol(red)
  }

  # Axial: left structures are on the left side for neurological convention,
  #   and on the right side for radiological convention.
  testthat::expect_lt(red_xpos(plane="axial", slices=36, convention="neurological"), .5)
  testthat::expect_gt(red_xpos(plane="axial", slices=36, convention="radiological"), .5)

  # Sagittal: slices are numbered from the subject's left for neurological
  #   convention, and from the subject's right for radiological convention.
  testthat::expect_false(is.na(red_xpos(plane="sagittal", slices=c(30, 35), convention="neurological")))
  testthat::expect_true(is.na(red_xpos(plane="sagittal", slices=c(57, 62), convention="neurological")))
  testthat::expect_true(is.na(red_xpos(plane="sagittal", slices=c(30, 35), convention="radiological")))
  testthat::expect_false(is.na(red_xpos(plane="sagittal", slices=c(57, 62), convention="radiological")))
})
