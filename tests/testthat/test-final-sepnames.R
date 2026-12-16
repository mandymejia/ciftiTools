# `separate_cifti` used to prepend the name of the CIFTI file to the file
#   names which the user provided, not only to the default file names.

test_that("separate_cifti uses the provided file names as given", {
  check_wb()
  tdir <- tempfile("final_sepnames_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE), add=TRUE)
  tdir <- normalizePath(tdir)
  cii_fname <- ciftiTools.files()$cifti["dscalar_ones"]

  # One name provided, with `write_dir`: the others get the default names.
  sep <- separate_cifti(
    cii_fname, cortexL_fname="my_left_cortex.func.gii", write_dir=tdir
  )
  expect_equal(
    basename(sep),
    c(
      "my_left_cortex.func.gii", "ones_1k.sep.ROI_L.func.gii",
      "ones_1k.sep.R.func.gii", "ones_1k.sep.ROI_R.func.gii",
      "ones_1k.sep.nii", "ones_1k.sep.labels.nii", "ones_1k.sep.ROI.nii"
    )
  )
  expect_equal(unique(dirname(sep)), tdir)
  expect_true(all(file.exists(sep)))
  expect_setequal(list.files(tdir), basename(sep))

  # All names provided, with `write_dir`.
  given <- c(
    cortexL="a.func.gii", ROIcortexL="b.func.gii",
    cortexR="c.func.gii", ROIcortexR="d.func.gii",
    subcortVol="e.nii", subcortLabs="f.nii", ROIsubcortVol="g.nii"
  )
  tdir2 <- file.path(tdir, "all"); dir.create(tdir2)
  sep <- separate_cifti(
    cii_fname,
    cortexL_fname=given[["cortexL"]], cortexR_fname=given[["cortexR"]],
    subcortVol_fname=given[["subcortVol"]],
    subcortLabs_fname=given[["subcortLabs"]],
    ROIcortexL_fname=given[["ROIcortexL"]],
    ROIcortexR_fname=given[["ROIcortexR"]],
    ROIsubcortVol_fname=given[["ROIsubcortVol"]],
    write_dir=tdir2
  )
  expect_equal(sep, setNames(file.path(tdir2, given), names(given)))
  expect_setequal(list.files(tdir2), given)

  # Full paths, without `write_dir`: only these files are written.
  tdir3 <- file.path(tdir, "abs"); dir.create(tdir3)
  sep <- separate_cifti(
    cii_fname,
    cortexR_fname=file.path(tdir3, "right.func.gii"),
    ROIcortexR_fname=file.path(tdir3, "right_ROI.func.gii")
  )
  expect_equal(sep, c(
    cortexR=file.path(tdir3, "right.func.gii"),
    ROIcortexR=file.path(tdir3, "right_ROI.func.gii")
  ))
  expect_setequal(list.files(tdir3), c("right.func.gii", "right_ROI.func.gii"))

  # The data is the same as with the default names.
  expect_equal(
    gifti::readgii(sep[["cortexR"]])$data,
    gifti::readgii(file.path(tdir, "ones_1k.sep.R.func.gii"))$data
  )
})

test_that("separate_cifti stops if a provided name is a default name in use", {
  check_wb()
  tdir <- tempfile("final_sepnames_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE), add=TRUE)
  cii_fname <- ciftiTools.files()$cifti["dscalar_ones"]

  expect_error(
    separate_cifti(
      cii_fname, cortexL_fname="ones_1k.sep.R.func.gii", write_dir=tdir
    ),
    "default"
  )
  expect_length(list.files(tdir), 0)
})

test_that("The functions which separate a CIFTI still get the default names", {
  check_wb()
  tdir <- tempfile("final_sepnames_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE), add=TRUE)
  cii_fname <- ciftiTools.files()$cifti["dscalar_ones"]

  sep <- separate_cifti_wrapper(cii_fname, write_dir=tdir)
  expect_true(all(startsWith(basename(sep), "ones_1k.sep.")))
  expect_true(all(file.exists(sep)))

  # A name provided through `sep_fnames` is used as given.
  sep <- separate_cifti_wrapper(
    cii_fname, brainstructures="left",
    sep_fnames=list(cortexL="left.func.gii"), write_dir=tdir
  )
  expect_equal(
    basename(sep), c("left.func.gii", "ones_1k.sep.ROI_L.func.gii")
  )

  x1 <- read_cifti(cii_fname, brainstructures="all")
  expect_true(is.xifti(x1))
})
