
check_wb <- function() {
  if (is.null(ciftiTools.getOption("wb_path"))) {
    skip("Connectome Workbench is not available.")
  }
}

test_that("convert_to_dscalar keeps the map names of a CIFTI file", {
  check_wb()
  dlabel_fname <- ciftiTools.files()$cifti["dlabel"]
  out_fname <- tempfile(fileext = ".dscalar.nii")
  on.exit(unlink(out_fname))
  convert_to_dscalar(dlabel_fname, out_fname)
  expect_identical(
    info_cifti(out_fname)$cifti$names, info_cifti(dlabel_fname)$cifti$names
  )
})

test_that("resample_cifti keeps the dtseries time metadata", {
  check_wb()
  x <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"], brainstructures = "left")
  x <- convert_xifti(x, "dtseries")
  x$meta$cifti$time_start <- 3
  x$meta$cifti$time_step <- 0.72
  out <- resample_xifti(x, resamp_res = 400, verbose = FALSE)
  expect_equal(out$meta$cifti$time_start, 3)
  expect_equal(out$meta$cifti$time_step, 0.72)
})

test_that("resample_cifti overwrites an existing resampled surface", {
  check_wb()
  f <- ciftiTools.files()
  wd <- tempfile("resamp_"); dir.create(wd)
  on.exit(unlink(wd, recursive = TRUE))
  run <- function() {
    resample_cifti(
      f$cifti["dscalar"], "out.dscalar.nii", surfL_original_fname = f$surf["left"],
      resamp_res = 1000, write_dir = wd, verbose = FALSE
    )
  }
  out <- run()
  writeLines("not a surface", out["surfL"])
  out <- run()
  expect_true(is.surf(read_surf(out["surfL"])))
})

test_that("resample_xifti returns surfaces provided as files", {
  check_wb()
  f <- ciftiTools.files()
  x <- read_cifti(f$cifti["dscalar"], brainstructures = "left")
  out <- resample_xifti(
    x, resamp_res = 1000, surfL_original_fname = f$surf["left"], verbose = FALSE
  )
  expect_false(is.null(out$surf$cortex_left))
  expect_equal(
    nrow(out$surf$cortex_left$vertices),
    length(out$meta$cortex$medial_wall_mask$left)
  )
})

test_that("smooth_cifti handles dlabel files in a directory named like the extension", {
  check_wb()
  x <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"], brainstructures = "left")
  x <- convert_xifti(x, "dlabel")
  d <- file.path(tempfile("smooth_"), "my_dlabel.nii_dir")
  dir.create(d, recursive = TRUE)
  on.exit(unlink(dirname(d), recursive = TRUE))
  in_fname <- file.path(d, "in.dlabel.nii")
  write_cifti(x, in_fname, verbose = FALSE)
  out <- suppressWarnings(smooth_cifti(in_fname, file.path(d, "out.dlabel.nii")))
  expect_equal(basename(out), "out.dscalar.nii")
  expect_equal(basename(dirname(out)), "my_dlabel.nii_dir")
  expect_true(file.exists(out))
  expect_equal(dim(read_cifti(out)), dim(x))
})

test_that("smooth_xifti keeps the surfaces of the input", {
  check_wb()
  x <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"], brainstructures = "left")
  x$surf$cortex_left <- load_surf("left", resamp_res = nrow(x$data$cortex_left))
  out <- smooth_xifti(x)
  expect_identical(out$surf, x$surf)
})

test_that("read_cifti stops if no requested brainstructure is present", {
  check_wb()
  fname <- ciftiTools.files()$cifti["dscalar"]
  expect_error(
    suppressWarnings(read_cifti(fname, brainstructures = "subcortical")),
    "None of the requested"
  )
  expect_error(
    suppressWarnings(read_cifti(fname, brainstructures = "subcortical", resamp_res = 1000)),
    "None of the requested"
  )
})

test_that("separate_cifti keeps a CIFTI file without an extension", {
  check_wb()
  td <- tempfile(); dir.create(td)
  f <- file.path(td, "mycifti")
  file.copy(ciftiTools.files()$cifti["dscalar_ones"], f)
  sz <- file.size(f)
  out <- suppressWarnings(separate_cifti(f, brainstructures = "left", write_dir = td))
  expect_equal(file.size(f), sz)
  expect_false(any(normalizePath(out) == normalizePath(f)))
  expect_true(all(file.exists(out)))
})
