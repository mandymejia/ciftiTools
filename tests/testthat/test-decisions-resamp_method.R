# Regression tests for the default resampling method: adaptive if the vertex
# area files are given (with a message), and otherwise barycentric.

test_that("choose_resamp_method uses adaptive resampling if the area files are given", {
  expect_message(
    expect_equal(choose_resamp_method(NULL, c(TRUE, TRUE), "`x`"), "adaptive"),
    "Using adaptive resampling.*`x`"
  )
  expect_message(expect_equal(choose_resamp_method(NULL, TRUE, "x"), "adaptive"), "adaptive")
  expect_silent(expect_equal(choose_resamp_method(NULL, c(FALSE, FALSE), "x"), "barycentric"))
  expect_silent(expect_equal(choose_resamp_method(NULL, logical(0), "x"), "barycentric"))
  # Only some of the area files.
  expect_error(choose_resamp_method(NULL, c(TRUE, FALSE), "x"), "missing one")
  # A method which is set is used, without a message.
  expect_silent(expect_equal(choose_resamp_method("barycentric", FALSE, "x"), "barycentric"))
  expect_silent(expect_equal(choose_resamp_method("barycentric", TRUE, "x"), "barycentric"))
  expect_silent(expect_equal(choose_resamp_method("adaptive", TRUE, "x"), "adaptive"))
  expect_silent(expect_equal(choose_resamp_method("adap", TRUE, "x"), "adaptive"))
})

test_that("read_cifti uses barycentric resampling without the area files", {
  check_wb()
  fname <- ciftiTools.files()$cifti["dscalar"]
  expect_no_message(
    xii <- read_cifti(fname, resamp_res=2000, verbose=FALSE),
    message="resampling"
  )
  xii2 <- read_cifti(fname, resamp_res=2000, resamp_method="barycentric", verbose=FALSE)
  expect_equal(xii, xii2)
})

test_that("read_cifti and resample_cifti use adaptive resampling if the area files are given", {
  check_wb()
  fname <- ciftiTools.files()$cifti["dscalar"] # 6k
  area <- misc_surf_6k_fnames()
  expect_message(
    xii <- read_cifti(
      fname, resamp_res=2000, verbose=FALSE,
      areaL_original_fname=area$left, areaR_original_fname=area$right
    ),
    "Using adaptive resampling"
  )
  # No message if the method is set.
  expect_no_message(
    xii_adap <- read_cifti(
      fname, resamp_res=2000, resamp_method="adaptive", verbose=FALSE,
      areaL_original_fname=area$left, areaR_original_fname=area$right
    ),
    message="Using adaptive"
  )
  xii_bary <- read_cifti(fname, resamp_res=2000, resamp_method="barycentric", verbose=FALSE)
  expect_equal(xii, xii_adap)
  expect_false(isTRUE(all.equal(xii$data, xii_bary$data)))

  xii6 <- read_cifti(fname, verbose=FALSE)
  expect_message(
    xii_r <- resample_cifti(
      xii6, resamp_res=2000, verbose=FALSE,
      areaL_original_fname=area$left, areaR_original_fname=area$right
    ),
    "Using adaptive resampling"
  )
  expect_equal(xii_r$data, xii_adap$data)
  # The area file of only one of the cortices which are resampled.
  expect_error(
    resample_cifti(xii6, resamp_res=2000, verbose=FALSE, areaL_original_fname=area$left),
    "missing one"
  )
  # ... is enough if only that cortex is resampled.
  expect_message(
    resample_cifti(
      remove_xifti(xii6, "cortex_right"), resamp_res=2000, verbose=FALSE,
      areaL_original_fname=area$left
    ),
    "Using adaptive resampling"
  )
})

test_that("resample_gifti chooses the method for metric data, and not for surfaces", {
  check_wb()
  area <- misc_surf_6k_fnames()
  expect_no_message(
    resample_gifti(
      area$left, tempfile(fileext=".surf.gii"), hemisphere="left", resamp_res=2000
    ),
    message="resampling"
  )
  d <- tempfile("resamp_method_"); dir.create(d)
  on.exit(unlink(d, recursive=TRUE), add=TRUE)
  metric <- separate_cifti(
    ciftiTools.files()$cifti["dscalar"], brainstructures="left", write_dir=d
  )["cortexL"]
  expect_no_message(
    resample_gifti(
      metric, tempfile(fileext=".func.gii"), hemisphere="left", resamp_res=2000
    ),
    message="resampling"
  )
  expect_message(
    resample_gifti(
      metric, tempfile(fileext=".func.gii"), hemisphere="left", resamp_res=2000,
      area_original_fname=area$left
    ),
    "Using adaptive resampling.*`area_original_fname`"
  )
})
