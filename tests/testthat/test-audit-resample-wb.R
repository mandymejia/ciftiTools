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

test_that("resample_gifti writes its spheres to a per-call directory", {
  check_wb()
  fixed_names <- "^sphere[LR]_[0-9]+\\.surf\\.gii$"
  unlink(list.files(tempdir(), pattern = fixed_names, full.names = TRUE))
  out_fname <- tempfile(fileext = ".surf.gii")
  on.exit(unlink(out_fname))
  resample_gifti(
    ciftiTools.files()$surf["right"], out_fname, hemisphere = "right",
    resamp_res = 1000
  )
  expect_equal(nrow(read_surf(out_fname)$vertices), 1002)
  expect_length(list.files(tempdir(), pattern = fixed_names), 0)
})

test_that("resample_surf uses per-call temporary files", {
  check_wb()
  fixed_names <- "^(to_resample|to_read)\\.surf\\.gii$"
  unlink(list.files(tempdir(), pattern = fixed_names, full.names = TRUE))
  surf <- read_surf(ciftiTools.files()$surf["left"])
  out <- resample_surf(surf, 1000, "left")
  expect_equal(nrow(out$vertices), 1002)
  expect_length(list.files(tempdir(), pattern = fixed_names), 0)
})

test_that("resample_cifti uses per-call temporary files", {
  check_wb()
  fnames <- ciftiTools.files()
  fixed_names <- "^(to_resample|resampled|left\\.surf|right\\.surf)"
  unlink(list.files(tempdir(), pattern = fixed_names, full.names = TRUE))
  x <- read_cifti(
    fnames$cifti["dscalar"], brainstructures = c("left", "right"),
    surfL_fname = fnames$surf["left"], surfR_fname = fnames$surf["right"]
  )
  out <- resample_xifti(x, resamp_res = 1000, verbose = FALSE)
  expect_true(is.xifti(out, messages = FALSE))
  expect_equal(infer_resolution(out), c(left = 1002, right = 1002))
  expect_equal(nrow(out$surf$cortex_left$vertices), 1002)
  expect_equal(nrow(out$surf$cortex_right$vertices), 1002)
  expect_length(list.files(tempdir(), pattern = fixed_names), 0)
})

test_that("remap_cifti uses per-call temporary files", {
  check_wb()
  fixed_names <- "^(to_remap|remapped|resampled)"
  unlink(list.files(tempdir(), pattern = fixed_names, full.names = TRUE))
  sdir <- tempfile()
  dir.create(sdir)
  on.exit(unlink(sdir, recursive = TRUE))
  s_og <- write_spheres("L_og.surf.gii", "R_og.surf.gii", 5762, write_dir = sdir)
  s_tg <- write_spheres("L_tg.surf.gii", "R_tg.surf.gii", 1002, write_dir = sdir)
  x <- read_cifti(ciftiTools.files()$cifti["dscalar"], brainstructures = c("left", "right"))
  out <- remap_cifti(
    x, remap_method = "barycentric",
    sphereL_original_fname = s_og$sphereL_fname,
    sphereR_original_fname = s_og$sphereR_fname,
    sphereL_target_fname = s_tg$sphereL_fname,
    sphereR_target_fname = s_tg$sphereR_fname,
    verbose = FALSE
  )
  expect_true(is.xifti(out, messages = FALSE))
  expect_equal(infer_resolution(out), c(left = 1002, right = 1002))
  expect_length(list.files(tempdir(), pattern = fixed_names), 0)
})

test_that("smooth_cifti uses per-call temporary files", {
  check_wb()
  fixed_names <- "^(to_smooth|smoothed|left\\.surf|right\\.surf)"
  unlink(list.files(tempdir(), pattern = fixed_names, full.names = TRUE))
  x <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"], brainstructures = c("left", "right"))
  # No surfaces: the ones included in the package are written out and used.
  out <- suppressWarnings(smooth_cifti(x, surf_FWHM = 3))
  expect_true(is.xifti(out, messages = FALSE))
  expect_equal(dim(out), dim(x))
  expect_length(list.files(tempdir(), pattern = fixed_names), 0)
})

test_that("smooth_gifti writes the default surface to a per-call file", {
  check_wb()
  fixed_names <- "^(left|right)\\.surf\\.gii$"
  unlink(list.files(tempdir(), pattern = fixed_names, full.names = TRUE))
  x <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"], brainstructures = "left")
  x <- move_from_mwall(x)
  x$data$cortex_left[] <- seq(nrow(x$data$cortex_left))
  og_fname <- tempfile(fileext = ".func.gii")
  out_fname <- tempfile(fileext = ".func.gii")
  on.exit(unlink(c(og_fname, out_fname)))
  write_metric_gifti(x$data$cortex_left, og_fname, hemisphere = "left")
  suppressWarnings(smooth_gifti(og_fname, out_fname, hemisphere = "left"))
  out <- gifti::readgii(out_fname)$data[[1]]
  expect_equal(nrow(out), nrow(x$data$cortex_left))
  expect_false(isTRUE(all.equal(c(out), c(x$data$cortex_left))))
  expect_length(list.files(tempdir(), pattern = fixed_names), 0)
})

test_that("make_cortex writes the selected columns to a per-call file", {
  check_wb()
  unlink(list.files(tempdir(), pattern = "sel_idx", full.names = TRUE))
  sdir <- tempfile()
  dir.create(sdir)
  on.exit(unlink(sdir, recursive = TRUE))
  sep <- separate_cifti(
    ciftiTools.files()$cifti["dtseries"], brainstructures = "left", write_dir = sdir
  )
  full <- make_cortex(sep["cortexL"])
  out <- make_cortex(sep["cortexL"], idx = 2)
  expect_equal(c(out$data), c(full$data[, 2]))
  expect_length(list.files(tempdir(), pattern = "sel_idx"), 0)
})

test_that("make_subcort exports the label table to a per-call file", {
  check_wb()
  unlink(file.path(tempdir(), "temp.txt"))
  sdir <- tempfile()
  dir.create(sdir)
  on.exit(unlink(sdir, recursive = TRUE))
  cii_fname <- ciftiTools.files()$cifti["dscalar_ones"]
  sep <- separate_cifti(cii_fname, brainstructures = "subcortical", write_dir = sdir)
  out <- make_subcort(sep["subcortVol"], sep["subcortLabs"])
  x <- read_cifti(cii_fname, brainstructures = "subcortical")
  expect_equal(out$data, x$data$subcort, ignore_attr = TRUE)
  expect_equal(as.character(out$labels), as.character(x$meta$subcort$labels))
  expect_false(file.exists(file.path(tempdir(), "temp.txt")))
})

test_that("resample_surf accepts sphere files (issue #34)", {
  check_wb()
  tdir <- tempfile()
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE))
  surf <- read_surf(ciftiTools.files()$surf["left"])
  write_spheres("L32k.surf.gii", "R32k.surf.gii", 32492, write_dir = tdir)
  write_spheres("L1k.surf.gii", "R1k.surf.gii", 1000, write_dir = tdir)
  out <- resample_surf(
    surf, hemisphere = "left",
    sphere_original_fname = file.path(tdir, "L32k.surf.gii"),
    sphere_target_fname = file.path(tdir, "L1k.surf.gii")
  )
  expect_equal(out$vertices, resample_surf(surf, 1000, "left")$vertices)
  # A sphere not on the mesh of `surf`.
  expect_error(
    resample_surf(
      surf, 1000, "left",
      sphere_original_fname = file.path(tdir, "L1k.surf.gii")
    ),
    "same mesh"
  )
  expect_error(resample_surf(surf, hemisphere = "left"), "resamp_res")
})
