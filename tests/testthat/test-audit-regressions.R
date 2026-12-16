test_that("surface masking supports a result with no faces", {
  surf <- list(
    vertices = matrix(
      c(0, 0, 0, 1, 0, 0, 0, 1, 0),
      ncol = 3, byrow = TRUE
    ),
    faces = matrix(c(1, 2, 3), ncol = 3),
    hemisphere = "left"
  )
  class(surf) <- "surf"

  masked <- mask_surf(surf, c(1, 0, 0))
  expect_equal(masked$vertices, surf$vertices[1, , drop = FALSE])
  expect_equal(dim(masked$faces), c(0L, 3L))
  expect_true(is.surf(masked))
  expect_equal(surf_area(masked), 0)
  expect_length(surf_area(masked, by = "face"), 0)
})

test_that("vertex areas stay associated with their vertex indices", {
  vertices <- rbind(
    c(0, 0, 1),
    c(1, 0, 0),
    c(0, 0, -1),
    c(-0.5, sqrt(3) / 2, 0),
    c(-0.5, -sqrt(3) / 2, 0)
  )
  faces <- matrix(
    c(1, 2, 4, 1, 4, 5, 1, 5, 2, 3, 4, 2, 3, 5, 4, 3, 2, 5),
    ncol = 3, byrow = TRUE
  )
  surf <- list(vertices = vertices, faces = faces, hemisphere = "left")
  class(surf) <- "surf"

  face_areas <- surf_area(surf, by = "face")
  expected <- vapply(seq_len(nrow(vertices)), function(vertex) {
    sum(face_areas[rowSums(faces == vertex) > 0]) / 3
  }, numeric(1))

  expect_equal(surf_area(surf), expected)
})

test_that("surface border extraction ignores depth", {
  surf <- list(
    vertices = matrix(
      c(0, 0, 0, 1, 0, 0, 0, 1, 0),
      ncol = 3, byrow = TRUE
    ),
    faces = matrix(c(1, 2, 3), ncol = 3),
    hemisphere = "left"
  )
  class(surf) <- "surf"
  mask <- c(TRUE, FALSE, FALSE)

  expect_identical(
    edit_mask_surf(mask, surf = surf, do = "borders"),
    edit_mask_surf(mask, surf = surf, do = "borders", depth = Inf)
  )
})

test_that("removing an empty set of substructures is a no-op", {
  xifti <- as.xifti(
    subcortVol = matrix(c(3, 4), ncol = 1),
    subcortLabs = c(3, 4),
    subcortMask = array(TRUE, dim = c(2, 1, 1))
  )

  expect_identical(remove_xifti(xifti, remove_sub = character()), xifti)
})

test_that("metric GIFTIs reject empty data", {
  expect_error(
    ciftiTools:::as.metric_gifti(matrix(numeric(), nrow = 2, ncol = 0)),
    "at least one non-empty measurement"
  )
})

test_that("barycentric remapping does not require area surfaces", {
  xifti <- as.xifti(cortexL = matrix(1:4))
  xifti$meta$cifti$intent <- 3006
  remap_args <- NULL

  local_mocked_bindings(
    write_cifti = function(...) "mock.dscalar.nii",
    separate_cifti_wrapper = function(...) c(cortexL = "original.func.gii"),
    remap_cifti_wrapper = function(...) {
      remap_args <<- list(...)
      c(cortexL = "remapped.func.gii")
    },
    write_cifti_from_separate = function(...) invisible(NULL),
    read_xifti = function(...) xifti
  )

  result <- remap_cifti(
    xifti,
    remap_method = "barycentric",
    mwall_values = NULL,
    verbose = FALSE
  )

  expect_identical(result, xifti)
  expect_identical(remap_args$remap_method, "barycentric")
  expect_null(remap_args$areaL_original_fname)
  expect_null(remap_args$areaR_original_fname)

  expect_error(
    remap_cifti(
      xifti,
      remap_method = "adaptive",
      mwall_values = NULL,
      verbose = FALSE
    ),
    "areaL_original_fname"
  )
})

test_that("combine_xifti does not renumber data combined with a dlabel", {
  lab <- data.frame(
    Key = c(0, 1, 2), Red = c(1, 1, 0), Green = c(1, 0, 1), Blue = c(1, 0, 0),
    Alpha = c(0, 1, 1), row.names = c("None", "A", "B")
  )
  dl <- as.xifti(cortexL = matrix(c(0, 1, 2, 1), ncol = 1))
  dl$meta$cifti$intent <- 3007
  dl$meta$cifti$names <- "parc"
  dl$meta$cifti$labels <- list(parc = lab)
  expect_true(is.xifti(dl, messages = FALSE))

  # Values are a subset of the Keys: they must be kept as they are.
  ds <- as.xifti(cortexR = matrix(c(2, 2, 0, 2), ncol = 1))
  out <- combine_xifti(dl, ds)
  expect_equal(c(out$data$cortex_right), c(2, 2, 0, 2))
  expect_equal(out$meta$cifti$intent, 3007)

  # Values not in the label table: informative error, not silent remapping.
  ds_bad <- as.xifti(cortexR = matrix(c(0, 2, 3, 3), ncol = 1))
  expect_error(combine_xifti(dl, ds_bad), "not in the corresponding label table")
})

test_that("merge_xifti rejects inputs whose locations do not correspond", {
  a <- as.xifti(
    cortexL = matrix(1, 8, 1), cortexL_mwall = c(FALSE, FALSE, rep(TRUE, 8))
  )
  b <- as.xifti(
    cortexL = matrix(2, 8, 1), cortexL_mwall = c(rep(TRUE, 8), FALSE, FALSE)
  )
  expect_error(merge_xifti(a, b), "different medial wall mask")
  expect_equal(dim(merge_xifti(a, a)), c(8, 2))

  # A missing mask is the same as a mask without any medial wall vertices.
  full1 <- as.xifti(cortexL = matrix(1, 10, 1))
  full2 <- as.xifti(cortexL = matrix(2, 10, 1), cortexL_mwall = rep(TRUE, 10))
  expect_equal(dim(merge_xifti(full1, full2)), c(10, 2))

  expect_error(merge_xifti(), "No `'xifti'` objects")
})

test_that("merge_xifti does not return a dlabel with unlabeled columns", {
  lab <- data.frame(
    Key = c(0, 1), Red = c(1, 1), Green = c(1, 0), Blue = c(1, 0),
    Alpha = c(0, 1), row.names = c("None", "A")
  )
  dl <- as.xifti(cortexL = matrix(c(0, 1, 1, 0), ncol = 1))
  dl$meta$cifti$intent <- 3007
  dl$meta$cifti$names <- "parc"
  dl$meta$cifti$labels <- list(parc = lab)
  ds <- as.xifti(cortexL = matrix(c(0.5, 1, 2, 3), ncol = 1))

  expect_error(merge_xifti(dl, ds), "is a dlabel")
  out <- merge_xifti(dl, dl)
  expect_true(is.xifti(out, messages = FALSE))
  expect_length(out$meta$cifti$labels, 2)
})

test_that("apply_xifti works row-wise when the input has names or labels", {
  z <- as.xifti(
    cortexL = matrix(seq(30), 10, 3), col_names = c("a", "b", "c")
  )
  out <- apply_xifti(z, 1, mean)
  expect_true(is.xifti(out, messages = FALSE))
  expect_equal(c(out$data$cortex_left), rowMeans(matrix(seq(30), 10, 3)))
  expect_identical(out$meta$cifti$names, "Column 1")

  out <- apply_xifti(z, 1, quantile, c(.1, .9))
  expect_identical(out$meta$cifti$names, c("10%", "90%"))

  lab <- data.frame(
    Key = c(0, 1), Red = c(1, 1), Green = c(1, 0), Blue = c(1, 0),
    Alpha = c(0, 1), row.names = c("None", "A")
  )
  dl <- as.xifti(cortexL = matrix(c(0, 1, 1, 0, 1, 1), ncol = 2))
  dl$meta$cifti$intent <- 3007
  dl$meta$cifti$names <- c("p1", "p2")
  dl$meta$cifti$labels <- list(p1 = lab, p2 = lab)
  out <- apply_xifti(dl, 1, max)
  expect_true(is.xifti(out, messages = FALSE))
  expect_equal(out$meta$cifti$intent, 3006)
  expect_equal(c(out$data$cortex_left), c(0, 1, 1))
})

test_that("infer_resolution handles a hemisphere with data but no medial wall mask", {
  cl <- matrix(rnorm(40), 20, 2); cl[1:3, ] <- NA
  cr <- matrix(rnorm(40), 20, 2)
  xii <- as.xifti(cortexL = cl, cortexR = cr, HCP_32k_auto_mwall = FALSE)
  expect_equal(sum(!xii$meta$cortex$medial_wall_mask$left), 3)
  expect_null(xii$meta$cortex$medial_wall_mask$right)
  expect_equal(unname(infer_resolution(xii)), c(20, 20))

  # Unchanged behavior
  expect_equal(unname(infer_resolution(as.xifti(cortexL = cr))), c(20, 0))
  expect_equal(
    unname(infer_resolution(as.xifti(cortexL = cr, cortexR = cr[1:15, ]))),
    c(20, 15)
  )
})

test_that("read_dir is applied to the medial wall ROI files too", {
  tdir <- tempfile()
  dir.create(tdir)
  on.exit(unlink(tdir, recursive = TRUE))
  dat <- matrix(as.numeric(seq(16)), 8, 2)
  roi <- matrix(c(rep(1, 8), 0, 0), ncol = 1)
  write_metric_gifti(dat, file.path(tdir, "dat.L.func.gii"), "left")
  write_metric_gifti(roi, file.path(tdir, "roi.L.func.gii"), "left")

  xii <- read_xifti2(
    cortexL = "dat.L.func.gii", cortexL_mwall = "roi.L.func.gii",
    read_dir = tdir
  )
  expect_equal(dim(xii), c(8, 2))
  expect_equal(xii$meta$cortex$medial_wall_mask$left, c(rep(TRUE, 8), FALSE, FALSE))
})

test_that("newdata_xifti handles transposed data and a different number of columns", {
  z <- as.xifti(cortexL = matrix(rnorm(20), 10, 2), col_names = c("A", "B"))

  out <- suppressWarnings(
    newdata_xifti(z, t(as.matrix(z)), newnames = c("a", "b"))
  )
  expect_equal(out$data$cortex_left, z$data$cortex_left)
  expect_identical(out$meta$cifti$names, c("a", "b"))

  out <- newdata_xifti(z, matrix(1, 10, 4))
  expect_equal(dim(out), c(10, 4))
  expect_null(out$meta$cifti$names)
  expect_null(out$meta$cifti$misc$select)

  z$meta$cifti$intent <- 3006
  out <- newdata_xifti(z, matrix(1, 10, 4))
  expect_identical(out$meta$cifti$names, paste("Column", 1:4))
})

test_that("NA values do not demote a dlabel xifti to dscalar", {
  lab <- data.frame(
    Key = c(0, 1), Red = c(1, 1), Green = c(1, 0), Blue = c(1, 0),
    Alpha = c(0, 1), row.names = c("None", "A")
  )
  dl <- as.xifti(cortexL = matrix(c(0, 1, 1, 0, 1, 1), ncol = 2))
  dl$meta$cifti$intent <- 3007
  dl$meta$cifti$names <- c("p1", "p2")
  dl$meta$cifti$labels <- list(p1 = lab, p2 = lab)

  m <- as.matrix(dl); m[1, 1] <- NA
  expect_silent(out <- newdata_xifti(dl, m))
  expect_equal(out$meta$cifti$intent, 3007)

  dl$data$cortex_left[2, 2] <- NA
  expect_true(is.xifti(dl, messages = FALSE))
  expect_silent(out <- transform_xifti(dl, function(x) x))
  expect_equal(out$meta$cifti$intent, 3007)

  out <- replace_NA_with_label(dl, idx = 1)
  expect_equal(out$meta$cifti$intent, 3007)
  expect_true("NA" %in% rownames(out$meta$cifti$labels[[1]]))
})

test_that("is.xifti reports the brain structure with invalid label values", {
  lab <- data.frame(
    Key = c(0, 1), Red = c(1, 1), Green = c(1, 0), Blue = c(1, 0),
    Alpha = c(0, 1), row.names = c("None", "A")
  )
  dl <- as.xifti(
    cortexL = matrix(c(0, 1, 1, 0), ncol = 1),
    cortexR = matrix(c(0, 1, 1, 0), ncol = 1)
  )
  dl$meta$cifti$intent <- 3007
  dl$meta$cifti$names <- "parc"
  dl$meta$cifti$labels <- list(parc = lab)
  expect_true(is.xifti(dl, messages = FALSE))
  expect_true(is.xifti(unclass(dl), messages = FALSE))

  bad <- dl
  bad$data$cortex_right[2, 1] <- 9
  expect_message(ok <- is.xifti(bad), "right cortex data column 1")
  expect_false(ok)
})

test_that("is.xifti checks the number of column names", {
  expect_error(
    suppressMessages(as.xifti(cortexL = matrix(1, 5, 2), col_names = c("a", "b", "c")))
  )
  z <- as.xifti(cortexL = matrix(1, 5, 2), col_names = c("a", "b"))
  expect_true(is.xifti(z, messages = FALSE))
  z$meta$cifti$names <- "a"
  expect_false(is.xifti(z, messages = FALSE))
})

test_that("small_ROI is not reported as an invalid metadata field", {
  z <- suppressWarnings(as.xifti(
    cortexL = matrix(rnorm(6), 3, 2), cortexL_mwall = rep(c(TRUE, FALSE), c(3, 7))
  ))
  z$meta$cifti$intent <- 3006
  expect_true(isTRUE(z$meta$cifti$small_ROI))
  expect_no_message(expect_true(is.xifti(z)))
})

test_that("is.xifti returns FALSE for NA masks and malformed label tables", {
  z <- as.xifti(cortexL = matrix(1, 3, 1), cortexL_mwall = c(TRUE, TRUE, TRUE, FALSE))
  z$meta$cortex$medial_wall_mask$left[4] <- NA
  expect_false(is.xifti(z, messages = FALSE))

  lab <- data.frame(
    Key = c(0, 1), Red = c(1, 1), Green = c(1, 0), Blue = c(1, 0),
    Alpha = c(0, 1), row.names = c("None", "A")
  )
  dl <- as.xifti(
    cortexL = matrix(c(0, 1, 1, 0), ncol = 1),
    cortexR = matrix(c(0, 1, 1, 0), ncol = 1)
  )
  dl$meta$cifti$intent <- 3007
  dl$meta$cifti$names <- "parc"
  dl$meta$cifti$labels <- list(parc = lab)
  bad <- dl
  bad$meta$cifti$labels[[1]] <- cbind(lab, lab)
  expect_false(is.xifti(bad, messages = FALSE))
  bad$meta$cifti$labels[[1]] <- lab[, 1:4]
  expect_false(is.xifti(bad, messages = FALSE))
})

test_that("remove_xifti can remove everything", {
  mask <- array(FALSE, dim = c(3, 3, 3)); mask[1:2, 1:2, 1] <- TRUE
  labs <- factor(
    c("Amygdala-L", "Amygdala-L", "Caudate-R", "Caudate-R"),
    levels = substructure_table()$ciftiTools_Name
  )
  sx <- as.xifti(
    subcortVol = matrix(seq(8), 4, 2), subcortLabs = as.numeric(labs),
    subcortMask = mask
  )
  out <- remove_xifti(sx, remove_sub = "Amygdala-L")
  expect_equal(out$data$subcort, matrix(seq(8), 4, 2)[3:4, ])
  expect_equal(sum(out$meta$subcort$mask), 2)

  out <- remove_xifti(sx, remove_sub = c("Amygdala-L", "Caudate-R"))
  expect_null(out$data$subcort)
  expect_null(out$meta$subcort$mask)

  z <- as.xifti(cortexL = matrix(1, 5, 2), col_names = c("a", "b"))
  out <- remove_xifti(z, "cortex_left")
  expect_true(is.xifti(out, messages = FALSE))
  expect_null(out$meta$cifti$names)
})

test_that("format_path accepts several modes", {
  expect_equal(basename(format_path("a.txt", tempdir(), mode = c(0, 4))), "a.txt")
  expect_error(format_path("a.txt", file.path(tempdir(), "no_such_dir"), mode = 4), " is not readable")
})

test_that("as.xifti accepts a surface file path", {
  surfL_fname <- ciftiTools.files()$surf["left"]
  xii <- as.xifti(surfL = surfL_fname)
  expect_true(is.surf(xii$surf$cortex_left))
})

test_that("make_cortex infers the medial wall from mwall_values", {
  dat <- matrix(as.numeric(seq(12)), 6, 2)
  dat[1, ] <- NA; dat[2, ] <- NaN; dat[3, 1] <- NA; dat[4, ] <- 0
  expect_equal(make_cortex(dat, mwall_values = c(NA, NaN))$mwall, c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE))
  expect_equal(make_cortex(dat, mwall_values = NA)$mwall, c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE))
  expect_equal(make_cortex(dat, mwall_values = c(0, NaN))$mwall, c(TRUE, FALSE, TRUE, FALSE, TRUE, TRUE))
  expect_error(make_cortex(matrix("a", 5, 2)), "numeric matrix")
})

test_that("make_subcort validates dimensions and labels", {
  mask <- array(FALSE, dim = c(3, 3, 3)); mask[1:2, 1:2, 1] <- TRUE
  vv <- matrix(as.numeric(seq(8)), 4, 2)

  # Label names, as numbers, CIFTI names, or ciftiTools names.
  out <- make_subcort(vv, c(5, 5, 9, 9), mask)
  expect_equal(as.character(out$labels), rep(c("Amygdala-L", "Caudate-R"), each = 2))
  out2 <- make_subcort(vv, factor(rep(c("Amygdala-L", "Caudate-R"), each = 2)), mask)
  expect_identical(out2$labels, out$labels)
  out2 <- make_subcort(vv, rep(c("AMYGDALA_LEFT", "CAUDATE_RIGHT"), each = 2), mask)
  expect_identical(out2$labels, out$labels)
  expect_error(make_subcort(vv, rep(c("Amygdala-L", "My ROI"), each = 2), mask), "My ROI")

  # Zero labels inside the mask.
  expect_error(make_subcort(vv, c(0, 5, 9, 9), mask), "zero for 1 voxel")

  # Volumes that are not in the same space as the mask.
  vol <- array(1, dim = c(3, 3, 3, 2))
  labs <- array(0, dim = c(3, 3, 2)); labs[1:2, 1:2, 1] <- 5
  expect_error(make_subcort(vol, labs, mask), "dimensions")
  labs <- array(0, dim = c(3, 3, 3)); labs[1:2, 1:2, 1] <- 5
  expect_equal(dim(make_subcort(vol, labs)$data), c(4, 2))
})

test_that("convert_to_dlabel maps values and keeps NA and NaN", {
  z <- as.xifti(
    cortexL = matrix(c(1.5, 2, 3, NaN, NA, 2), ncol = 1), mwall_values = NULL
  )
  for (lv in list(NULL, c(1.5, 2, 3))) {
    out <- c(convert_to_dlabel(z, levels_old = lv)$data$cortex_left)
    expect_equal(out[c(1, 2, 3, 6)], c(1, 2, 3, 2))
    expect_true(is.nan(out[4]))
    expect_true(is.na(out[5]) && !is.nan(out[5]))
  }
  out <- convert_to_dlabel(z, levels_old = c(3, 2, 1.5), levels = c(7, 7, 9))
  expect_equal(c(out$data$cortex_left)[c(1, 2, 3, 6)], c(9, 7, 7, 7))
  expect_error(convert_to_dlabel(z, levels_old = c(1.5, 2)), "not in `levels_old`: 3")

  # Re-level an existing dlabel with an extra, unused level.
  dl <- convert_to_dlabel(
    z, levels_old = c(1.5, 2, 3), levels = c(0, 1, 2), labels = c("1.5", "2", "3")
  )
  out <- convert_to_dlabel(dl, levels_old = c(0, 1, 2, 3), levels = c(0, 1, 2, 3))
  expect_equal(rownames(out$meta$cifti$labels[[1]]), c("1.5", "2", "3", "3.1"))
})

test_that("print.summary.xifti reports counts correctly", {
  mask <- array(FALSE, dim = c(3, 3, 3)); mask[1:2, 1:2, 1] <- TRUE
  z <- as.xifti(
    cortexL = matrix(1, 5, 1), cortexL_mwall = rep(TRUE, 5),
    subcortVol = matrix(1, 4, 1), subcortLabs = c(5, 5, 9, 9), subcortMask = mask
  )
  z$meta$cortex$medial_wall_mask$left <- rep(TRUE, 5)
  out <- capture.output(print(summary(z)))
  expect_false(any(grepl("NA medial wall", out)))
  expect_true(any(grepl("0 medial wall vertices", out)))
  expect_false(any(grepl("Cortex-L", out)))
  expect_true(any(grepl("Amygdala-L (2)", out, fixed = TRUE)))
})

test_that("set_names_xifti gives a clear error for unsupported intents", {
  z <- as.xifti(cortexL = matrix(1, 5, 2))
  expect_error(set_names_xifti(z, c("a", "b")), "must have intent")
  z$meta$cifti$intent <- 3001
  expect_error(set_names_xifti(z, c("a", "b")), "must have intent")
})

test_that("layerwise imputation changes the subcortex", {
  line_xii <- function(vals, in_mask = rep(TRUE, length(vals))) {
    as.xifti(
      subcortVol = matrix(vals, ncol = 1), subcortLabs = rep(5, length(vals)),
      subcortMask = array(in_mask, dim = c(length(in_mask), 1, 1))
    )
  }
  out <- impute_xifti(line_xii(c(2, NA, 6, 6, 6)), method = "layerwise", smooth = FALSE)
  expect_equal(c(out$data$subcort), c(2, 4, 6, 6, 6))
})

test_that("layerwise imputation with a mask reaches the inner layers", {
  line_xii <- function(vals, in_mask = rep(TRUE, length(vals))) {
    as.xifti(
      subcortVol = matrix(vals, ncol = 1), subcortLabs = rep(5, length(vals)),
      subcortMask = array(in_mask, dim = c(length(in_mask), 1, 1))
    )
  }
  # The outer layer gets the same values it had before.
  out <- impute_xifti(
    line_xii(c(2, 2, 7, 7, 7)), mask = c(FALSE, TRUE, TRUE, TRUE, FALSE),
    method = "layerwise", smooth = FALSE
  )
  expect_equal(c(out$data$subcort), c(2, 2, 4.5, 7, 7))

  octa <- structure(list(
    vertices = rbind(c(1,0,0), c(-1,0,0), c(0,1,0), c(0,-1,0), c(0,0,1), c(0,0,-1)),
    faces = rbind(
      c(1,3,5), c(3,2,5), c(2,4,5), c(4,1,5), c(3,1,6), c(2,3,6), c(4,2,6), c(1,4,6)
    ),
    hemisphere = "left"
  ), class = "surf")
  x <- as.xifti(
    cortexL = matrix(c(100, 7, 7, 7, 7, 7), ncol = 1), surfL = octa,
    mwall_values = NULL
  )
  out <- impute_xifti(
    x, mask = c(TRUE, FALSE, TRUE, TRUE, TRUE, TRUE),
    method = "layerwise", smooth = FALSE
  )
  expect_equal(c(out$data$cortex_left), rep(7, 6))
})

test_that("Laplacian imputation handles NA neighbors and isolated regions", {
  skip_if_not_installed("Matrix")
  line_xii <- function(vals, in_mask = rep(TRUE, length(vals))) {
    as.xifti(
      subcortVol = matrix(vals, ncol = 1), subcortLabs = rep(5, length(vals)),
      subcortMask = array(in_mask, dim = c(length(in_mask), 1, 1))
    )
  }
  # Two voxels which are not connected to any voxel with a value.
  x <- line_xii(c(1, NA, 3, NA, NA), c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, TRUE))
  out <- c(impute_xifti(x, method = "laplacian")$data$subcort)
  expect_equal(out[1:3], c(1, 2, 3))
  expect_true(all(is.nan(out[4:5])))

  # A neighbor which is `NA`, and is not being imputed.
  x <- line_xii(c(NA, 9, 5, 9, 9))
  out <- impute_xifti(x, mask = c(FALSE, TRUE, FALSE, FALSE, FALSE), method = "laplacian")
  expect_equal(c(out$data$subcort), c(NA, 5, 5, 9, 9))

  # Each imputed value is the mean of its neighbors. Columns with the same and
  #   with different locations to impute.
  octa <- structure(list(
    vertices = rbind(c(1,0,0), c(-1,0,0), c(0,1,0), c(0,-1,0), c(0,0,1), c(0,0,-1)),
    faces = rbind(
      c(1,3,5), c(3,2,5), c(2,4,5), c(4,1,5), c(3,1,6), c(2,3,6), c(4,2,6), c(1,4,6)
    ),
    hemisphere = "left"
  ), class = "surf")
  dat <- cbind(c(NA, 7, NA, NA, NA, 3), c(NA, 2, NA, NA, NA, 9), c(1, 2, 3, NA, 5, 6))
  x <- as.xifti(cortexL = dat, surfL = octa, mwall_values = NULL)
  out <- impute_xifti(x, method = "laplacian")$data$cortex_left
  opposite <- c(2, 1, 4, 3, 6, 5)
  for (cc in seq(3)) {
    expect_false(anyNA(out[, cc]))
    expect_equal(out[!is.na(dat[, cc]), cc], dat[!is.na(dat[, cc]), cc])
    for (vv in which(is.na(dat[, cc]))) {
      expect_equal(out[vv, cc], mean(out[-c(vv, opposite[vv]), cc]))
    }
  }
})

test_that("impute_xifti does not change the metadata", {
  svol <- matrix(c(2, NA, 6, 6, 6), ncol = 1)
  smask <- array(TRUE, dim = c(5, 1, 1))
  x <- as.xifti(
    cortexL = matrix(c(0, 1, 1, 0), ncol = 1),
    subcortVol = svol, subcortLabs = rep(5, 5), subcortMask = smask,
    mwall_values = NULL
  )
  out <- impute_xifti(x, method = "layerwise", smooth = FALSE)
  expect_null(out$meta$cortex$medial_wall_mask$left)
  expect_equal(c(out$data$subcort), c(2, 4, 6, 6, 6))

  xl <- as.xifti(
    cortexL = matrix(c(0, 1, 1, 0), ncol = 1),
    cortexL_mwall = c(TRUE, TRUE, FALSE, TRUE, TRUE),
    subcortVol = svol, subcortLabs = rep(5, 5), subcortMask = smask,
    mwall_values = NULL
  )
  xl <- convert_to_dlabel(xl)
  out <- suppressWarnings(impute_xifti(xl, method = "layerwise", smooth = FALSE))
  expect_identical(out$meta$cifti$labels, xl$meta$cifti$labels)
  expect_identical(
    out$meta$cortex$medial_wall_mask$left, xl$meta$cortex$medial_wall_mask$left
  )
})

test_that("move_from_mwall only adds a label when needed", {
  xl <- convert_to_dlabel(as.xifti(
    cortexL = matrix(c(0, 1, 1, 0), ncol = 1),
    cortexL_mwall = c(TRUE, TRUE, FALSE, TRUE, TRUE), mwall_values = NULL
  ))
  out <- move_from_mwall(xl)
  expect_equal(nrow(out$meta$cifti$labels[[1]]), 3)
  expect_equal(c(out$data$cortex_left), c(1, 2, NA, 2, 1))
  expect_error(move_from_mwall(xl, value = 5, name = "1"), "already a label named")

  # No medial wall vertices.
  xl2 <- xl
  xl2$meta$cortex$medial_wall_mask$left <- rep(TRUE, 4)
  out <- move_from_mwall(xl2)
  expect_identical(out$meta$cifti$labels, xl2$meta$cifti$labels)
  expect_null(out$meta$cortex$medial_wall_mask$left)
})

test_that("parc_add_subcortex keeps the keys of the cortical parcellation", {
  parc <- convert_to_dlabel(
    as.xifti(cortexL = matrix(c(0, 5, 7, 5), ncol = 1), mwall_values = NULL),
    levels_old = c(0, 5, 7), levels = c(0, 5, 7), labels = c("None", "A", "B")
  )
  mask <- array(FALSE, dim = c(3, 3, 3)); mask[1:2, 1:2, 1] <- TRUE
  parc_sub <- convert_to_dlabel(
    as.xifti(
      subcortVol = matrix(c(1, 1, 2, 2), ncol = 1),
      subcortLabs = c(5, 5, 9, 9), subcortMask = mask
    ),
    levels_old = c(1, 2), levels = c(1, 2), labels = c("S1", "S2"),
    add_white = FALSE
  )
  out <- withVisible(parc_add_subcortex(parc, parc_sub))
  expect_true(out$visible)
  out <- out$value
  expect_equal(c(out$data$cortex_left), c(0, 5, 7, 5))
  expect_equal(c(out$data$subcort), c(8, 8, 9, 9))
  expect_equal(out$meta$cifti$labels[[1]]$Key, c(0, 5, 7, 8, 9))
  expect_equal(rownames(out$meta$cifti$labels[[1]]), c("None", "A", "B", "S1", "S2"))
})

test_that("parc_mean_mat uses the keys of the label table", {
  parc <- convert_to_dlabel(
    as.xifti(cortexL = matrix(c(7, 5, 7, 5, 9, NA), ncol = 1), mwall_values = NULL),
    levels_old = c(5, 7, 9), levels = c(5, 7, 9), labels = c("A", "B", "C")
  )
  pmat <- parc_mean_mat(parc)
  expect_equal(dim(pmat), c(3, 6))
  expect_equal(c(pmat %*% c(1, 2, 3, 4, 5, 6)), c(3, 2, 5))
})

test_that("apply_parc accepts a vector of keys", {
  x <- as.xifti(cortexL = matrix(as.numeric(1:8), 4, 2), mwall_values = NULL)
  out <- apply_parc(x, c(9, 9, 3, 3))
  expect_equal(rownames(out), c("3", "9"))
  expect_equal(unname(out), rbind(c(3.5, 7.5), c(1.5, 5.5)))
  expect_error(apply_parc(x, c(9, 9, 3)), "locations")
  expect_error(apply_parc(x, c(9, 9, 3, 3), return_as = "xifti"), "requires")
  expect_error(apply_parc(x, "a"), "numeric vector of keys")

  parc <- convert_to_dlabel(
    as.xifti(cortexL = matrix(c(9, 9, 3, 3), ncol = 1), mwall_values = NULL),
    levels_old = c(3, 9), levels = c(3, 9), labels = c("A", "B")
  )
  out2 <- apply_parc(x, parc)
  expect_equal(unname(out2), unname(out))
  expect_equal(rownames(out2), c("A", "B"))
})

test_that("aliases have the same arguments as the functions they wrap", {
  for (f in list(as_xifti, as.cifti, as_cifti)) {
    expect_identical(formals(f), formals(as.xifti))
  }
  for (f in list(resampleGIfTI, resamplegii)) {
    expect_identical(formals(f), formals(resample_gifti))
  }
  x <- as_xifti(cortexL = matrix(1, 5, 2), col_names = c("a", "b"))
  expect_identical(x$meta$cifti$names, c("a", "b"))
})

test_that("mask utilities handle vertices which are not in any face", {
  surf <- structure(list(
    vertices = rbind(c(0,0,0), c(2,0,0), c(0,2,0), c(2,2,0), c(5,5,5)),
    faces = rbind(c(1, 2, 3), c(2, 3, 4)), hemisphere = "left"
  ), class = "surf")
  out <- dilate_mask_surf(c(FALSE, FALSE, FALSE, TRUE, TRUE), surf = surf)
  expect_identical(out, c(FALSE, TRUE, TRUE, TRUE, TRUE))
  out <- dist_from_mask_surf(surf$faces, c(TRUE, FALSE, FALSE, FALSE, FALSE), 2)
  expect_length(out, 5)
})

test_that("parc_borders checks the surface resolution", {
  faces <- rbind(c(1, 2, 3), c(2, 3, 4))
  expect_identical(parc_borders(c(1, 1, 1, 2), faces), c(FALSE, TRUE, TRUE, TRUE))
  expect_error(parc_borders(c(1, 1, 2), faces), "vertices")
  surf <- list(vertices = matrix(0, 5, 3), faces = faces)
  expect_error(parc_borders(c(1, 1, 1, 2), surf), "vertices")
})

test_that("mask_surf renumbers the faces", {
  octa <- structure(list(
    vertices = rbind(c(1,0,0), c(-1,0,0), c(0,1,0), c(0,-1,0), c(0,0,1), c(0,0,-1)),
    faces = rbind(
      c(1,3,5), c(3,2,5), c(2,4,5), c(4,1,5), c(3,1,6), c(2,3,6), c(4,2,6), c(1,4,6)
    ),
    hemisphere = "left"
  ), class = "surf")
  out <- mask_surf(octa, c(TRUE, FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_equal(out$vertices, octa$vertices[c(1, 3, 4, 5), ])
  expect_equal(unname(out$faces), rbind(c(1, 2, 4), c(3, 1, 4)))
})

test_that("surf_area gives the area of each vertex", {
  octa <- structure(list(
    vertices = rbind(c(1,0,0), c(-1,0,0), c(0,1,0), c(0,-1,0), c(0,0,1), c(0,0,-1)),
    faces = rbind(
      c(1,3,5), c(3,2,5), c(2,4,5), c(4,1,5), c(3,1,6), c(2,3,6), c(4,2,6), c(1,4,6)
    ),
    hemisphere = "left"
  ), class = "surf")
  expect_equal(surf_area(octa, "vertex"), rep(4 * (sqrt(3) / 2) / 3, 6))
  # Irregular: a vertex in one face, and a vertex in no faces.
  surf <- structure(list(
    vertices = rbind(c(0,0,0), c(2,0,0), c(0,2,0), c(2,2,0), c(5,5,5)),
    faces = rbind(c(1, 2, 3), c(2, 4, 3)), hemisphere = "left"
  ), class = "surf")
  expect_equal(surf_area(surf, "face"), c(2, 2))
  expect_equal(surf_area(surf, "vertex"), c(2, 4, 4, 2, 0) / 3)
})

test_that("resample_gifti asks for the target vertex area metric", {
  expect_error(
    resample_gifti(
      ciftiTools.files()$surf["left"], tempfile(fileext = ".func.gii"),
      hemisphere = "left", file_type = "metric", resamp_res = 1000,
      resamp_method = "adaptive", area_original_fname = "a.shape.gii"
    ),
    "area_target_fname"
  )
})

test_that("the series exponent is applied to the time metadata", {
  xml <- structure(
    list(), SeriesStart = "1440", SeriesStep = "720", SeriesUnit = "SECOND",
    SeriesExponent = "-3"
  )
  out <- get_intn_meta_from_cifti_xml(xml, 3002)
  expect_equal(out$time_start, 1.44)
  expect_equal(out$time_step, 0.72)
  expect_equal(out$time_unit, "second")
  attr(xml, "SeriesExponent") <- NULL
  expect_equal(get_intn_meta_from_cifti_xml(xml, 3002)$time_step, 720)
})

test_that("empty CIFTI metadata values are read as empty strings", {
  xml <- list(
    list(Name = list("A"), Value = list()),
    list(Name = list("B"), Value = list("b"))
  )
  expect_identical(get_misc_meta_from_cifti_xml(xml), list(A = "", B = "b"))
})

test_that("write_cifti does not write non-label data to a dlabel file", {
  x <- as.xifti(cortexL = matrix(c(1.5, 2, 3, 2), ncol = 1), mwall_values = NULL)
  expect_error(write_cifti(x, tempfile(fileext = ".dlabel.nii")), "convert_xifti")
})

test_that("unvec_vol keeps the dimensions of the mask", {
  mask <- array(c(TRUE, FALSE, TRUE), dim = c(3, 1, 1))
  expect_identical(unvec_vol(c(5, 6), mask, fill = 0), array(c(5, 0, 6), dim = c(3, 1, 1)))
  out <- unvec_vol(cbind(c(5, 6), c(7, 8)), mask, fill = NA)
  expect_identical(unvec_vol(data.frame(a = c(5, 6), b = c(7, 8)), mask, fill = NA), out)
  expect_identical(out, array(c(5, NA, 6, 7, NA, 8), dim = c(3, 1, 1, 2)))
  mask <- array(FALSE, dim = c(2, 3, 2)); mask[c(2, 5, 12)] <- TRUE
  out <- unvec_vol(c(1, 2, 3), mask, fill = 0)
  expect_identical(dim(out), c(2L, 3L, 2L))
  expect_identical(out[mask], c(1, 2, 3))
  expect_identical(sum(out[!mask]), 0)
})

test_that("large label keys are not written in scientific notation", {
  label_table <- data.frame(
    Key = c(0, 100000), Red = c(1, 0), Green = c(1, 0.5), Blue = c(1, 0),
    Alpha = c(0, 1), row.names = c("None", "Big")
  )
  fname <- tempfile(fileext = ".txt")
  on.exit(unlink(fname))
  write_label_table(label_table, fname)
  expect_identical(readLines(fname), c("None", "0 255 255 255 0", "Big", "100000 0 128 0 255"))
})

test_that("suppress_msgs must be logical", {
  old <- options(ciftiTools_suppress_msgs = TRUE)
  on.exit(options(old))
  expect_error(ciftiTools.setOption("suppress_msgs", "yes"), "TRUE")
  expect_true(ciftiTools.getOption("suppress_msgs"))
})

test_that("transform_xifti validates idx for binary functions", {
  x <- as.xifti(cortexL = matrix(1, 4, 2), mwall_values = NULL)
  expect_error(transform_xifti(x, `+`, 1, idx = 5), "column indices")
  expect_error(transform_xifti(x, abs, idx = 5), "column indices")
  out <- transform_xifti(x, `+`, 1, idx = 2)
  expect_equal(out$data$cortex_left, cbind(rep(1, 4), rep(2, 4)))
  # Negative and logical indices still work.
  expect_equal(transform_xifti(x, `+`, 1, idx = -1)$data$cortex_left, out$data$cortex_left)
  expect_equal(transform_xifti(x, `+`, 1, idx = c(FALSE, TRUE))$data$cortex_left, out$data$cortex_left)
  expect_error(transform_xifti(x, `+`, 1, idx = c(TRUE, TRUE, TRUE)), "column indices")
})

test_that("use_color_pal handles infinite values", {
  pal <- data.frame(color = c("blue", "white", "red"), value = c(-1, 0, 1))
  expect_identical(
    use_color_pal(c(-Inf, -1, -0.6, -0.4, 0, 0.6, 2, Inf, NA), pal),
    c("blue", "blue", "blue", "white", "white", "red", "red", "red", "white")
  )
})

test_that("all_integers handles edge cases", {
  expect_true(expect_silent(all_integers(numeric(0))))
  expect_true(all_integers(c(1, 2, -3)))
  expect_false(all_integers(c(1, 2.5)))
  expect_false(all_integers(c(1, NA)))
  expect_false(all_integers(c(1, Inf)))
  expect_false(all_integers("a"))
})

test_that("is.surf rejects a length-two hemisphere", {
  s <- list(vertices = matrix(0, 3, 3), faces = matrix(1:3, 1), hemisphere = c("left", "right"))
  expect_false(suppressMessages(is.surf(s)))
  s$hemisphere <- "left"
  expect_true(is.surf(s))
})

test_that("transform_xifti rejects different subcortical masks", {
  m1 <- array(FALSE, c(3, 3, 3)); m1[1:2, 1, 1] <- TRUE
  m2 <- array(FALSE, c(3, 3, 3)); m2[2:3, 3, 3] <- TRUE
  labs <- factor(rep("Thalamus-L", 2), levels = substructure_table()$ciftiTools_Name)
  mk <- function(m) as.xifti(subcortVol = matrix(1:2, 2, 1), subcortLabs = labs, subcortMask = m)
  expect_error(transform_xifti(mk(m1), `+`, mk(m2)), "different subcortical masks")
  out <- transform_xifti(mk(m1), `+`, mk(m1))
  expect_equal(c(out$data$subcort), c(2, 4))
})

test_that("write_metric_gifti keeps the hemisphere of a gifti", {
  skip_if_not_installed("gifti")
  f1 <- tempfile(fileext = ".func.gii"); f2 <- tempfile(fileext = ".func.gii")
  f3 <- tempfile(fileext = ".func.gii")
  write_metric_gifti(matrix(rnorm(8), 4, 2), f1, hemisphere = "right")
  g <- gifti::readgii(f1)
  expect_equal(unname(g$file_meta["AnatomicalStructurePrimary"]), "CortexRight")
  write_metric_gifti(g, f2)
  expect_equal(unname(gifti::readgii(f2)$file_meta["AnatomicalStructurePrimary"]), "CortexRight")
  write_metric_gifti(g, f3, hemisphere = "left")
  expect_equal(unname(gifti::readgii(f3)$file_meta["AnatomicalStructurePrimary"]), "CortexLeft")
})

test_that("make_xifti reports how the left and right label tables differ", {
  fL <- tempfile(fileext = ".label.gii"); fR <- tempfile(fileext = ".label.gii")
  on.exit(unlink(c(fL, fR)))
  mk <- function(keys, names) data.frame(
    Key = keys, Red = 1, Green = 0, Blue = 0, Alpha = 1, row.names = names
  )
  wr <- function(dat, f, hemi, lt) write_metric_gifti(
    matrix(as.integer(dat), ncol = 1), f, hemi,
    intent = "LABEL", data_type = "INT32", label_table = lt
  )
  wr(c(0, 1, 1, 0), fL, "left", mk(c(0, 1), c("???", "A")))

  # Key 2 is only in the right table.
  wr(c(0, 2, 2, 0), fR, "right", mk(c(0, 2), c("???", "B")))
  expect_warning(
    x <- make_xifti(cortexL = fL, cortexR = fR),
    "not in it, so they will not have a label: 2\\."
  )
  expect_equal(rownames(x$meta$cifti$labels[[1]]), c("???", "A"))

  # Key 1 has another name in the right table.
  wr(c(0, 1, 1, 0), fR, "right", mk(c(0, 1), c("???", "B")))
  expect_warning(
    make_xifti(cortexL = fL, cortexR = fR),
    "different label name or color in the right cortex label table: 1\\."
  )

  # Identical tables, or a label table for only one hemisphere: no warning.
  wr(c(0, 1, 1, 0), fR, "right", mk(c(0, 1), c("???", "A")))
  expect_no_warning(make_xifti(cortexL = fL, cortexR = fR))
  write_metric_gifti(matrix(c(0, 1, 1, 0), ncol = 1), fR, "right")
  expect_no_warning(x <- make_xifti(cortexL = fL, cortexR = fR))
  expect_equal(rownames(x$meta$cifti$labels[[1]]), c("???", "A"))
})
