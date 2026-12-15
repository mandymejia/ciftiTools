# Regression tests for I/O fixes which do not require the Connectome Workbench.

test_that("write_xifti2 writes a valid label GIFTI without the ROI", {
  x <- load_parc()
  mwall <- rep(TRUE, nrow(x$data$cortex_left))
  mwall[seq(10)] <- FALSE
  x$data$cortex_left <- x$data$cortex_left[mwall,,drop=FALSE]
  x$meta$cortex$medial_wall_mask$left <- mwall
  stopifnot(is.xifti(x, messages=FALSE))
  tdir <- tempfile("audit_io2_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))

  # The medial wall used to be written as `NA`, which is not valid.
  expect_warning(
    sep <- write_xifti2(
      x, brainstructures="left", ROI_brainstructures=NULL,
      write_dir=tdir, verbose=FALSE
    ),
    "medial wall"
  )
  expect_false(any(grepl("NA", readLines(sep["cortexL"]), fixed=TRUE)))
  gii <- gifti::readgii(sep["cortexL"])
  expect_false(anyNA(gii$data[[1]]))
  expect_equal(
    as.vector(gii$data[[1]])[mwall], as.vector(x$data$cortex_left)
  )

  # With the ROI: no warning.
  expect_warning(
    write_xifti2(x, brainstructures="left", write_dir=tdir, verbose=FALSE), NA
  )
})

test_that("read_surf reads a GIFTI whose first vertex is not in any face", {
  surf <- load_surf("left")
  # Prepend a vertex which is not used by any face.
  surf$vertices <- rbind(c(0, 0, 0), surf$vertices)
  surf$faces <- surf$faces + 1L
  stopifnot(is.surf(surf))
  out_fname <- tempfile(fileext = ".surf.gii")
  on.exit(unlink(out_fname))
  write_surf_gifti(surf, out_fname, "left")

  # From the file, and from the "gifti" object.
  expect_equal(read_surf(out_fname)$faces, surf$faces)
  expect_equal(read_surf(gifti::readgii(out_fname))$faces, surf$faces)
  # A "surf" is left as-is.
  expect_equal(read_surf(surf)$faces, surf$faces)
})

test_that("Integers too large for INT32 are written to a GIFTI as FLOAT32", {
  dat <- matrix(c(3e9, 1, 2, -2^31, 5, 6), ncol=2)
  expect_warning(gii <- ciftiTools:::as.metric_gifti(dat), NA)
  expect_true(all(gii$data_info$DataType == "NIFTI_TYPE_FLOAT32"))
  expect_false(anyNA(unlist(gii$data)))

  out_fname <- tempfile(fileext = ".func.gii")
  on.exit(unlink(out_fname))
  expect_warning(write_metric_gifti(dat, out_fname), NA)
  expect_equal(
    do.call(cbind, gifti::readgii(out_fname)$data), dat, ignore_attr=TRUE
  )

  # Smaller integers are still INT32.
  gii <- ciftiTools:::as.metric_gifti(matrix(c(1, 2, .Machine$integer.max)))
  expect_true(all(gii$data_info$DataType == "NIFTI_TYPE_INT32"))
  expect_equal(as.vector(gii$data[[1]]), c(1L, 2L, .Machine$integer.max))
})

test_that("get_wb_cmd_path does not find the same executable twice", {
  skip_on_os("windows")
  # A mock of the macOS app bundle.
  # (`get_wb_cmd_path` removes repeated slashes.)
  app <- file.path(
    gsub("(/)+", "/", tempfile("audit_io2_")), "ConnectomeWorkbench.app"
  )
  on.exit(unlink(dirname(app), recursive=TRUE))
  bin_dir <- file.path(app, "Contents", "usr", "bin")
  dir.create(bin_dir, recursive=TRUE)
  file.create(file.path(bin_dir, "wb_command"))
  wb_cmd <- file.path(bin_dir, "wb_command")

  # If the Workbench is also in "~/Applications" there is a warning about
  #   several executables. But this one should be listed only once.
  msgs <- character(0)
  withCallingHandlers(
    capture.output(out <- get_wb_cmd_path(app)),
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w)); invokeRestart("muffleWarning")
    }
  )
  n_found <- lengths(regmatches(msgs, gregexpr(wb_cmd, msgs, fixed=TRUE)))
  expect_true(all(n_found <= 1))
  expect_equal(out, wb_cmd)
})

test_that("as.metric_gifti makes one data entry per column", {
  dat <- matrix(c(1.5, NA, 3, 4, 5, 6, 7, 8), ncol=4)
  colnames(dat) <- letters[1:4]
  gii <- ciftiTools:::as.metric_gifti(dat)
  expect_equal(length(gii$data), 4)
  expect_equal(names(gii$data), rep("unknown", 4))
  for (ii in seq(4)) {
    expect_identical(gii$data[[ii]], matrix(unname(dat[,ii]), ncol=1))
  }
  # A vector is one column.
  gii <- ciftiTools:::as.metric_gifti(c(1.5, 2, 3))
  expect_identical(gii$data, list(unknown=matrix(c(1.5, 2, 3), ncol=1)))
})
