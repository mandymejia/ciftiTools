# Regression tests for the I/O fixes from the package audit.

check_wb <- function() {
  if (is.null(ciftiTools.getOption("wb_path"))) {
    skip("Connectome Workbench is not available.")
  }
}

test_that("resample_cifti_from_template handles single-hemisphere CIFTI files", {
  check_wb()
  tdir <- tempfile(); dir.create(tdir); on.exit(unlink(tdir, recursive = TRUE))
  fnames <- ciftiTools.files()$cifti
  xii6 <- read_cifti(fnames["dscalar"])
  xii1 <- remove_xifti(read_cifti(fnames["dscalar_ones"]), "subcortical")
  f <- function(x) file.path(tdir, paste0(x, ".dscalar.nii"))
  write_cifti(xii6, f("B6"), verbose = FALSE)
  write_cifti(remove_xifti(xii6, "cortex_right"), f("L6"), verbose = FALSE)
  write_cifti(xii1, f("B1"), verbose = FALSE)
  write_cifti(remove_xifti(xii1, "cortex_right"), f("L1"), verbose = FALSE)
  write_cifti(remove_xifti(xii1, "cortex_left"), f("R1"), verbose = FALSE)

  # No Workbench command should fail (they used to, for the absent hemisphere).
  expect_no_warning(resample_cifti_from_template(f("L6"), f("L1"), f("out")))
  out <- read_cifti(f("out"))
  expect_equal(nrow(out$data$cortex_left), nrow(xii1$data$cortex_left))
  expect_null(out$data$cortex_right)

  # The result has the brainstructures of the template.
  resample_cifti_from_template(f("B6"), f("R1"), f("out2"))
  out <- read_cifti(f("out2"))
  expect_null(out$data$cortex_left)
  expect_equal(nrow(out$data$cortex_right), nrow(xii1$data$cortex_right))
  expect_error(
    resample_cifti_from_template(f("L6"), f("B1"), f("out3")),
    "in the template CIFTI but not in the original"
  )
})

test_that("run_wb_cmd raises an error when the Workbench command fails", {
  check_wb()
  expect_error(run_wb_cmd("-not-a-command"), "failed with exit status")
  expect_error(run_wb_cmd("-not-a-command", intern = FALSE), "-not-a-command")
  # The Workbench error message is included.
  expect_error(
    run_wb_cmd("-nifti-information /not/a/file.nii -print-header"),
    "The Workbench output was"
  )

  # Successful commands.
  f <- ciftiTools.files()$cifti["dscalar"]
  out <- run_wb_cmd(
    paste("-nifti-information", sys_path(f), "-print-header"),
    ignore.stdout = FALSE, ignore.stderr = TRUE
  )
  expect_true(any(grepl("intent_code", out)))
  expect_true(run_wb_cmd("-version", intern = FALSE, ignore.stdout = TRUE))
  expect_identical(run_wb_cmd("-version", ignore.stdout = TRUE), character(0))
})

test_that("CIFTI rows are matched to brain models by their offsets", {
  bm <- function(body, structure, offset, ...) {
    do.call("structure", c(
      list(body), list(
        IndexOffset = as.character(offset),
        BrainStructure = paste0("CIFTI_STRUCTURE_", structure), ...
      )
    ))
  }
  # Brain models not in the usual order, with unsorted indices.
  xml <- list(
    BrainModel = bm(list(VoxelIndicesIJK = list("0 0 0\n1 0 0\n")), "OTHER", 0),
    BrainModel = bm(
      list(VertexIndices = list("3 0  1")), "CORTEX_LEFT", 2,
      SurfaceNumberOfVertices = "5"
    ),
    BrainModel = bm(list(VoxelIndicesIJK = list("1 1 0\n0 1 0\n")), "ACCUMBENS_LEFT", 5)
  )
  out <- get_data_meta_from_cifti_xml(xml)
  expect_equal(out$cortex_left_mwall, c(TRUE, TRUE, FALSE, TRUE, FALSE))
  expect_equal(out$cortex_left_rows, c(4, 5, 3))
  expect_equal(c(out$subcort_labs), c(22, 22, 3, 3))
  expect_equal(out$subcort_rows, c(1, 2, 7, 6))
})

test_that("read_cifti reads a CIFTI with the 'Other' subcortical structure", {
  check_wb()
  x <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"])
  x <- newdata_xifti(x, cbind(seq_len(nrow(x)) + 0.5))
  # "Other" is not the last brain model in the CIFTI file.
  x$meta$subcort$labels[x$meta$subcort$labels == "Hippocampus-L"] <- "Other"
  fname <- tempfile(fileext = ".dscalar.nii"); on.exit(unlink(fname))
  write_cifti(x, fname, verbose = FALSE)
  y <- read_cifti(fname)
  expect_identical(y$meta$subcort$labels, x$meta$subcort$labels)
  expect_equal(as.matrix(y), as.matrix(x))
})

test_that("read_cifti rejects `idx` beyond the last column", {
  check_wb()
  fnames <- ciftiTools.files()$cifti
  for (f in fnames[c("dtseries", "dscalar")]) {
    expect_equal(ncol(read_cifti(f, idx = 2)), 1)
    expect_error(read_cifti(f, idx = 3), "There are 2 columns")
    expect_error(read_cifti(f, idx = c(1, NA)), "idx")
    expect_error(read_cifti(f, idx = 3, flat = TRUE), "idx")
    expect_error(read_cifti(f, idx = 0, flat = TRUE), "positive integer")
    expect_error(
      read_cifti(f, idx = 3, resamp_res = 1000, brainstructures = "left"),
      "There are 2 columns"
    )
  }
})

test_that("reading and writing a CIFTI leaves no intermediate files behind", {
  check_wb()
  fnames <- ciftiTools.files()$cifti
  before <- list.files(tempdir())
  x <- read_cifti(fnames["dscalar_ones"])
  x_flat <- read_cifti(fnames["dscalar"], flat = TRUE, idx = 2)
  x_sep <- ciftiTools:::read_cifti_separate(fnames["dscalar"], verbose = FALSE)
  out_fname <- tempfile(fileext = ".dscalar.nii")
  write_cifti(x, out_fname, verbose = FALSE)
  expect_equal(as.matrix(read_cifti(out_fname)), as.matrix(x))
  unlink(out_fname)
  expect_identical(setdiff(list.files(tempdir()), before), character(0))
})
