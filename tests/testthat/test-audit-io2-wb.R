# Regression tests for I/O fixes which require the Connectome Workbench.

check_wb <- function() {
  if (is.null(ciftiTools.getOption("wb_path"))) {
    skip("Connectome Workbench is not available.")
  }
}

test_that("write_subcort_nifti accepts numeric subcortical labels", {
  check_wb()
  x <- read_cifti(
    ciftiTools.files()$cifti["dscalar_ones"], brainstructures="subcortical"
  )
  tdir <- tempfile("audit_io2_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))
  labs <- x$meta$subcort$labels
  mask <- x$meta$subcort$mask

  write_subcort_nifti(
    x$data$subcort, as.numeric(labs), mask, x$meta$subcort$trans_mat,
    subcortVol_fname=file.path(tdir, "v.nii"),
    subcortLabs_fname=file.path(tdir, "l.nii")
  )
  written <- RNifti::readNifti(file.path(tdir, "l.nii"))
  expect_equal(as.numeric(written[mask]), as.numeric(labs))

  # Invalid indices are an error rather than a file of zeroes.
  expect_error(
    write_subcort_nifti(
      x$data$subcort, rep(99, length(labs)), mask, x$meta$subcort$trans_mat,
      subcortVol_fname=file.path(tdir, "v.nii"),
      subcortLabs_fname=file.path(tdir, "l2.nii")
    ),
    "substructure_table"
  )
})

test_that("write_subcort_nifti column-wise path keeps names and labels", {
  check_wb()
  # The column-wise path is only used for data over 3 GB. Force it here.
  wsn_body <- deparse(body(write_subcort_nifti))
  if (!any(grepl("subcortVol_GB > 3", wsn_body, fixed=TRUE))) {
    skip("Cannot force the column-wise path.")
  }
  wsn_body <- sub("subcortVol_GB > 3", "TRUE", wsn_body, fixed=TRUE)
  wsn <- write_subcort_nifti
  body(wsn) <- parse(text=paste(wsn_body, collapse="\n"))[[1]]
  environment(wsn) <- asNamespace("ciftiTools")

  x <- read_cifti(
    ciftiTools.files()$cifti["dscalar_ones"], brainstructures="subcortical"
  )
  mask <- x$meta$subcort$mask
  tdir <- tempfile("audit_io2_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))
  read_vol <- function(fname) {
    apply(RNifti::readNifti(fname), 4, function(v){ v[mask] })
  }
  map_names <- function(fname) {
    system(paste(
      sys_path(ciftiTools.getOption("wb_path")),
      "-file-information", sys_path(fname), "-only-map-names"
    ), intern=TRUE)
  }

  # Column names.
  dat <- matrix(seq(nrow(x)*3)/7, ncol=3)
  vol_fname <- file.path(tdir, "v.nii")
  wsn(
    dat, x$meta$subcort$labels, mask, x$meta$subcort$trans_mat,
    col_names=c("a", "b", "c"),
    subcortVol_fname=vol_fname, subcortLabs_fname=file.path(tdir, "l.nii")
  )
  expect_equal(read_vol(vol_fname), dat, tolerance=1e-6, ignore_attr=TRUE)
  expect_equal(map_names(vol_fname), c("a", "b", "c"))

  # Label table.
  dat <- matrix(rep(0:2, length.out=nrow(x)*3), ncol=3)
  label_table <- data.frame(
    Key=0:2, Red=c(1,1,0), Green=c(1,0,1), Blue=c(1,0,0), Alpha=c(0,1,1),
    row.names=c("???", "a", "b")
  )
  vol_fname <- file.path(tdir, "v_label.nii")
  wsn(
    dat, x$meta$subcort$labels, mask, x$meta$subcort$trans_mat,
    label_table=label_table,
    subcortVol_fname=vol_fname, subcortLabs_fname=file.path(tdir, "l.nii")
  )
  expect_equal(read_vol(vol_fname), dat, ignore_attr=TRUE)

  # Compressed files cannot be appended to: clear error.
  expect_error(
    wsn(
      dat, x$meta$subcort$labels, mask, x$meta$subcort$trans_mat,
      subcortVol_fname=file.path(tdir, "v.nii.gz"),
      subcortLabs_fname=file.path(tdir, "l.nii")
    ),
    "compressed"
  )
})

test_that("write_cifti keeps the time unit of a dtseries", {
  check_wb()
  x <- read_cifti(ciftiTools.files()$cifti["dtseries"])
  x$meta$cifti$time_unit <- "hertz"
  x$meta$cifti$time_step <- 2
  out_fname <- tempfile(fileext = ".dtseries.nii")
  on.exit(unlink(out_fname))
  write_cifti(x, out_fname, verbose=FALSE)
  y <- read_cifti(out_fname)
  expect_equal(y$meta$cifti$time_unit, "hertz")
  expect_equal(y$meta$cifti$time_step, 2)
  expect_equal(y$meta$cifti$time_start, x$meta$cifti$time_start)
})

test_that("resample_cifti keeps the time unit of a dtseries", {
  check_wb()
  x <- read_cifti(ciftiTools.files()$cifti["dtseries"])
  x$meta$cifti$time_unit <- "hertz"
  tdir <- tempfile("audit_io2_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))
  in_fname <- file.path(tdir, "in.dtseries.nii")
  write_cifti(x, in_fname, verbose=FALSE)
  out_fname <- resample_cifti(
    in_fname, "out.dtseries.nii",
    resamp_res=1000, write_dir=tdir, verbose=FALSE
  )
  expect_equal(info_cifti(out_fname[["cifti"]])$cifti$time_unit, "hertz")
})

test_that("read_cifti_separate reads the CIFTI metadata only once", {
  check_wb()
  cifti_fname <- ciftiTools.files()$cifti["dscalar_ones"]
  x <- read_cifti(cifti_fname, brainstructures="all", resamp_res=1000)

  # `separate_cifti` used to call `info_cifti` again.
  local_mocked_bindings(
    info_cifti = function(...) { stop("`info_cifti` was called again.") }
  )
  y <- read_cifti(cifti_fname, brainstructures="all", resamp_res=1000)
  expect_equal(y, x)
})

test_that("separate_cifti still works on its own", {
  check_wb()
  tdir <- tempfile("audit_io2_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))
  sep <- separate_cifti(
    ciftiTools.files()$cifti["dscalar_ones"], brainstructures="left",
    write_dir=tdir
  )
  expect_equal(names(sep), c("cortexL", "ROIcortexL"))
  expect_true(all(file.exists(sep)))
})
