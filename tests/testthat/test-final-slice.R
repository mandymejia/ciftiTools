# `view_xifti_volume` with a single slice: the coronal and sagittal planes
#   used to fail in `oro.nifti::overlay` ("'perm' is of wrong length"), because
#   the structural image was subset to a matrix.

test_that("view_xifti_volume works with a single slice in every plane", {
  check_wb()

  xii <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"], brainstructures="sub")
  set.seed(0)
  xii <- newdata_xifti(xii, matrix(rnorm(nrow(xii$data$subcort)*2), ncol=2))
  xii_q <- convert_to_dlabel(newdata_xifti(xii, round(as.matrix(xii))))

  tdir <- tempfile()
  dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE), add = TRUE)

  for (plane in c("axial", "coronal", "sagittal")) {
    # Displayed, with and without the structural image.
    for (simg in list("MNI", NULL)) {
      expect_error(suppressMessages(
        view_xifti_volume(xii, structural_img=simg, plane=plane, n_slices=1)
      ), NA)
      expect_error(
        view_xifti_volume(xii, structural_img=simg, plane=plane, slices=45, idx=seq(2)),
        NA
      )
    }
    expect_error(view_xifti_volume(xii_q, plane=plane, slices=45), NA)

    # Written to a file.
    f_png <- file.path(tdir, paste0(plane, c("_1", "_2"), ".png"))
    view_xifti_volume(
      xii, plane=plane, slices=45, idx=seq(2), fname=f_png, legend_fname=FALSE
    )
    expect_true(all(file.exists(f_png)))
    f_pdf <- file.path(tdir, paste0(plane, ".pdf"))
    view_xifti_volume(
      xii, plane=plane, slices=45, idx=seq(2), fname=f_pdf, legend_fname=FALSE
    )
    expect_true(file.exists(f_pdf))
    f_tog <- file.path(tdir, paste0(plane, "_tog.png"))
    view_xifti_volume(
      xii_q, plane=plane, slices=45, idx=seq(2), together=c("leg", "idx"), fname=f_tog
    )
    expect_true(file.exists(f_tog))
  }
})

test_that("view_xifti_volume shows the same single slice as in a series of slices", {
  check_wb()

  xii <- read_cifti(ciftiTools.files()$cifti["dscalar_ones"], brainstructures="sub")
  set.seed(0)
  xii <- newdata_xifti(xii, rnorm(nrow(xii$data$subcort)))
  mask <- xii$meta$subcort$mask

  # Record the images which are drawn: the structural image, then the data,
  #   for each slice.
  rec <- new.env()
  suppressMessages(trace(
    graphics::image, print=FALSE,
    tracer=bquote({
      rec <- .(rec)
      rec$imgs[[length(rec$imgs) + 1]] <- list(...)[[2]]
    })
  ))
  on.exit(suppressMessages(untrace(graphics::image)), add = TRUE)
  drawn <- function(...) {
    rec$imgs <- list()
    view_xifti_volume(xii, ..., legend_embed=FALSE, legend_fname=FALSE)
    lapply(rec$imgs, function(x) { unclass(x) * 1 })
  }

  ff <- tempfile(fileext=".png")
  on.exit(unlink(ff), add = TRUE)

  for (plane in c("axial", "coronal", "sagittal")) {
    for (convention in c("neurological", "radiological")) {
      # Compare to the same slice among several slices.
      for (crop in c(TRUE, FALSE)) {
        several <- drawn(
          plane=plane, convention=convention, crop=crop, slices=c(40, 45, 50), fname=ff
        )
        single <- drawn(
          plane=plane, convention=convention, crop=crop, slices=45, fname=ff
        )
        expect_equal(length(several), 6)
        expect_equal(length(single), 2)
        expect_equal(single, several[c(3, 4)], ignore_attr = TRUE)
      }

      # Compare to the mask, which is the background image if there's no
      #   structural image. See the `slices` and `convention` arguments.
      single <- drawn(
        structural_img=NULL, plane=plane, convention=convention, crop=FALSE,
        slices=45, fname=ff
      )
      m <- mask
      if (convention == "neurological") { m <- m[rev(seq(dim(m)[1])),,] }
      m <- switch(plane, axial=m[,,45], coronal=m[,45,], sagittal=m[45,,])
      expect_equal(single[[1]], m * 1, ignore_attr = TRUE)
    }
  }
})
