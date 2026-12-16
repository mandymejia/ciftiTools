# Label Keys of dlabel data: the Workbench reserves Key 0 for "???".

# A small dlabel `xifti` with the given label tables (one per column). If
#   `tabs` is `NULL`, a `xifti` with one column and no intent.
keys_xii <- function(vals, tabs, brainstructures=c("left", "right", "subcortical")) {
  nC <- max(1, length(tabs))
  vals <- as.numeric(vals)
  # Every value occurs, and the first one is not at the first location.
  dat <- function(nV) {
    matrix(rev(rep(vals, length.out=nV*nC)), ncol=nC)
  }
  args <- list()
  if ("left" %in% brainstructures) {
    args$cortexL <- dat(30)
    args$cortexL_mwall <- rep(c(TRUE, FALSE, TRUE), c(10, 5, 20))
  }
  if ("right" %in% brainstructures) {
    args$cortexR <- dat(29)
    args$cortexR_mwall <- rep(c(TRUE, FALSE, TRUE), c(4, 6, 25))
  }
  if ("subcortical" %in% brainstructures) {
    mask <- array(FALSE, c(4, 4, 4)); mask[2:3, 2:3, 2:3] <- TRUE
    args$subcortVol <- dat(8)
    args$subcortLabs <- rep(c(5, 6), 4)
    args$subcortMask <- mask
  }
  x <- do.call(as.xifti, args)
  if (is.null(tabs)) { return(x) }
  x$meta$cifti$intent <- 3007
  x$meta$cifti$names <- paste("Column", seq(nC))
  x$meta$cifti$labels <- stats::setNames(tabs, x$meta$cifti$names)
  stopifnot(is.xifti(x))
  x
}

keys_tab <- function(keys, names) {
  tab <- data.frame(
    Key=keys,
    Red=seq_along(keys)/255, Green=(50 + seq_along(keys))/255, Blue=102/255,
    Alpha=1, row.names=names
  )
  # The color which the Workbench gives to the unlabeled label.
  tab[names == "???", c("Red", "Green", "Blue", "Alpha")] <- 0
  tab
}

# Write, read back with the same brainstructures, and compare.
keys_roundtrip <- function(x) {
  cii_fname <- tempfile(fileext=".dlabel.nii")
  on.exit(unlink(cii_fname))
  # The Workbench notes that the test volume has no sform.
  suppressMessages(write_cifti(x, cii_fname, verbose=FALSE))
  read_cifti(cii_fname, brainstructures=info_cifti(cii_fname)$cifti$brainstructures)
}

expect_same_labels <- function(y, x) {
  testthat::expect_equal(as.matrix(y), as.matrix(x), ignore_attr=TRUE)
  testthat::expect_equal(y$meta$cifti$names, x$meta$cifti$names)
  testthat::expect_equal(length(y$meta$cifti$labels), length(x$meta$cifti$labels))
  for (cc in seq_along(x$meta$cifti$labels)) {
    # Same Keys, names, and colors (which are saved with six decimal places.)
    testthat::expect_equal(
      y$meta$cifti$labels[[cc]], x$meta$cifti$labels[[cc]], tolerance=1e-5
    )
  }
}

test_that("write_cifti keeps the Keys of a label table with a label at Key 0", {
  check_wb()
  tab <- keys_tab(0:3, c("zero", "one", "two", "three"))
  for (bs in list(
    "left", "right", c("left", "right"), "subcortical",
    c("left", "subcortical"), c("left", "right", "subcortical")
  )) {
    x <- keys_xii(0:3, list(tab, tab), bs)
    y <- keys_roundtrip(x)
    expect_same_labels(y, x)
    expect_false("???" %in% rownames(y$meta$cifti$labels[[1]]))
  }

  # A single column, a single label, a negative Key, and Keys with gaps.
  x <- keys_xii(0:3, list(tab))
  expect_same_labels(keys_roundtrip(x), x)
  x <- keys_xii(0, list(keys_tab(0, "zero")))
  expect_same_labels(keys_roundtrip(x), x)
  x <- keys_xii(c(-1, 0, 2, 9), list(keys_tab(c(-1, 0, 2, 9), c("neg", "zero", "two", "nine"))))
  expect_same_labels(keys_roundtrip(x), x)
  # Label names with spaces at the start or end (cortex only: the Workbench
  #   removes these spaces from the label names of a volume).
  x <- keys_xii(0:3, list(keys_tab(0:3, c("zero zero", " one", "two ", "3"))), c("left", "right"))
  expect_same_labels(keys_roundtrip(x), x)
  # A label which is not used by the data, and rows which are not sorted.
  tab2 <- keys_tab(c(5, 0, 1, 2, 3), c("unused", "zero", "one", "two", "three"))
  x <- keys_xii(0:3, list(tab2, tab2))
  y <- keys_roundtrip(x)
  tab2 <- tab2[order(tab2$Key),]
  x$meta$cifti$labels <- lapply(x$meta$cifti$labels, function(q){ tab2 })
  expect_same_labels(y, x)
})

test_that("write_cifti keeps the Keys when each column has its own label table", {
  check_wb()
  tabs <- list(
    keys_tab(0:3, c("zero", "one", "two", "three")),
    # The same names with other Keys, and "???" at Key 0.
    keys_tab(c(0:3, 7), c("???", "three", "zero", "x", "one")),
    keys_tab(c(0, 1, 2, 3), c("a", "b", "c", "d"))
  )
  x <- keys_xii(0:3, tabs)
  y <- keys_roundtrip(x)
  expect_same_labels(y, x)
})

test_that("write_cifti keeps a '???' label which is not at Key 0", {
  check_wb()
  tab <- keys_tab(c(0, 1, 2, 7), c("zero", "one", "two", "???"))
  # "???" is used by the data.
  x <- keys_xii(c(0, 1, 2, 7), list(tab, tab))
  expect_same_labels(keys_roundtrip(x), x)
  # "???" is not used by the data.
  x <- keys_xii(0:2, list(tab, tab))
  expect_same_labels(keys_roundtrip(x), x)
})

test_that("write_cifti is the same for '???' at Key 0, and for no Key 0", {
  check_wb()
  # "???" at Key 0: the same Keys and data values.
  tab <- keys_tab(0:3, c("???", "one", "two", "three"))
  x <- keys_xii(0:3, list(tab, tab))
  expect_same_labels(keys_roundtrip(x), x)

  # No Key 0: the same Keys and data values, and the Workbench adds "???".
  tab <- keys_tab(c(1, 2, 5), c("one", "two", "five"))
  x <- keys_xii(c(1, 2, 5), list(tab, tab))
  y <- keys_roundtrip(x)
  expect_equal(as.matrix(y), as.matrix(x), ignore_attr=TRUE)
  ytab <- y$meta$cifti$labels[[2]]
  expect_equal(rownames(ytab), c("???", "one", "two", "five"))
  expect_equal(ytab$Key, c(0, 1, 2, 5))
  expect_equal(ytab[-1,], tab, tolerance=1e-5)
})

test_that("The label key helpers read and restore the Keys", {
  check_wb()
  tab <- keys_tab(0:3, c("zero", "one", "two", "three"))
  x <- keys_xii(0:3, list(tab, tab))
  tdir <- tempfile("keys_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))

  # `write_xifti2` writes the Keys as they are to the GIFTI and NIFTI files.
  sep <- suppressMessages(write_xifti2(x, write_dir=tdir, verbose=FALSE))
  want <- data.frame(name=rownames(tab), key=tab$Key, stringsAsFactors=FALSE)
  expect_equal(read_wb_label_keys(sep["cortexL"], "gifti"), want)
  expect_equal(read_wb_label_keys(sep["cortexR"], "gifti"), want)
  expect_equal(read_wb_label_keys(sep["subcortVol"], "nifti"), want)
  gii <- gifti::readgii(sep["cortexL"])
  expect_equal(
    do.call(cbind, gii$data)[x$meta$cortex$medial_wall_mask$left,],
    x$data$cortex_left, ignore_attr=TRUE
  )
  vol <- RNifti::readNifti(sep["subcortVol"])
  expect_equal(
    matrix(vol[rep(x$meta$subcort$mask, 2)], ncol=2), x$data$subcort,
    ignore_attr=TRUE
  )

  # Without the restoration, the Workbench moves every Key.
  cii_fname <- file.path(tdir, "shifted.dlabel.nii")
  run_wb_cmd(paste(
    "-cifti-create-label", sys_path(cii_fname),
    "-volume", sys_path(sep["subcortVol"]), sys_path(sep["subcortLabs"]),
    "-left-label", sys_path(sep["cortexL"]), "-roi-left", sys_path(sep["ROIcortexL"]),
    "-right-label", sys_path(sep["cortexR"]), "-roi-right", sys_path(sep["ROIcortexR"])
  ), ignore.stderr=TRUE)
  shifted <- info_cifti(cii_fname)$cifti$labels[[1]]
  expect_equal(rownames(shifted), c("???", rownames(tab)))
  expect_equal(shifted$Key, 0:4)

  # By default "???" is kept, at an unused Key.
  expect_true(restore_cifti_label_keys(
    cii_fname, sep[c("cortexL", "cortexR")], sep["subcortVol"]
  ))
  y <- read_cifti(cii_fname, brainstructures="all")
  expect_equal(as.matrix(y), as.matrix(x), ignore_attr=TRUE)
  for (ytab in y$meta$cifti$labels) {
    expect_equal(ytab[rownames(tab),], tab, tolerance=1e-5)
    expect_equal(sort(rownames(ytab)), sort(c("???", rownames(tab))))
    expect_false(ytab["???", "Key"] %in% tab$Key)
  }
  # Nothing to do the second time.
  expect_false(restore_cifti_label_keys(
    cii_fname, sep[c("cortexL", "cortexR")], sep["subcortVol"]
  ))
})

test_that("separate_cifti keeps the Keys of a label table with a label at Key 0", {
  check_wb()
  tab <- keys_tab(0:3, c("zero", "one", "two", "three"))
  x <- keys_xii(0:3, list(tab, tab))
  tdir <- tempfile("keys_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))
  cii_fname <- file.path(tdir, "x.dlabel.nii")
  suppressMessages(write_cifti(x, cii_fname, verbose=FALSE))

  # The Workbench messages about the Keys it moved are not shown.
  expect_no_message(sep <- separate_cifti(cii_fname, write_dir=tdir))
  want <- data.frame(name=rownames(tab), key=tab$Key, stringsAsFactors=FALSE)
  for (hemi in c("left", "right")) {
    gii_fname <- sep[c(left="cortexL", right="cortexR")[hemi]]
    expect_equal(read_wb_label_keys(gii_fname, "gifti"), want)
    gii <- gifti::readgii(gii_fname)
    expect_equal(
      do.call(cbind, gii$data)[x$meta$cortex$medial_wall_mask[[hemi]],],
      x$data[[paste0("cortex_", hemi)]], ignore_attr=TRUE
    )
  }
  expect_equal(read_wb_label_keys(sep["subcortVol"], "nifti"), want)

  # Separating and then creating the CIFTI again does not change the Keys.
  cii2_fname <- file.path(tdir, "x2.dlabel.nii")
  suppressMessages(write_cifti_from_separate(
    cii2_fname,
    cortexL_fname=sep["cortexL"], ROIcortexL_fname=sep["ROIcortexL"],
    cortexR_fname=sep["cortexR"], ROIcortexR_fname=sep["ROIcortexR"],
    subcortVol_fname=sep["subcortVol"], subcortLabs_fname=sep["subcortLabs"]
  ))
  y <- read_cifti(cii2_fname, brainstructures="all")
  expect_equal(as.matrix(y), as.matrix(x), ignore_attr=TRUE)
  expect_equal(y$meta$cifti$labels[[1]][rownames(tab),], tab, tolerance=1e-5)

  # `read_xifti2` on the separated files.
  y <- read_xifti2(
    cortexL=sep["cortexL"], cortexL_mwall=sep["ROIcortexL"],
    cortexR=sep["cortexR"], cortexR_mwall=sep["ROIcortexR"]
  )
  expect_equal(as.matrix(y), as.matrix(x)[seq(nrow(y)),], ignore_attr=TRUE)
  expect_equal(y$meta$cifti$labels[[1]][rownames(tab),], tab, tolerance=1e-5)

  # A CIFTI with "???" at Key 0 is separated as before.
  tab <- keys_tab(0:3, c("???", "one", "two", "three"))
  x <- keys_xii(0:3, list(tab, tab), c("left", "right"))
  cii_fname <- file.path(tdir, "q.dlabel.nii")
  write_cifti(x, cii_fname, verbose=FALSE)
  sep <- separate_cifti(cii_fname, write_dir=tdir)
  gii <- gifti::readgii(sep["cortexL"])
  expect_equal(rownames(gii$label), rownames(tab))
  expect_equal(as.numeric(gii$label[,"Key"]), tab$Key)
  expect_equal(
    do.call(cbind, gii$data)[x$meta$cortex$medial_wall_mask$left,],
    x$data$cortex_left, ignore_attr=TRUE
  )
})

test_that("Resampling keeps the Keys of a label table with a label at Key 0", {
  check_wb()
  x <- select_xifti(suppressWarnings(read_cifti(
    ciftiTools.files()$cifti["dlabel"], brainstructures=c("left", "right")
  )), 1)
  tab <- x$meta$cifti$labels[[1]]
  expect_equal(rownames(tab)[tab$Key == 0], "???")
  # The same data, where Key 0 is a label.
  z <- x
  rownames(z$meta$cifti$labels[[1]])[tab$Key == 0] <- "Zero"
  ztab <- z$meta$cifti$labels[[1]]
  tdir <- tempfile("keys_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))
  x_fname <- file.path(tdir, "x.dlabel.nii")
  z_fname <- file.path(tdir, "z.dlabel.nii")
  write_cifti(x, x_fname, verbose=FALSE)
  write_cifti(z, z_fname, verbose=FALSE)

  # Reading with resampling: the same as for the original file.
  x2 <- suppressWarnings(read_cifti(x_fname, brainstructures="all", resamp_res=2000))
  z2 <- suppressWarnings(read_cifti(z_fname, brainstructures="all", resamp_res=2000))
  expect_equal(as.matrix(z2), as.matrix(x2), ignore_attr=TRUE)
  expect_equal(x2$meta$cifti$labels[[1]]$Key, tab$Key)
  z2tab <- z2$meta$cifti$labels[[1]]
  expect_equal(z2tab[rownames(ztab), "Key"], ztab$Key)
  expect_equal(setdiff(rownames(z2tab), rownames(ztab)), "???")
  expect_false(z2tab["???", "Key"] %in% as.matrix(z2))

  # Resampling the file.
  z3_fname <- file.path(tdir, "z3.dlabel.nii")
  resample_cifti(z_fname, z3_fname, resamp_res=2000, verbose=FALSE)
  z3 <- suppressWarnings(read_cifti(z3_fname, brainstructures="all"))
  expect_equal(as.matrix(z3), as.matrix(x2), ignore_attr=TRUE)
  expect_equal(z3$meta$cifti$labels[[1]][rownames(ztab), "Key"], ztab$Key)

  # Resampling the `xifti`.
  z4 <- suppressWarnings(resample_xifti(z, resamp_res=2000, verbose=FALSE))
  expect_equal(as.matrix(z4), as.matrix(x2), ignore_attr=TRUE)
  expect_equal(z4$meta$cifti$labels[[1]][rownames(ztab), "Key"], ztab$Key)
})

test_that("convert_to_dlabel starts the Keys at 1 by default", {
  # A 0/1 mask.
  x <- as.xifti(cortexL=matrix(c(0, 1, 1, 0, 1), ncol=1), mwall_values=NULL)
  for (y in list(
    convert_to_dlabel(x, return_conversion_table=TRUE),
    convert_xifti(x, "dlabel", return_conversion_table=TRUE)
  )) {
    expect_equal(y$conversion_table$levels_old, c(0, 1))
    expect_equal(y$conversion_table$levels, c(1, 2))
    tab <- y$xifti$meta$cifti$labels[[1]]
    expect_equal(tab$Key, c(1, 2))
    expect_equal(rownames(tab), c("0", "1"))
    expect_equal(c(y$xifti$data$cortex_left), c(1, 2, 2, 1, 2))
    # The colors are assigned as before: white for the first level.
    expect_equal(as.numeric(tab[1, c("Red", "Green", "Blue", "Alpha")]), c(1, 1, 1, 1))
  }

  # Other values: in ascending order, from 1.
  x <- as.xifti(cortexL=matrix(c(2.5, -1, 7, 7, NA), ncol=1), mwall_values=NULL)
  y <- convert_to_dlabel(x, add_white=FALSE)
  expect_equal(y$meta$cifti$labels[[1]]$Key, c(1, 2, 3))
  expect_equal(rownames(y$meta$cifti$labels[[1]]), c("-1", "2.5", "7"))
  expect_equal(c(y$data$cortex_left), c(2, 1, 3, 3, NA))
  # `levels_old` with a level that is not in the data, not sorted.
  y <- convert_to_dlabel(x, levels_old=c(7, 2.5, 0, -1))
  expect_equal(c(y$data$cortex_left), c(2, 4, 1, 1, NA))
  expect_equal(y$meta$cifti$labels[[1]]$Key, 1:4)
  expect_equal(rownames(y$meta$cifti$labels[[1]]), c("7", "2.5", "0", "-1"))
})

test_that("convert_to_dlabel uses `levels` as they are, including 0", {
  x <- as.xifti(cortexL=matrix(c(0, 1, 1, 0, 1), ncol=1), mwall_values=NULL)
  y <- convert_to_dlabel(x, levels_old=c(0, 1), levels=c(0, 1))
  expect_equal(y$meta$cifti$labels[[1]]$Key, c(0, 1))
  expect_equal(rownames(y$meta$cifti$labels[[1]]), c("0", "1"))
  expect_equal(c(y$data$cortex_left), c(0, 1, 1, 0, 1))
  y <- convert_to_dlabel(x, levels_old=c(1, 0), levels=c(0, 5), labels=c("a", "b"))
  expect_equal(c(y$data$cortex_left), c(5, 0, 0, 5, 0))
  expect_equal(rownames(y$meta$cifti$labels[[1]]), c("a", "b"))
})

test_that("convert_to_dlabel gives Key 0 to the level named '???'", {
  # From `labels`: the values of a 0/1 mask are kept.
  x <- as.xifti(cortexL=matrix(c(0, 1, 1, 0, 1), ncol=1), mwall_values=NULL)
  y <- convert_to_dlabel(x, labels=c("???", "Mask"))
  expect_equal(y$meta$cifti$labels[[1]]$Key, c(0, 1))
  expect_equal(rownames(y$meta$cifti$labels[[1]]), c("???", "Mask"))
  expect_equal(c(y$data$cortex_left), c(0, 1, 1, 0, 1))
  # Wherever it is.
  x <- as.xifti(cortexL=matrix(c(3, 5, 9, 5), ncol=1), mwall_values=NULL)
  y <- convert_to_dlabel(x, labels=c("a", "???", "b"))
  expect_equal(c(y$data$cortex_left), c(1, 0, 2, 0))
  expect_equal(rownames(y$meta$cifti$labels[[1]]), c("???", "a", "b"))

  # From the existing label table: a dlabel with "???" at Key 0 and no unused
  #   Keys is not renumbered.
  tab <- keys_tab(0:3, c("???", "one", "two", "three"))
  x <- keys_xii(0:3, list(tab, tab), "left")
  y <- convert_to_dlabel(x, colors="Set1")
  expect_equal(as.matrix(y), as.matrix(x))
  for (ytab in y$meta$cifti$labels) {
    expect_equal(ytab$Key, tab$Key)
    expect_equal(rownames(ytab), rownames(tab))
  }
  # ... also if no location is unlabeled.
  x <- keys_xii(1:3, list(tab, tab), "left")
  y <- convert_to_dlabel(x)
  expect_equal(as.matrix(y), as.matrix(x))
  expect_equal(y$meta$cifti$labels[[1]]$Key, 1:3)
  expect_equal(rownames(y$meta$cifti$labels[[1]]), c("one", "two", "three"))

  # A dlabel with another label at Key 0 is renumbered from 1.
  tab <- keys_tab(0:2, c("zero", "one", "two"))
  x <- keys_xii(0:2, list(tab), "left")
  y <- convert_to_dlabel(x)
  expect_equal(as.matrix(y), as.matrix(x) + 1)
  expect_equal(y$meta$cifti$labels[[1]]$Key, 1:3)
  expect_equal(rownames(y$meta$cifti$labels[[1]]), rownames(tab))
})

test_that("A converted dlabel is written with the Keys it has", {
  check_wb()
  x <- keys_xii(c(0, 1, 2.5), NULL)
  x <- convert_to_dlabel(x)
  tab <- x$meta$cifti$labels[[1]]
  expect_equal(tab$Key, 1:3)
  y <- keys_roundtrip(x)
  expect_equal(as.matrix(y), as.matrix(x), ignore_attr=TRUE)
  # The Workbench adds "???" at Key 0, which was left for it.
  ytab <- y$meta$cifti$labels[[1]]
  expect_equal(rownames(ytab), c("???", rownames(tab)))
  expect_equal(ytab$Key, 0:3)
  expect_equal(ytab[-1,], tab, tolerance=1e-5)
  # Nothing changes the second time.
  y2 <- keys_roundtrip(y)
  expect_equal(as.matrix(y2), as.matrix(y), ignore_attr=TRUE)
  expect_equal(y2$meta$cifti$labels, y$meta$cifti$labels, tolerance=1e-5)

  # A CIFTI file is converted in the same way.
  x <- keys_xii(c(0, 1, 2.5), NULL)
  tdir <- tempfile("keys_"); dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE))
  x_fname <- file.path(tdir, "x.dscalar.nii")
  suppressMessages(write_cifti(x, x_fname, verbose=FALSE))
  y_fname <- suppressMessages(convert_to_dlabel(x_fname, file.path(tdir, "y.dlabel.nii")))
  y3 <- read_cifti(y_fname[["cifti"]], brainstructures="all")
  expect_equal(as.matrix(y3), as.matrix(y), ignore_attr=TRUE)
  expect_equal(y3$meta$cifti$labels[[1]]$Key, 0:3)
})
