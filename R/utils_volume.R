#' Undo the volumetric mask to the subcortex
#'
#' Un-applies the mask to the subcortical data in a \code{"xifti"} to yield its
#'  volumetric representation.
#'
#' @inheritParams xifti_Param
#' @param fill The value for locations outside the mask. Default: \code{NA}.
#'
#' @return The 3D or 4D unflattened volume array
#'
#' @export
#'
unmask_subcortex <- function(xifti, fill=NA) {
  stopifnot(is.xifti(xifti))
  if (is.null(xifti$data$subcort)) { stop("No subcortical data to unmask.") }
  unvec_vol(xifti$data$subcort, xifti$meta$subcort$mask, fill=fill)
}

#' Pad a 3D Array
#'
#' Pad a 3D array by a certain amount in each direction, along each dimension.
#'  This effectively undoes a crop: \code{uncrop_vol} is the same function as
#'  \code{pad_vol}, named for use after \code{\link{crop_vol}}.
#'
#' A 4D array is padded along its first three (spatial) dimensions only.
#'
#' @param x A 3D (or 4D) array, e.g.
#'  \code{unvec_vol(xifti$data$subcort, xifti$meta$subcort$mask)}.
#' @param padding A \eqn{3 \times 2} matrix indicating the number of
#'  slices to add at the beginning (first column) and end (second column) of
#'  each of the three spatial dimensions, e.g. the \code{padding} entry
#'  returned by \code{crop_vol}. The numbers must be non-negative integers.
#' @param fill Values to pad with. Default: \code{NA}.
#'
#' @return The padded array. It has the same number of dimensions as \code{x},
#'  and the size of spatial dimension \code{ii} is
#'  \code{dim(x)[ii] + sum(padding[ii,])}.
#'
#' @keywords internal
#'
pad_vol <- function(x, padding, fill=NA){
  d <- length(dim(x))
  if (!(d %in% c(3, 4))) { stop("`x` must be a 3D or 4D array.") }
  if (!is.matrix(padding) || !is.numeric(padding) || !all(dim(padding) == c(3, 2))) {
    stop("`padding` must be a numeric matrix with three rows and two columns.")
  }
  if (anyNA(padding) || any(padding < 0) || any(padding != round(padding))) {
    stop("`padding` must have non-negative integers.")
  }

  new_dim <- dim(x)
  for (ii in seq_len(3)) {
    new_dim[ii] <- dim(x)[ii] + padding[ii,1] + padding[ii,2]
  }
  y <- array(fill, dim=new_dim)
  idx <- lapply(seq_len(3), function(ii){ padding[ii,1] + seq_len(dim(x)[ii]) })
  if (d == 3) {
    y[idx[[1]], idx[[2]], idx[[3]]] <- x
  } else {
    y[idx[[1]], idx[[2]], idx[[3]], ] <- x
  }
  y
}

#' @rdname pad_vol
#'
uncrop_vol <- function(x, padding, fill=NA){
  pad_vol(x, padding, fill)
}

#' Convert coordinate list to volume
#'
#' Converts a sparse coordinate list to its non-sparse volumetric representation.
#'
#' @param coords The sparse coordinate list. Should be a data.frame or matrix
#'  with voxels along the rows and three or four columns. The first three
#'  columns should be integers indicating the spatial coordinates of the voxel.
#'  If the fourth column is present, it will be the value used for that voxel.
#'  If it is absent, the value will be \code{TRUE} or \code{1} if \code{fill}
#'  is not those values, and \code{FALSE} or \code{0} if \code{fill} is. The
#'  data type will be the same as that of \code{fill}.
#'  The fourth column must be logical or numeric.
#' @param fill Fill value for the volume. Must be logical or numeric. Default:
#'  \code{FALSE}.
#'
#' @return The volumetric data
#'
#' @keywords internal
#'
coordlist_to_vol <- function(coords, fill=FALSE){
  stopifnot(length(fill)==1)
  if (is.logical(fill)) {
    logical_vals <- TRUE
  } else if (is.numeric(fill)) {
    logical_vals <- FALSE
  } else { stop("Fill value must be logical or numeric.") }

  stopifnot(is.matrix(coords) || is.data.frame(coords))
  stopifnot(dim(coords)[2] %in% c(3,4))
  if (dim(coords)[2] == 3) {
    val <- ifelse(
      as.numeric(fill) != 1,
      ifelse(logical_vals, TRUE, 1),
      ifelse(logical_vals, FALSE, 0)
    )
    coords <- cbind(coords, val)
  } else {
    if (any(coords[,4] == fill, na.rm=TRUE)) {
      warning("The fill value occurs in the data.")
    }
  }

  vol <- array(fill, dim=apply(coords[,1:3], 2, max, na.rm=TRUE))
  vol[as.matrix(coords[,1:3])] <- coords[,4]
  vol
}

#' Crop a 3D array
#'
#' Remove the empty edge slices from a 3D array: crop it to the smallest box
#'  which contains all of its non-empty voxels. A voxel is empty if its value
#'  is \code{0}, \code{FALSE} or \code{NA}. Empty slices which are between
#'  non-empty slices are not removed.
#'
#' A 4D array is cropped along its first three (spatial) dimensions only: a
#'  slice is removed if it is empty in every volume of the fourth dimension.
#'
#' The crop can be undone with \code{\link{uncrop_vol}}.
#'
#' @param x The 3D (or 4D) numeric or logical array to crop. It must have at
#'  least one non-empty voxel.
#'
#' @return A list with entries \code{data}, the cropped array (with the same
#'  number of dimensions as \code{x}), and \code{padding}, a \eqn{3 \times 2}
#'  matrix with the number of slices removed from the beginning (first column)
#'  and end (second column) of each spatial dimension (rows \code{"i"},
#'  \code{"j"} and \code{"k"}).
#'
#' @keywords internal
#'
crop_vol <- function(x) {
  d <- length(dim(x))
  if (!(d %in% c(3, 4))) { stop("`x` must be a 3D or 4D array.") }
  if (!(is.numeric(x) || is.logical(x))) {
    stop("`x` must be a numeric or logical array.")
  }

  not_empty <- !is.na(x) & (x != 0)
  if (!any(not_empty)) { stop("The array is empty.") }

  padding <- matrix(NA, nrow=3, ncol=2)
  rownames(padding) <- c("i", "j", "k")
  keep_slice <- vector("list", 3)
  for (ii in 1:3) {
    not_empty_slice <- which(apply(not_empty, ii, any))
    first_slice <- min(not_empty_slice)
    last_slice <- max(not_empty_slice)
    padding[ii,1] <- first_slice - 1
    padding[ii,2] <- dim(x)[ii] - last_slice
    keep_slice[[ii]] <- seq(first_slice, last_slice)
  }
  if (d == 3) {
    x <- x[keep_slice[[1]], keep_slice[[2]], keep_slice[[3]], drop=FALSE]
  } else {
    x <- x[keep_slice[[1]], keep_slice[[2]], keep_slice[[3]], , drop=FALSE]
  }

  return(list(data=x, padding=padding))
}

#' Get spatial locations of each voxel
#'
#' Use subcortical metadata (mask, transformation matrix and units) to get
#'  voxel locations in 3D space.
#'
#' The location of the voxel with array indices \code{(i, j, k)} (starting
#'  from one, as in R) is \code{trans_mat \%*\% c(i-1, j-1, k-1, 1)}: the
#'  transformation matrix is for voxel indices which start from zero, as in
#'  the NIFTI and CIFTI file formats. The locations are of the voxel centers.
#'
#' @param mask The 3D logical array indicating the voxels to get the locations
#'  of, e.g. \code{xifti$meta$subcort$mask}. (A numeric array of 0 and 1 values
#'  works too.)
#' @param trans_mat The transformation matrix from voxel indices to spatial
#'  coordinates, e.g. \code{xifti$meta$subcort$trans_mat}: a \eqn{4 \times 4}
#'  matrix whose last row is \code{c(0, 0, 0, 1)}. (The last row is optional.)
#' @param trans_units The units of the spatial coordinates, e.g.
#'  \code{xifti$meta$subcort$trans_units} (\code{"mm"}). This is not used, only
#'  returned alongside the coordinates. Default: \code{NULL}.
#'
#' @return A list: \code{coords}, a numeric matrix with one row for each
#'  \code{TRUE} voxel in \code{mask} and three columns for its \code{"x"},
#'  \code{"y"} and \code{"z"} coordinates; and \code{trans_units}, as it was
#'  given. The rows are in the same order as the voxels are in the mask, which
#'  is the order of the rows of \code{xifti$data$subcort}.
#'
#' @keywords internal
#'
vox_locations <- function(mask, trans_mat, trans_units=NULL){
  # Check that mask is numeric {0, 1} or logical, and is 3D.
  if (is.numeric(mask)) {
    stopifnot(all(unique(as.vector(mask)) %in% c(0,1)))
    mask <- array(as.logical(mask), dim=dim(mask))
  }
  stopifnot(is.logical(mask))
  stopifnot(length(dim(mask)) == 3)
  # Check the transformation matrix.
  if (!is.matrix(trans_mat) || !is.numeric(trans_mat) ||
    ncol(trans_mat) != 4 || !(nrow(trans_mat) %in% c(3, 4))) {
    stop("`trans_mat` must be a 4 x 4 (or 3 x 4) numeric matrix.")
  }

  ijk <- which(mask, arr.ind=TRUE) - 1
  coords <- cbind(ijk, rep(1, nrow(ijk))) %*% t(trans_mat[seq(3),,drop=FALSE])
  dimnames(coords) <- list(NULL, c("x", "y", "z"))

  list(
    coords = coords,
    trans_units = trans_units
  )
}

#' Write label table to text file
#'
#' Write \code{xii$meta$cifti$labels[[idx]]} to a text file for use with the
#'  Connectome Workbench command \code{-volume-label-import}.
#'
#' @param label_table The label table (one at a time!)
#' @param fname Where to write the label table text file
#'
#' @keywords internal
write_label_table <- function(label_table, fname){

  ## Must be a matrix or data.frame
  stopifnot(is.matrix(label_table) || is.data.frame(label_table))

  ## Column names
  if (length(unique(colnames(label_table))) != length(colnames(label_table))) {
    stop("Label table column names must be unique.")
  }
  if (!all(colnames(label_table) %in% c("Key", "Red", "Green", "Blue", "Alpha"))) {
    stop("Label table columns must be among: `Key` (required), `Red`, `Green`, `Blue`, and `Alpha`.")
  }
  if (!("Key" %in% colnames(label_table))) { stop("`Key` column is required in the label table.") }

  # Color values must be integers from 0 to 255
  label_table[,c("Red", "Green", "Blue", "Alpha")] <- round(label_table[,c("Red", "Green", "Blue", "Alpha")]*255)

  label_table <- apply(label_table, 1, function(q){
    paste0(format(q, scientific=FALSE, trim=TRUE), collapse=" ")
  })
  out <- c(rbind(names(label_table), label_table))
  writeLines(out, fname)
}

#' Convert vectorized data back to volume
#'
#' Un-applies a mask to vectorized data to yield its volumetric representation.
#'  The mask and data should have compatible dimensions: the number of rows in
#'  \code{dat} should equal the number of locations within the \code{mask}.
#'
#' @param dat Data matrix with locations along the rows and measurements along
#'  the columns. If only one set of measurements were made, this may be a
#'  vector.
#' @param mask Volumetric binary mask. \code{TRUE} indicates voxels inside the
#'  mask.
#' @param fill The value for locations outside the mask. Default: \code{NA}.
#'
#' @return The 3D or 4D unflattened volume array
#'
#' @keywords internal
#'
unvec_vol <- function(dat, mask, fill=NA) {

  # Check that dat is a vector or matrix.
  if (is.vector(dat) || is.factor(dat)) { dat <- matrix(dat, ncol=1) }
  stopifnot(length(dim(dat)) == 2)

  # Check that mask is numeric {0, 1} or logical, and is 3D.
  if (is.numeric(mask)) {
    mask_vals <- unique(as.vector(mask))
    stopifnot(length(mask_vals) <= 2)
    stopifnot(all(mask_vals %in% c(0,1)))
    mask <- array(as.logical(mask), dim=dim(mask))
  }
  stopifnot(length(dim(mask)) == 3)

  # Other checks.
  stopifnot(is.vector(fill) && length(fill)==1)
  stopifnot(sum(mask) == nrow(dat))

  # Make volume and fill.
  if (is.data.frame(dat)) { dat <- as.matrix(dat) }
  vol <- matrix(fill, nrow=length(mask), ncol=ncol(dat))
  vol[which(mask),] <- dat
  dim(vol) <- if (ncol(dat)==1) { dim(mask) } else { c(dim(mask), ncol(dat)) }

  vol
}
