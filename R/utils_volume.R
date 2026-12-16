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
#'  This effectively undoes a crop.
#'
#' A 4D array is padded along its first three (spatial) dimensions only.
#'
#' The exported version of this function is \code{pad_vol} in the
#'  \code{fMRItools} package, along with \code{crop_vol}, \code{uncrop_vol}
#'  and \code{vox_locations}. This internal copy is kept in \code{ciftiTools}
#'  only because \code{\link{info_cifti}} uses it.
#'
#' @param x A 3D (or 4D) array, e.g.
#'  \code{unvec_vol(xifti$data$subcort, xifti$meta$subcort$mask)}.
#' @param padding A \eqn{3 \times 2} matrix indicating the number of
#'  slices to add at the beginning (first column) and end (second column) of
#'  each of the three spatial dimensions. The numbers must be non-negative
#'  integers.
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
