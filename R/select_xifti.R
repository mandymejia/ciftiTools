#' Select columns of a \code{"xifti"}
#' 
#' Select column indices to keep in a \code{"xifti"}. Can also be used to
#'  reorder the columns.
#' 
#' Note: for selecting brainstructures to keep, use \code{\link{remove_xifti}}
#'  instead. 
#' 
#' For a dtseries \code{"xifti"} with \code{time_start} and \code{time_step}
#'  metadata, the time metadata is updated to match the selected columns. If
#'  \code{idx} is an evenly spaced, increasing sequence (or a single index),
#'  \code{time_start} becomes the time of the first selected column, and
#'  \code{time_step} is multiplied by the spacing of \code{idx}: e.g.
#'  \code{idx=seq(3, 9, 2)} adds two steps to \code{time_start} and doubles
#'  \code{time_step}. Otherwise (unevenly spaced, reordered or repeated
#'  columns), the result is not a regular time series, so \code{time_start}
#'  and \code{time_step} are removed from the metadata, with a message. The
#'  result is still a dtseries: if written to a CIFTI file, the Connectome
#'  Workbench defaults will be used (start at zero, with a step of one). Use
#'  \code{\link{convert_xifti}} to obtain a dscalar instead.
#' 
#' @inheritParams xifti_Param
#' @param idx The column indices to keep, in order.
#' @param add_meta Add \code{idx} to \code{xifti$meta$cifti$misc[[add_meta]]}
#'  for reference. Default: \code{"select"}. If \code{NULL} or an empty string,
#'  do not add a metadata entry.
#' 
#' @return The \code{"xifti"} with only the selected columns.
#' 
#' @family manipulating xifti
#' @export
select_xifti <- function(xifti, idx, add_meta="select") {
  # Check input.
  stopifnot(is.xifti(xifti))
  idx <- as.numeric(idx)
  if (any(idx < 1) || !all(idx == round(idx))) { 
    stop("`idx` are the indices to select, so they should be positive integers.")
  }
  T_ <- ncol_xifti(xifti)
  if (T_ < 1) { warning("No columns to select!"); return(xifti) }
  if (any(idx > T_)) { stop("At least one `idx` greater than the number of columns in the xifti (", T_, ").") }

  # Subset each relevant component.
  for (bs in names(xifti$data)) {
    if (!is.null(xifti$data[[bs]])) { xifti$data[[bs]] <- xifti$data[[bs]][,idx,drop=FALSE] }
  }
  if (!is.null(xifti$meta$cifti$names)) {
    xifti$meta$cifti$names <- xifti$meta$cifti$names[idx]
  }
  if (!is.null(xifti$meta$cifti$labels)) {
    xifti$meta$cifti$labels <- xifti$meta$cifti$labels[idx]
  }
  xifti$meta$cifti <- select_time_meta(xifti$meta$cifti, idx)
  if (length(add_meta) > 0 && nzchar(as.character(add_meta)[1])) {
    add_meta <- as.character(add_meta)
    if (length(add_meta) > 1) { warning("Using the first entry of `add_meta`.") }
    xifti$meta$cifti$misc[[add_meta]] <- idx
  }

  xifti
}

#' Update dtseries time metadata for selected columns
#' 
#' Update \code{time_start} and \code{time_step} in the \code{"xifti"} CIFTI
#'  metadata of a dtseries after selecting the columns \code{idx}. If
#'  \code{idx} is an evenly spaced, increasing sequence (or a single index),
#'  the two are updated to give the times of the selected columns. Otherwise,
#'  they are removed, with a message. 
#' 
#' Nothing is done if the intent is not dtseries, or if both \code{time_start}
#'  and \code{time_step} are absent.
#' 
#' @param cifti_meta The \code{xifti$meta$cifti} list, for the data before the
#'  selection.
#' @param idx The column indices which are selected: positive integers.
#' 
#' @return \code{cifti_meta}, with the time metadata updated.
#' 
#' @keywords internal
select_time_meta <- function(cifti_meta, idx) {
  if (is.null(cifti_meta$intent) || cifti_meta$intent != 3002) { return(cifti_meta) }
  t_start <- cifti_meta$time_start
  t_step <- cifti_meta$time_step
  if (is.null(t_start) && is.null(t_step)) { return(cifti_meta) }

  idx <- as.numeric(idx)
  if (length(idx) < 1) { return(cifti_meta) }
  idx_step <- if (length(idx) > 1) { unique(diff(idx)) } else { 1 }
  idx_is_regular <- length(idx_step) == 1 && idx_step >= 1

  # The first columns, in order: nothing to change.
  if (idx_is_regular && idx[1] == 1 && idx_step == 1) { return(cifti_meta) }

  if (idx_is_regular && !is.null(t_start) && !is.null(t_step)) {
    cifti_meta$time_start <- t_start + t_step * (idx[1] - 1)
    cifti_meta$time_step <- t_step * idx_step
  } else {
    cifti_meta["time_start"] <- list(NULL)
    cifti_meta["time_step"] <- list(NULL)
    # Not `ciftiTools_msg`: metadata is lost, so do not suppress by default.
    if (idx_is_regular) {
      # Only one of the two was present, so the times cannot be updated.
      message(
        "Only one of `time_start` and `time_step` is in the dtseries ",
        "metadata, so the times of the selected columns cannot be ",
        "determined: removing it."
      )
    } else {
      message(
        "The selected columns are not an evenly spaced, increasing sequence, ",
        "so the result is not a regular time series: removing `time_start` ",
        "and `time_step` from the dtseries metadata."
      )
    }
  }
  cifti_meta
}
