#' Concatenate \code{"xifti"}s 
#' 
#' Concatenate \code{"xifti"} objects along the columns. They must have the same
#'  brainstructures and resolutions. The first \code{"xifti"}'s metadata will be 
#'  retained, including its intent.
#' 
#' @param ...,xifti_list Provide as arguments the \code{"xifti"}s to 
#'  concatenate, OR the single argument \code{xifti_list} which should be a 
#'  list of \code{"xifti"}s. (If \code{xifti_list} is provided all other
#'  inputs will be ignored.)
#' 
#' @return The concatenated \code{"xifti"}
#' 
#' @family manipulating xifti
#' @export
merge_xifti <- function(..., xifti_list=NULL) {
  if (is.null(xifti_list)) { xifti_list <- list(...) }
  if (length(xifti_list) < 1) { stop("No `'xifti'` objects were provided.") }
  if (!all(vapply(xifti_list, is.xifti, FALSE, messages=FALSE))) {
    stop("At least one input was not a `'xifti'`.")
  }

  xifti_out <- xifti_list[[1]]
  L <- length(xifti_list)

  for (bs in names(xifti_out$data)) {
    bs_sizes <- unique(vapply(xifti_list, function(x){ifelse(is.null(x$data[[bs]]), 0, nrow(x$data[[bs]]))}, 0))
    if (length(bs_sizes) > 1) { stop(bs, " dims are not identical across the `'xifti'`.") }
    if (bs_sizes > 0) { xifti_out$data[[bs]] <- do.call(cbind, lapply(xifti_list, function(x){x$data[[bs]]})) }
  }

  # The same number of rows is not enough: the rows must also represent the
  #   same locations.
  for (ii in seq_len(L)[-1]) {
    for (side in c("left", "right")) {
      if (is.null(xifti_out$data[[paste0("cortex_", side)]])) { next }
      mwall1 <- xifti_out$meta$cortex$medial_wall_mask[[side]]
      mwall2 <- xifti_list[[ii]]$meta$cortex$medial_wall_mask[[side]]
      if (is.null(mwall1) && !is.null(mwall2)) {
        mwall1 <- rep(TRUE, length(mwall2))
      } else if (is.null(mwall2) && !is.null(mwall1)) {
        mwall2 <- rep(TRUE, length(mwall1))
      }
      if (!identical(mwall1, mwall2)) {
        stop(
          "The `'xifti'` at index ", ii, " has a different medial wall mask ",
          "for the ", side, " cortex than the first `'xifti'`."
        )
      }
    }
    if (!is.null(xifti_out$data$subcort)) {
      if (!identical(xifti_out$meta$subcort$mask, xifti_list[[ii]]$meta$subcort$mask)) {
        stop(
          "The `'xifti'` at index ", ii, " has a different subcortical mask ",
          "than the first `'xifti'`."
        )
      }
      if (!all(
        as.character(xifti_out$meta$subcort$labels) ==
        as.character(xifti_list[[ii]]$meta$subcort$labels)
      )) {
        stop(
          "The `'xifti'` at index ", ii, " has different subcortical labels ",
          "than the first `'xifti'`."
        )
      }
    }
  }

  # Check names.
  xifti_names <- lapply(xifti_list, function(x){x$meta$cifti$names})
  if (!all(vapply(xifti_names, is.null, FALSE))) {
    for (ii in seq(L)) {
      if (is.null(xifti_list[[ii]]$meta$cifti$names)) {
        xifti_list[[ii]]$meta$cifti$names <- rep("", ncol_xifti(xifti_list[[ii]]))
      }
    }
    if (is.null(xifti_out$meta$cifti$intent) || xifti_out$meta$cifti$intent != 3002) {
      xifti_out$meta$cifti$names <- do.call(c, lapply(xifti_list, function(x){x$meta$cifti$names})) 
    } else {
      # Will overwrite if this component already exists...
      xifti_out$meta$cifti$misc$names <- do.call(c, lapply(xifti_list, function(x){x$meta$cifti$names})) 
    }
  }

  # Check labels.
  # A mixture of label & non-label xiftis shouldn't happen anyway, since the medial
  #   wall is typically masked out for non-label xiftis but not in label xiftis.
  xifti_labels <- lapply(xifti_list, function(x){x$meta$cifti$labels})
  if (!is.null(xifti_out$meta$cifti$intent) && xifti_out$meta$cifti$intent == 3007) {
    if (any(vapply(xifti_labels, is.null, FALSE))) {
      stop(
        "The first `'xifti'` is a dlabel, but at least one other is not, so ",
        "the result would have data columns without a label table. Convert ",
        "them to the same intent first: see `convert_xifti`."
      )
    }
  }
  if (!all(vapply(xifti_labels, is.null, FALSE))) {
    for (ii in seq(L)) {
      if (is.null(xifti_list[[ii]]$meta$cifti$labels)) {
        xifti_list[[ii]]$meta$cifti$labels <- rep(list(NULL), ncol(xifti_list[[ii]]))
      }
    }
    if (is.null(xifti_out$meta$cifti$intent) || xifti_out$meta$cifti$intent == 3007) {
      xifti_out$meta$cifti$labels <- do.call(c, lapply(xifti_list, function(x){x$meta$cifti$labels})) 
    } else {
      # Will overwrite if this component already exists...
      xifti_out$meta$cifti$misc$labels <- do.call(c, lapply(xifti_list, function(x){x$meta$cifti$labels})) 
    }
  }

  if (!is.xifti(xifti_out)) { stop("Could not merge the inputs into a valid `'xifti'` object.") }

  xifti_out
}