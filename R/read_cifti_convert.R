#' Read a CIFTI file quickly
#'
#' Read a CIFTI file by exporting it as a single GIFTI 
#'  using \code{-cifti-convert -to-gifti-ext} (\code{\link{read_cifti_flat}}), 
#'  and obtaining the brainordinate mapping using 
#'  \code{-nifti-information} (\code{\link{info_cifti}}). 
#' 
#' @inheritParams cifti_fname_Param
#' @inheritParams surfL_fname_Param
#' @inheritParams surfR_fname_Param
#' @inheritParams brainstructures_Param_existing
#' @inheritParams idx_Param
#' @param mwall_values If the medial wall mask is not present in the CIFTI, 
#'  infer it from these data values. Default: \code{c(NA, NaN)}. If \code{NULL}, 
#'  do not attempt to infer the medial wall mask from the data values.
#' @inheritParams verbose_Param_FALSE
#' @param ... Additional arguments to \code{read_cifti_flat}.
#'
#' @return A \code{"xifti"} object. See \code{\link{is.xifti}}.
#' 
#' @keywords internal
#' 
read_cifti_convert <- function(
  cifti_fname, 
  surfL_fname=NULL, surfR_fname=NULL,
  brainstructures="existing", idx=NULL,
  mwall_values=c(NA, NaN), verbose=FALSE, ...){

  # Check arguments.
  brainstructures <- match_input(
    brainstructures, c("left","right","subcortical","all","existing"),
    user_value_label="brainstructures"
  )
  if ("all" %in% brainstructures) { 
    brainstructures <- c("left","right","subcortical")
  }

  # Create the template.
  xifti <- template_xifti()

  # ----------------------------------------------------------------------------
  # Read files. ----------------------------------------------------------------
  # ----------------------------------------------------------------------------
  if (verbose) { exec_time <- Sys.time() }
  if (verbose) { message("Reading CIFTI file.") }

  # Read the CIFTI info.
  cifti_info <- info_cifti_and_rows(cifti_fname)
  xifti$meta <- cifti_info$meta
  if ("existing" %in% brainstructures) { 
    brainstructures <- xifti$meta$cifti$brainstructures
  }
  bs_present <- brainstructures %in% xifti$meta$cifti$brainstructures
  if (!all(bs_present)) {
    warning(paste0(
      "Only the following brainstructures are present in the CIFTI file: ",
      paste(xifti$meta$cifti$brainstructures, collapse=", "), "\n"
    ))
    brainstructures <- brainstructures[bs_present]
  }
  if (length(brainstructures) < 1) {
    stop("None of the requested brainstructures are present in the CIFTI file.")
  }

  # Select metadata columns if only some data columns will be read in.
  if (!is.null(idx)) {
    if (!is.numeric(idx) || length(idx) < 1 || !all(idx %in% seq_len(cifti_info$ncol))) {
      stop(
        "`idx` is invalid: must be positive integer(s) indicating column(s) of ",
        "the CIFTI. There are ", cifti_info$ncol, " columns."
      )
    }
    if (!is.null(xifti$meta$cifti$names)) {
      xifti$meta$cifti$names <- xifti$meta$cifti$names[idx]
    }
    if (!is.null(xifti$meta$cifti$labels)) {
      xifti$meta$cifti$labels <- xifti$meta$cifti$labels[idx]
    }
    # Update the time metadata of a dtseries.
    xifti$meta$cifti <- select_time_meta(xifti$meta$cifti, idx)

    xifti$meta$cifti$misc$idx <- idx
  }

  # Read the CIFTI data.
  xifti_data <- read_cifti_flat(cifti_fname, idx=idx, ...)
  if (get_cifti_extn(cifti_fname) == "dlabel.nii") {
    if (!all(round(xifti_data) == xifti_data)) {
      warning("The CIFTI file extension was \"dlabel.nii\" but the data values were not integers.")
    } else {
      mode(xifti_data) <- "integer"
    }
  }

  # Place cortex data into the \code{"xifti"} object. Use the rows of the CIFTI
  #   recorded for each brain model, rather than assuming their order.
  cifti_rows <- cifti_info$rows
  if ("left" %in% brainstructures) {
    cortex <- make_cortex(
      xifti_data[cifti_rows$left,, drop=FALSE],
      side = "left", 
      mwall = xifti$meta$cortex$medial_wall_mask$left,
      mwall_values=mwall_values,
      mwall_source="the CIFTI being read in",
    )
    xifti$data$cortex_left <- cortex$data
    xifti$meta$cortex$medial_wall_mask["left"] <- list(cortex$mwall)
  } else {
    xifti$meta$cortex$medial_wall_mask["left"] <- list(template_xifti()$meta$cortex$medial_wall_mask$left)
  }
  if ("right" %in% brainstructures) {
    cortex <- make_cortex(
      xifti_data[cifti_rows$right,, drop=FALSE],
      side = "right",
      mwall = xifti$meta$cortex$medial_wall_mask$right,
      mwall_values=mwall_values,
      mwall_source="the CIFTI being read in",
    )
    xifti$data$cortex_right <- cortex$data
    xifti$meta$cortex$medial_wall_mask["right"] <- list(cortex$mwall)
  } else {
    xifti$meta$cortex$medial_wall_mask["right"] <- list(template_xifti()$meta$cortex$medial_wall_mask$right)
  }

  # Place subcortical data into the \code{"xifti"} object.
  if ("subcortical" %in% brainstructures) {
    xifti$data$subcort <- xifti_data[cifti_rows$subcort,, drop=FALSE]
  } else {
    xifti$meta$subcort <- template_xifti()$meta$subcort
  }

  # Read surfaces.
  if (!is.null(surfL_fname) | !is.null(surfR_fname)) { 
    if(verbose) { message("...and surface(s).") }
  }
  if (!is.null(surfL_fname)) { xifti <- add_surf(xifti, surfL=surfL_fname) }
  if (!is.null(surfR_fname)) { xifti <- add_surf(xifti, surfR=surfR_fname) }

  # Finish.
  if (!is.xifti(xifti)) { stop("The \"xifti\" object was invalid.") }

  if (verbose) {
    message("Time difference of ", format(Sys.time() - exec_time))
    exec_time <- Sys.time()
  }

  structure(xifti, class="xifti")
}