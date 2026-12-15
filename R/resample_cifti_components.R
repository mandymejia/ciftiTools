#' Resample a series of GIFTIs related to a CIFTI file
#'
#' Performs spatial resampling of various CIFTI file components on
#'  the cortical surface. (The subcortical data is not resampled here.)
#'  GIFTI surface geometry files can additionally be included: see
#'  \code{surfL_original_fname} and \code{surfR_original_fname}.
#'
#' Step 1: Generate spheres in the original and target resolutions
#'  Step 2: Use -metric-resample or -label-resample to resample the cortex
#'  data and ROI files
#'  Step 3: Use -surface-resample to resample the surface files
#'
#' @param original_res The original resolution(s) of the CIFTI cortical surface(s).
#' @inheritParams resamp_res_Param_required
#' @inheritParams resamp_method_Param
#' @inheritParams area_original_Param
#' @inheritParams area_target_Param
#' @param sphereL_original_fname,sphereR_original_fname,sphereL_target_fname,sphereR_target_fname
#'  (Optional) File paths to the sphere surfaces in the original and target
#'  resolutions, for the left and right cortex. Used to resample the cortex
#'  data (not the surface geometry). If not provided, spheres are generated
#'  based on \code{original_res} and \code{resamp_res}.
#' @param cortexL_original_fname,cortexR_original_fname (Optional) File path of
#'  GIFTI data for \[left/right\] cortex to resample.
#' @param cortexL_target_fname,cortexR_target_fname (Optional) File path to
#'  save the resampled GIFTI data for \[left/right\] cortex as.
#'  If NULL (default) and \code{cortex[L/R]_original_fname} was provided, it
#'  will be named by \code{\link{resample_cifti_default_fname}}.
#' @param ROIcortexL_original_fname,ROIcortexR_original_fname (Optional) File
#'  path of GIFTI ROI corresponding to \code{cortex[L/R]_original_fname} to
#'  resample.
#' @param ROIcortexL_target_fname,ROIcortexR_target_fname (Optional) File path
#'  to save the resampled GIFTI ROI corresponding to
#'  \code{cortex[L/R]_target_fname} as.
#'  If NULL (default) and \code{ROIcortex[L/R]_original_fname} was provided, it
#'  will be named by \code{\link{resample_cifti_default_fname}}.
#' @inheritParams surfL_original_fname_Param
#' @inheritParams surfR_original_fname_Param
#' @inheritParams surfL_target_fname_Param
#' @inheritParams surfR_target_fname_Param
#' @inheritParams read_dir_Param_separated
#' @inheritParams write_dir_Param_generic
#'
#' @return A named character vector of file paths to each resampled file
#'
#' @importFrom gifti readgii
#'
#' @keywords internal
#'
resample_cifti_components <- function(
  original_res=NULL,
  resamp_res=NULL, resamp_method=NULL,
  areaL_original_fname=NULL, areaR_original_fname=NULL,
  areaL_target_fname=NULL, areaR_target_fname=NULL,
  cortexL_original_fname=NULL, cortexR_original_fname=NULL,
  cortexL_target_fname=NULL, cortexR_target_fname=NULL,
  ROIcortexL_original_fname=NULL, ROIcortexR_original_fname=NULL,
  ROIcortexL_target_fname=NULL, ROIcortexR_target_fname=NULL,
  sphereL_original_fname=NULL, sphereR_original_fname=NULL,
  sphereL_target_fname=NULL, sphereR_target_fname=NULL,
  surfL_original_fname=NULL, surfR_original_fname=NULL,
  surfL_target_fname=NULL, surfR_target_fname=NULL,
  read_dir=NULL, write_dir=NULL) {

  original_fnames <- list(
    areaL=areaL_original_fname, areaR=areaR_original_fname,
    cortexL=cortexL_original_fname, cortexR=cortexR_original_fname,
    ROIcortexL=ROIcortexL_original_fname, ROIcortexR=ROIcortexR_original_fname,
    sphereL=sphereL_original_fname, sphereR=sphereR_original_fname,
    surfL=surfL_original_fname, surfR=surfR_original_fname
  )
  original_fnames <- original_fnames[!vapply(original_fnames, is.null, FALSE)]

  target_fnames <- list(
    areaL=areaL_target_fname, areaR=areaR_target_fname,
    cortexL=cortexL_target_fname, cortexR=cortexR_target_fname,
    ROIcortexL=ROIcortexL_target_fname, ROIcortexR=ROIcortexR_target_fname,
    sphereL=sphereL_target_fname, sphereR=sphereR_target_fname,
    surfL=surfL_target_fname, surfR=surfR_target_fname
  )
  target_fnames <- target_fnames[!vapply(target_fnames, is.null, FALSE)]

  all_labels <- c(
    "areaL", "areaR", "cortexL", "cortexR",
    "ROIcortexL", "ROIcortexR", "sphereL", "sphereR",
    "surfL", "surfR"
  )

  # Check original files.
  stopifnot(is.list(original_fnames))
  stopifnot(length(original_fnames) > 0)
  stopifnot(all(names(original_fnames) %in% all_labels))
  original_fnames <- lapply(original_fnames, format_path, read_dir, mode=4)
  if (!all(vapply(original_fnames, file.exists, FALSE))) {
    stop(paste("This file(s) to resample does not exist:\n\n",
      paste(unique(as.character(original_fnames)[
        !vapply(original_fnames, file.exists, FALSE)]), collapse="\n")
    ))
  }

  # Check target files.
  stopifnot(is.list(target_fnames))
  if (length(target_fnames) > 0) {
    stopifnot(all(names(target_fnames) %in% all_labels))
    missing_original <- !(names(target_fnames) %in% names(original_fnames))
    if (sum(missing_original) > 0) {
      ciftiTools_warn(paste0(
        "Ignoring these resampling targets because",
        " their original files were not provided:\n",
        paste(names(target_fnames)[
          !vapply(target_fnames, is.null, FALSE)][missing_original], collapse="\n"),
        "\n"
      ))
    }
  }
  if (length(unique(as.character(target_fnames))) != length(target_fnames)) {
    print(target_fnames)
    stop(paste0(
      "The file paths for the resampled components are printed above. ",
      "Some file paths were identical, but ",
      "the same path cannot be used to write out different components. ",
      "Check if identical file names were specified, or if any provided ",
      "file name overlapped with a default file name.\n\n"
    ))
  }

  # Use default file names for targets without a specified file name.
  for (ii in seq_len(length(original_fnames))) {
    if (names(original_fnames)[ii] %in% c("areaL", "areaR", "sphereL", "sphereR")) { next }
    lab <- names(original_fnames)[ii]
    if (is.null(target_fnames[[lab]])) {
      target_fnames[[lab]] <- resample_cifti_default_fname(
        original_fnames[[lab]], resamp_res
      )
    }
    target_fnames[[lab]] <- format_path(target_fnames[[lab]], write_dir, mode=2)
  }

  # [TO DO]: error if a file name is absolute?

  # Step 1: Generate the spheres. Each resolution is generated only once,
  #   rather than in every `resample_gifti` call.
  sphere_dir <- tempfile("ciftiTools_spheres_")
  dir.create(sphere_dir)
  on.exit(unlink(sphere_dir, recursive=TRUE), add=TRUE)
  spheres <- list()
  get_sphere <- function(res, is_left, is_original) {
    res_name <- format(res, scientific=FALSE)
    if (is.null(spheres[[res_name]])) {
      q <- write_spheres(
        paste0("sphereL_", res_name, ".surf.gii"),
        paste0("sphereR_", res_name, ".surf.gii"),
        res, write_dir=sphere_dir
      )
      q$res <- nrow(readgii(q$sphereL_fname)$data$pointset)
      spheres[[res_name]] <<- q
    }
    q <- spheres[[res_name]]
    # Check that the sphere is of compatible resolution.
    if (is_original && q$res != res) {
      stop(paste(
        "Unable to create sphere with matching resolution to input GIFTI.",
        "Please provide `sphere_original_fname` (and `sphere_target_fname`)",
        "instead of `original_res` (and `resamp_res`)."
      ))
    }
    if (is_left) { q$sphereL_fname } else { q$sphereR_fname }
  }
  is_res <- function(res) {
    length(res)==1 && is.numeric(res) && !is.na(res) && res > 0
  }

  # Step 2 and 3: Use -metric-resample or -surface-rsample to resample
  #   cortex, ROI, and surface files into target resolution.

  resample_gifti_kwargs_common <- list(
    resamp_res=resamp_res,
    #   Since we already appended read/write/sphere_target directories,
    #     set them to NULL.
    read_dir=NULL, write_dir=NULL
  )
  for (ii in seq_len(length(original_fnames))) {
    lab <- names(original_fnames)[ii]
    # Check if this file should be skipped.
    if (grepl("ROI", lab)) { next }  # Obtained with cortex[L/R].
    # Get additional kwargs.
    is_left <- substr(lab, nchar(lab), nchar(lab)) == "L" # last char: L or R.
    resample_kwargs <- c(resample_gifti_kwargs_common, list(
      original_fname=original_fnames[[lab]], target_fname=target_fnames[[lab]],
      hemisphere=ifelse(is_left, "left", "right")
    ))

    # Resample cortical data.
    if (lab %in% c("cortexL", "cortexR")) {
      area_lab <- ifelse(is_left, "areaL", "areaR")
      if (area_lab %in% names(original_fnames)) {
        resample_kwargs <- c(
          resample_kwargs, list(
            area_original_fname=original_fnames[[area_lab]]
          )
        )
      }
      if (area_lab %in% names(target_fnames)) {
        resample_kwargs <- c(
          resample_kwargs, list(
            area_target_fname=target_fnames[[area_lab]]
          )
        )
      }
      sphere_lab <- ifelse(is_left, "sphereL", "sphereR")
      if (sphere_lab %in% names(original_fnames)) {
        resample_kwargs <- c(
          resample_kwargs, list(
            sphere_original_fname=original_fnames[[sphere_lab]]
          )
        )
      } else {
        # `original_res` has one entry, or one for each hemisphere.
        lab_res <- original_res
        if (length(lab_res) == 2) { lab_res <- lab_res[[ifelse(is_left, 1, 2)]] }
        # (If the resolution is not known, `resample_gifti` will infer it.)
        if (is_res(lab_res)) {
          resample_kwargs <- c(
            resample_kwargs, list(
              original_res=lab_res,
              sphere_original_fname=get_sphere(lab_res, is_left, TRUE)
            )
          )
        }
      }
      if (sphere_lab %in% names(target_fnames)) {
        resample_kwargs <- c(
          resample_kwargs, list(
            sphere_target_fname=target_fnames[[sphere_lab]]
          )
        )
      } else if (is_res(resamp_res)) {
        resample_kwargs <- c(
          resample_kwargs, list(
            sphere_target_fname=get_sphere(resamp_res, is_left, FALSE)
          )
        )
      }
      ROI_lab <- ifelse(is_left, "ROIcortexL", "ROIcortexR")
      if (ROI_lab %in% names(target_fnames)) {
        resample_kwargs <- c(
          resample_kwargs, list(
            ROIcortex_original_fname=original_fnames[[ROI_lab]],
            ROIcortex_target_fname=target_fnames[[ROI_lab]]
          )
        )
      }
      resample_kwargs <- c(
        resample_kwargs, list(resamp_method=resamp_method)
      )
      file_type <- ifelse(grepl(".label.gii", original_fnames[[lab]], fixed=TRUE), "label", "metric")
      do.call(resample_gifti, c(resample_kwargs, list(file_type=file_type)))

    # Resample surfaces.
    } else if (lab %in% c("surfL", "surfR")) {
      # The surface may have a different resolution than the data.
      lab_res <- nrow(readgii(original_fnames[[lab]])$data$pointset)
      if (is_res(lab_res)) {
        resample_kwargs <- c(
          resample_kwargs, list(
            original_res=lab_res,
            sphere_original_fname=get_sphere(lab_res, is_left, TRUE)
          )
        )
      }
      if (is_res(resamp_res)) {
        resample_kwargs <- c(
          resample_kwargs, list(
            sphere_target_fname=get_sphere(resamp_res, is_left, FALSE)
          )
        )
      }
      do.call(resample_gifti, c(resample_kwargs, list(file_type="surface")))
    }
  }

  invisible(unlist(target_fnames))
}
