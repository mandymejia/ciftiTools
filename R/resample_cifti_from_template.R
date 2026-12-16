#' Resample a CIFTI from a template
#'
#' Resample a CIFTI from a template, ensuring the new CIFTI's resolution matches
#'  that of the template.
#'
#'  The cortical data is resampled with the barycentric method, and the
#'  subcortical data with cubic spline interpolation. For adaptive resampling
#'  of the cortical data, which the Connectome Workbench recommends when
#'  downsampling, use \code{\link{resample_cifti}}.
#' 
#' @param original_fname A CIFTI file to resample.
#' @param template_fname A CIFTI file to use as the template.
#' @param target_fname The file name to save the resampled CIFTI.
#'
#' @return The \code{target_fname}, invisibly
#' 
#' @family manipulating xifti
#' @export
#'
#' @section Connectome Workbench:
#' This function interfaces with the \code{"-cifti-resample"} Workbench command.
#' 
resample_cifti_from_template <- function(
  original_fname, template_fname, target_fname){
  
  # Check brainstructures. The resampled CIFTI will have the brainstructures
  #   of the template, so each of them must be in the original CIFTI too.
  original_info <- info_cifti(original_fname)
  brainstructures <- original_info$cifti$brainstructures
  template_info <- info_cifti(template_fname)
  template_brainstructures <- template_info$cifti$brainstructures
  for (b in template_brainstructures) {
    if (!(b %in% brainstructures)) {
      stop(paste(
        "The", b,
        "brainstructure is in the template CIFTI but not in the original."
      ))
    }
  }
  bs_dropped <- setdiff(brainstructures, template_brainstructures)
  if (length(bs_dropped) > 0) {
    ciftiTools_warn(paste0(
      "The original CIFTI has these brainstructures which are not in the ",
      "template, so they will not be in the resampled CIFTI: ",
      paste(bs_dropped, collapse=", "), "."
    ))
  }
  brainstructures <- template_brainstructures

  # Build the Connectome Workbench command.
  cmd <- paste(
    "-cifti-resample",
    sys_path(original_fname),
    "COLUMN",
    sys_path(template_fname),
    "COLUMN",
    "BARYCENTRIC",
    "CUBIC",
    sys_path(target_fname)
  )

  # Cortical spheres.
  if ("left" %in% brainstructures || "right" %in% brainstructures) {
    original_res <- infer_resolution(original_info)
    resamp_res <- infer_resolution(template_info)
    for (h in which(c("left", "right") %in% brainstructures)) {
      if (is.na(original_res[h]) || original_res[h] == 0) {
        stop(
          "Could not infer the resolution of the ", c("left", "right")[h],
          " cortex in the original CIFTI from its metadata."
        )
      }
      if (is.na(resamp_res[h]) || resamp_res[h] == 0) {
        stop(
          "Could not infer the resolution of the ", c("left", "right")[h],
          " cortex in the template CIFTI from its metadata."
        )
      }
    }
    # `write_spheres` makes both hemispheres. If one is absent, use the
    #   resolution of the other; its sphere will not be used.
    bs_absent <- !(c("left", "right") %in% brainstructures)
    original_res[bs_absent] <- original_res[!bs_absent]
    resamp_res[bs_absent] <- resamp_res[!bs_absent]

    tdir <- tempfile("ciftiTools_")
    dir.create(tdir)
    on.exit(unlink(tdir, recursive=TRUE), add=TRUE)
    # Create original sphere.
    sphereL_original_fname <- format_path(paste0("sphereL_", original_res[1], ".surf.gii"), tdir, mode=2)
    sphereR_original_fname <- format_path(paste0("sphereR_", original_res[2], ".surf.gii"), tdir, mode=2)
    write_spheres(sphereL_original_fname, sphereR_original_fname, original_res)
    # Create target sphere.
    sphereL_target_fname <- format_path(paste0("sphereL_target_", resamp_res[1], ".surf.gii"), tdir, mode=2)
    sphereR_target_fname <- format_path(paste0("sphereR_target_", resamp_res[2], ".surf.gii"), tdir, mode=2)
    write_spheres(sphereL_target_fname, sphereR_target_fname, resamp_res)

    if ("left" %in% brainstructures) {
      cmd <- paste(
        cmd, "-left-spheres",
        sys_path(sphereL_original_fname), sys_path(sphereL_target_fname)
      )
    }
    if ("right" %in% brainstructures) {
      cmd <- paste(
        cmd, "-right-spheres",
        sys_path(sphereR_original_fname), sys_path(sphereR_target_fname)
      )
    }
  }

  # Run command.
  run_wb_cmd(cmd)
  if (!file.exists(target_fname)) {
    stop("The resampled CIFTI file could not be written: ", target_fname)
  }

  invisible(target_fname)
}