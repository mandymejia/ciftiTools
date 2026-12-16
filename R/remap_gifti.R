#' Remap GIFTI metric or label data
#' 
#' Remap GIFTI metric or label data between two different spaces, such as
#'  between FreeSurfer fsaverage group data and fs_LR group data. This function
#'  is a wrapper to \code{\link{resample_gifti}}.
#' 
#' @param original_fname The GIFTI file to remap.
#' @param target_fname Where to save the remapped file.
#' @param hemisphere \code{"left"} (default) or \code{"right"}. The hemisphere
#'  indicated in the metadata of a metric or label GIFTI is not checked against
#'  this argument.
#' @param remap_method \code{"adaptive"} (default) or \code{"barycentric"}
#'  resampling. These options correspond to the Workbench command options
#'  \code{"ADAP_BARY_AREA"} and \code{"BARYCENTRIC"}, respectively.
#' 
#'  For remapping between fs_LR and FreeSurfer fsaverage, in either
#'  direction, adaptive resampling should be used for metric and label data:
#'  see the HCP document "How do I map data between FreeSurfer and HCP?".
#' @param area_original_fname,area_target_fname File paths to the surfaces,
#'  or vertex area metric files (".shape.gii"), to use for vertex area
#'  correction during adaptive resampling. Required if
#'  \code{remap_method} is \code{"adaptive"}.
#'  For group data, use the average vertex area files (the
#'  "midthickness_va_avg" ".shape.gii" files) distributed with the HCP Pipelines in
#'  "global/templates/standard_mesh_atlases/resample_fsaverage", which also
#'  has the spheres. For individual data, use the subject's midthickness
#'  surfaces.
#' @param ROIcortex_original_fname,ROIcortex_target_fname 
#'  \code{ROIcortex_original_fname} is the name of the ROI file corresponding to
#'  \code{original_fname}. Leave as \code{NULL} (default) if not applicable. If
#'  provided, then also provide \code{ROIcortex_target_fname} to say where to
#'  write the remapped ROI file. 
#' @param sphere_original_fname,sphere_target_fname File paths to the sphere
#'  surfaces in the original and target spaces.
#' 
#' @return A named character vector, invisibly: the remapped GIFTI file name
#'  (named by the file type), and the remapped ROI file name (\code{"ROI"}) if
#'  \code{ROIcortex_original_fname} was provided.
#' 
#' @family gifting
#' @export
#' 
#' @section Connectome Workbench:
#' This function interfaces with the \code{"-metric-resample"}, \code{"-label-resample"},
#'  and/or \code{"-surface-resample"} Workbench commands, depending on the input.
#' 
remap_gifti <- function(
  original_fname, target_fname,
  hemisphere=c("left", "right"),
  remap_method=c("adaptive", "barycentric"),
  area_original_fname=NULL, area_target_fname=NULL,
  ROIcortex_original_fname=NULL, ROIcortex_target_fname=NULL,
  sphere_original_fname=NULL, sphere_target_fname=NULL
){
  hemisphere <- match.arg(hemisphere, c("left", "right"))
  remap_method <- match.arg(remap_method, c("adaptive", "barycentric"))

  resample_gifti(
    original_fname=original_fname,
    target_fname=target_fname,
    hemisphere=hemisphere,
    resamp_method=remap_method,
    area_original_fname=area_original_fname,
    area_target_fname=area_target_fname,
    ROIcortex_original_fname=ROIcortex_original_fname,
    ROIcortex_target_fname=ROIcortex_target_fname,
    sphere_original_fname=sphere_original_fname,
    sphere_target_fname=sphere_target_fname
  )
}