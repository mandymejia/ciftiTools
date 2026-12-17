#' Resample a \code{"surf"} object
#'
#' Resample a \code{"surf"} object by writing it to a GIFTI, using the Connectome
#'  Workbench to resample it, and then reading the new file. The barycentric 
#'  resampling method, which is recommended for anatomical surfaces, will be 
#'  used. 
#'
#' @param surf A \code{"surf"} object
#' @param resamp_res The desired resolution. Ignored if
#'  \code{sphere_target_fname} is provided.
#' @param hemisphere \code{"left"} or \code{"right"}. Only used if not indicated by 
#'  \code{surf$hemisphere}. An error will be raised if it does not match the 
#'  hemisphere indicated in the intermediate written GIFTI. 
#' @param sphere_original_fname,sphere_target_fname (Optional) File paths to
#'  sphere surface GIFTIs: one on the same mesh as \code{surf}, and one in
#'  register with it on the desired mesh. If \code{NULL} (default), the spheres
#'  are created with the Workbench command \code{-surface-create-sphere} at the
#'  resolution of \code{surf} and at \code{resamp_res}. That only works for
#'  surfaces on such a mesh, e.g. those made by \code{\link{load_surf}} or by
#'  \code{resample_surf} itself. A surface on a subject's native mesh (e.g.
#'  from FreeSurfer or fMRIPrep) needs its own registered sphere, e.g. the
#'  FreeSurfer \code{?h.sphere.reg} converted to GIFTI, along with a target
#'  sphere in register with it, e.g. the HCP \code{fs_LR-deformed_to-fsaverage}
#'  spheres to resample to the fs_LR mesh.
#' 
#' @return The new \code{"surf"}
#' 
#' @family surface-related
#' @export
#'
#' @section Connectome Workbench:
#' This function interfaces with the \code{"-surface-resample"} Workbench command.
#' 
resample_surf <- function(
  surf, resamp_res=NULL, hemisphere=c("left", "right"),
  sphere_original_fname=NULL, sphere_target_fname=NULL){

  surf <- make_surf(surf)

  if (!is.null(surf$hemisphere)) { hemisphere <- surf$hemisphere }

  original_res <- nrow(surf$vertices)

  if (!is.null(sphere_original_fname)) {
    sphere_original_res <- nrow(read_surf(sphere_original_fname)$vertices)
    if (sphere_original_res != original_res) {
      stop(
        "`sphere_original_fname` has ", sphere_original_res, " vertices, but ",
        "`surf` has ", original_res, ". It must be on the same mesh as `surf`."
      )
    }
  }
  if (is.null(sphere_target_fname) && is.null(resamp_res)) {
    stop("Provide either `resamp_res` or `sphere_target_fname`.")
  }

  # (A per-call directory, so that concurrent calls do not share the files.)
  tdir <- tempfile("ciftiTools_")
  dir.create(tdir)
  on.exit(unlink(tdir, recursive=TRUE), add=TRUE)

  # Write the surface to a GIFTI.
  gii_pre <- format_path("to_resample.surf.gii", tdir, 2)
  write_surf_gifti(surf, gii_pre, hemisphere)

  # Resample.
  gii_post <- format_path("to_read.surf.gii", tdir, 2)
  resample_gifti(
    gii_pre, gii_post, hemisphere=hemisphere,
    original_res = original_res, 
    resamp_res=resamp_res, resamp_method="barycentric",
    sphere_original_fname=sphere_original_fname,
    sphere_target_fname=sphere_target_fname
  )
  
  # Read new file.
  make_surf(gii_post, hemisphere)
}
