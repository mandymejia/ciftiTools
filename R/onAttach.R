#' Apply platform overrides on load
#'
#' Runs whenever the namespace loads, so the overrides (e.g. the web render
#' backend on macOS 26+) also apply when ciftiTools is used without being
#' attached, as in `ciftiTools::view_xifti_surface()`. `.onAttach` runs after
#' this, so its welcome banner can describe them.
#'
#' rgl is imported, so it has already loaded by now. That is fine: rgl reads
#' the `rgl.useNULL` option each time it opens a scene, not only on load.
#' @noRd
.onLoad <- function(libname, pkgname) {
  apply_platform_overrides()
  invisible(NULL)
}

#' Message on attach
#' 
#' Direct user to indicate Connectome Workbench path.
#'
#' @param ... Not used
#' 
#' @return \code{NULL}, invisibly
#'
#' @keywords internal
.onAttach <- function(...) {
  # Set the defaults, unless the options were already set by the user.
  if (is.null(getOption("ciftiTools_EPS"))) {
    ciftiTools.setOption("EPS", 1e-8)
  }
  if (is.null(getOption("ciftiTools_suppress_msgs"))) {
    ciftiTools.setOption("suppress_msgs", TRUE)
  }

  # Platform overrides were already applied by `.onLoad`, so the welcome
  # banner can include the web-render notice (see R/platform.R).

  if (interactive()) {
    if (is.null(getOption("ciftiTools_wb_path"))) {
      packageStartupMessage(welcome_msg())
    }
  }

  invisible(NULL)
}

#' Welcome message
#' 
#' Print the welcome message.
#' 
#' @keywords internal
#' @return The message (length 1 character vector)
welcome_msg <- function() {
  paste0(
    "\n*****************************************************************\n",
    "*   Welcome to ciftiTools! Please cite our paper in your work:  *\n",
    "*                   > citation('ciftiTools')                    *",
    "\n*****************************************************************",
    wb_path_request(),
    web_render_notice(),
    "\n*****************************************************************\n"
  )
}