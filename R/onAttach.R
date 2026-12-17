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

  # If the "wb_path" option is not set, look for the Workbench, and say which
  # one was found (or how to indicate where it is). Only in an interactive
  # session: otherwise it is looked for when it is first needed.
  if (interactive()) {
    if (is.null(getOption("ciftiTools_wb_path"))) {
      wb_found <- find_wb_cmd()
      packageStartupMessage(welcome_msg(wb_found))
      if (!is.null(wb_found)) { .wb_found$told <- wb_found$path }
    }
  }

  invisible(NULL)
}

#' Welcome message
#' 
#' Print the welcome message.
#' 
#' @param wb_found The result of \code{\link{find_wb_cmd}}: the Connectome
#'  Workbench which was found, or \code{NULL} (default) if it was not.
#' @keywords internal
#' @return The message (length 1 character vector)
welcome_msg <- function(wb_found=NULL) {
  # Center a line within the 63-character interior of the banner.
  box_line <- function(x) {
    pad <- 63 - nchar(x)
    paste0("*", strrep(" ", floor(pad/2)), x, strrep(" ", ceiling(pad/2)), "*")
  }
  # The version is read from the installed package, so it follows DESCRIPTION.
  # The leading "0." is dropped: 0.22.0 is shown as 22.0.
  version <- sub("^0\\.", "", getNamespaceVersion("ciftiTools"))

  paste0(
    "\n*****************************************************************\n",
    box_line(paste0("Welcome to ciftiTools v", version, "!")), "\n",
    box_line("Please cite our paper in your work:"), "\n",
    box_line("> citation('ciftiTools')"),
    "\n*****************************************************************",
    if (is.null(wb_found)) {
      wb_path_request()
    } else {
      # Center each line under the 65-character banner. A line too long to
      # fit (e.g. a long Workbench path) is left as is.
      # Break after "the Connectome Workbench" and before "To use a different
      # one", then wrap each part.
      found_msg <- wb_found_msg(wb_found)
      found_parts <- regmatches(
        found_msg,
        gregexpr("(?<=Workbench) | (?=To use)", found_msg, perl=TRUE),
        invert=TRUE
      )[[1]]
      found_lines <- unlist(lapply(found_parts, strwrap, 63))
      pad <- pmax(0, floor((65 - nchar(found_lines)) / 2))
      paste0("\n", paste0(strrep(" ", pad), found_lines, collapse="\n"))
    },
    web_render_notice(),
    "\n*****************************************************************\n"
  )
}