#' List \code{ciftiTools} options
#' 
#' List the \code{ciftiTools} options, their current values, and descriptions.
#' 
#' @return \code{data.frame} describing the options
#' 
#' @export 
#' 
ciftiTools.listOptions <- function() {
  OptionName <- c('wb_path', 'EPS', 'suppress_msgs')
  CurrentValue <- lapply(OptionName, ciftiTools.getOption)
  CurrentValue[vapply(CurrentValue, is.null, FALSE)] <- "NULL"
  CurrentValue <- as.character(CurrentValue)
  Description <- c(
    "Path to the Connectome Workbench folder or executable.", 
    #"Default surface geometry: 'inflated', 'very inflated', or 'midthickness'.",
    "Tolerance for equality between floating-point numbers.",
    "Suppress some messages and warnings that are less important or very frequent."
  )
  wb_note <- ""
  if (is.null(getOption("ciftiTools_wb_path"))) {
    wb_found <- find_wb_cmd()
    wb_note <- if (is.null(wb_found)) {
      "Not set, and not found automatically. See `help(ciftiTools.setOption)`."
    } else {
      paste0("Not set: found automatically using ", wb_found$how, ".")
    }
  }
  Notes <- c(
    wb_note, 
    #"Data were provided [in part] by the Human Connectome Project, WU-Minn Consortium (Principal Investigators: David Van Essen and Kamil Ugurbil; 1U54MH091657) funded by the 16 NIH Institutes and Centers that support the NIH Blueprint for Neuroscience Research; and by the McDonnell Center for Systems Neuroscience at Washington University.", 
    "Currently only used to check that subcortical transformation matrices match that of the MNI template.", 
    ""
  )

  data.frame(OptionName=OptionName, CurrentValue=CurrentValue, Description=Description, Notes=Notes)
}

#' Validate a \code{ciftiTools} option and value
#' 
#' Checks if a ciftiTools option and value are valid.
#'
#' @param opt The option. 
#' @param val The value to set the option as.
#' 
#' @return The (corrected) \code{val}
#'
#' @keywords internal
#' 
ciftiTools.checkOption <- function(opt, val=NULL){
  stopifnot(opt %in% c("wb_path", "EPS", "suppress_msgs"))
  if (is.null(val)) { return(invisible(NULL)) }
  if (opt == "wb_path") {
    val <- get_wb_cmd_path(val)
  # } else if (opt == "surf") {
  #   val <- as.character(val)
  #   val <- match.arg(val, c("inflated", "very inflated", "midthickness"))
  } else if (opt == "EPS") {
    val <- as.numeric(val)
    stopifnot(length(val) == 1)
    stopifnot(val > 0)
    stopifnot(val < 1)
  } else if (opt == "suppress_msgs") {
    val <- as.logical(val)
    if (length(val) != 1 || is.na(val)) {
      stop("The `suppress_msgs` option must be `TRUE` or `FALSE`.")
    }
  } else { stop() }

  val
}

#' Set a \code{ciftiTools} option
#' 
#' Sets an R option (with prefix "ciftiTools_"). 
#'  See \code{\link{ciftiTools.listOptions}}.
#'
#' @section Connectome Workbench path:
#'  Most \code{ciftiTools} functions use the Connectome Workbench. If the
#'  \code{"wb_path"} option is set, with
#'  \code{ciftiTools.setOption("wb_path", "path/to/workbench")} or with
#'  \code{options(ciftiTools_wb_path="path/to/wb_command")}, that Workbench is
#'  always used. The path can be to the executable (\code{wb_command}, or
#'  \code{wb_command.exe} on Windows) or to the Workbench folder which contains
#'  it; only that path is searched.
#'
#'  If the option is not set, \code{ciftiTools} looks for the Workbench itself,
#'  and uses the first one it finds:
#'  \enumerate{
#'    \item{The environment variable \code{CIFTITOOLS_WB_PATH}: the path to the
#'      executable or to the Workbench folder, as for the option. For example,
#'      add the line \code{CIFTITOOLS_WB_PATH=/path/to/workbench} to the
#'      "~/.Renviron" file. Then the environment variable \code{CARET7DIR},
#'      which the HCP Pipelines use for the folder that contains
#'      \code{wb_command}.}
#'    \item{The \code{wb_command} on the \code{PATH}, as for
#'      \code{Sys.which("wb_command")}.}
#'    \item{The default install locations. On macOS: the
#'      "ConnectomeWorkbench.app" (or "wb_view.app", or "workbench" folder) in
#'      "/Applications" or "~/Applications", "~/workbench",
#'      "/opt/homebrew/bin", "/usr/local/bin", "/usr/local/workbench" and
#'      "/opt/workbench". On Linux: "/usr/bin", "/usr/local/bin",
#'      "/opt/workbench", "/usr/local/workbench", "~/workbench" and
#'      "~/Applications/workbench". On Windows: the "workbench" folder in
#'      "C:/", the "Program Files" folders, the user profile folder, or "~".}
#'  }
#'  The search does not change the option. The Workbench which was found is
#'  named in the message printed when \code{ciftiTools} is attached in an
#'  interactive session, by \code{\link{ciftiTools.listOptions}}, and, if the
#'  \code{"suppress_msgs"} option is \code{FALSE}, in a message the first time
#'  the Workbench is used. \code{ciftiTools.getOption("wb_path")} returns its
#'  path. Set the option to \code{NULL} to search again instead of using a
#'  path which was set.
#'
#' @param opt The option. 
#' @param val The value to set the option as.
#'
#' @return A named list with the new option value, invisibly
#' 
#' @export
#'
ciftiTools.setOption <- function(opt, val) {
  opt <- match.arg(opt, c("wb_path", "EPS", "suppress_msgs"))
  val <- ciftiTools.checkOption(opt, val)
  val <- list(val)
  names(val) <- paste0("ciftiTools_", opt)
  options(val)
  invisible(val)
}

#' Get a \code{ciftiTools} option
#' 
#' Gets an R option (with prefix "ciftiTools_") value. 
#'  See \code{\link{ciftiTools.listOptions}}.
#'
#' If the \code{"wb_path"} option is not set, the Connectome Workbench is
#'  looked for, and the path to the executable which was found is returned: see
#'  the "Connectome Workbench path" section of
#'  \code{\link{ciftiTools.setOption}}.
#'
#' @param opt The option.
#'
#' @return The value of the option. For \code{"wb_path"}, \code{NULL} if the
#'  option is not set and the Connectome Workbench was not found.
#' 
#' @export
#'
ciftiTools.getOption <- function(opt) {
  val <- getOption(
    paste0("ciftiTools_", opt), 
    default=switch(opt, EPS=1e-8, suppress_msgs=TRUE, wb_path=NULL)
  )
  # The Workbench is looked for only if the option is not set.
  if (is.null(val) && identical(opt, "wb_path")) { val <- find_wb_cmd()$path }
  val
}