#' Request \code{"wb_path"}
#' 
#' Print a message requesting that the \code{ciftiTools} option \code{"wb_path"}
#'  be set.
#' 
#' @keywords internal
#' @return The message (length 1 character vector)
wb_path_request <- function() {
  paste(
    "\nciftiTools requires the path to the Connectome Workbench folder, ",
    "  or directly to `wb_command(.exe)`. Please execute the command  ",
    "      > ciftiTools.setOption('wb_path', 'path/to/workbench')     ",
    "                                                                 ",
    "  If you do not have the Connectome Workbench, install it here:  ",
    "      humanconnectome.org/software/get-connectome-workbench      ",
    sep='\n'
  )
}

#' Possible Connectome Workbench executables for a path
#'
#' Lists the existing Connectome Workbench executables that a path refers to:
#'  the path itself if it is the executable, or the executables within it if
#'  it is the Workbench folder (or app), a "bin" folder of the Workbench, or
#'  the folder which contains the Workbench folder (or app). Only looks within
#'  \code{wb_path}. Does not print anything.
#'
#' @param wb_path Path to the Connectome Workbench folder or executable.
#' @return Character vector of the paths to the executables which exist. It is
#'  empty if there are none.
#'
#' @keywords internal
#'
wb_cmd_candidates <- function(wb_path) {
  is_wb_cmd <- function(x) { file.exists(x) & !dir.exists(x) }
  if (grepl("wb_command$|wb_command\\.exe$", wb_path)) {
    return(wb_path[is_wb_cmd(wb_path)])
  }
  bin_dirs <- c(
    "bin_linux64", "bin_rh_linux64", "bin_macosx64", "bin_macosxub",
    "bin_windows64"
  )
  wb_exe <- ifelse(bin_dirs == "bin_windows64", "wb_command.exe", "wb_command")
  possible_paths <- c(
    # Containing folders (bin_*) within the Workbench.
    file.path(wb_path, "wb_command"),
    file.path(wb_path, "wb_command.exe"),
    # The Workbench folder itself.
    file.path(wb_path, bin_dirs, wb_exe),
    # A folder containing the Workbench folder.
    file.path(wb_path, "workbench", bin_dirs, wb_exe),
    # The macOS app, or a folder containing it.
    file.path(wb_path, "wb_view.app/Contents/usr/bin", "wb_command"),
    file.path(wb_path, "Contents/usr/bin", "wb_command"),
    file.path(wb_path, "ConnectomeWorkbench.app/Contents/usr/bin", "wb_command")
  )
  possible_paths <- unique(possible_paths)
  possible_paths[is_wb_cmd(possible_paths)]
}

#' Get the Connectome Workbench command path
#' 
#' Retrieves the path to the Connectome Workbench executable from a file path
#'  that may point to the executable itself, or to the Workbench folder which
#'  contains it (i.e., "path/to/workbench/bin_linux64/wb_command" or 
#'  "path/to/workbench".)
#' 
#' Only \code{wb_path} itself and the folders within it are searched.
#' 
#' @param wb_path Path to the Connectome Workbench folder or 
#'  executable. 
#' @return The path to the Connectome Workbench executable
#'
#' @export
#'
get_wb_cmd_path <- function(wb_path) {

  stopifnot(length(wb_path)==1)

  # Remove double slashes (except at very beginning)
  add_back <- startsWith(wb_path, "//")
  wb_path <- gsub("(/)+", "/", wb_path)
  if (add_back) { wb_path <- paste0("/", wb_path) }
  wb_path <- gsub("/$", "", wb_path) # Remove slash at end (will become double)

  # Expand tilde: can vary between R and system() command
  wb_path <- path.expand(wb_path)

  # If `wb_path` doesn't exist, raise a warning but still use it.
  # (Sometimes the file does exist, even if `file.exists` fails?)
  if (!file.exists(wb_path)) {
    warning(paste0(
      "The `wb_path` option value '",
      wb_path, "' does not seem to reference an existing directory or file. ",
      "Will try to use it anyway. If this message persists, try ",
      "providing the absolute path to the Connectome Workbench executable ",
      "rather than the path to the containing folder, or a relative path.\n"
    ))
    wb_cmd_path <- wb_path
    return(wb_cmd_path)
  }

  # First, check if `wb_path` points to the executable itself.
  if (grepl("wb_command$|wb_command\\.exe$", wb_path)) { 
    wb_cmd_path <- wb_path
  # If not, check if it points to a containing folder.
  } else {
    # Only look within `wb_path`, so that an unrelated Workbench is not used.
    possible_paths <- wb_cmd_candidates(wb_path)
    if (length(possible_paths) == 0) {
      warning(paste0(
        "The `wb_path` option value '",
        wb_path, "' exists, but does not seem to be the Workbench executable, ",
        "nor a folder containing the executable. Will try to use it anyway. ",
        "If this problem persists, try ",
        "providing the absolute path to the Connectome Workbench executable ",
        "rather than the path to the containing folder, or a relative path.\n"
      ))
      wb_cmd_path <- wb_path
    } else if (length(possible_paths) > 1) {
      warning(paste0(
        "Found these possible Workbench executables: '",
        paste0(possible_paths, collapse="', '"), "'. ",
        "Using the first. If another should be used, provide the absolute path ",
        "to the executable rather than the path to the containing folder, or ",
        "a relative path.\n"
      ))
      wb_cmd_path <- possible_paths[1]
    } else {
      cat(paste0("Using this Workbench path: '", possible_paths, "'.\n"))
      wb_cmd_path <- possible_paths
    }
  }

  wb_cmd_path
}

#' Confirm the Connectome Workbench command path
#' 
#' Confirm that the path to the Connectome Workbench executable is valid.
#'  (For example, if the "wb_path" option was relative and the user changed the 
#'  current working directory, the path is no longer valid.)
#' 
#' @param wb_path Path to the Connectome Workbench folder or 
#'  executable. 
#' @return \code{NULL}
#'
#' @keywords internal
#'
confirm_wb_cmd_path <- function(wb_path) {
  if (is.null(wb_path)) { stop(wb_path_request()) } 

  # Complain if `wb_path` doesn't exist.
  #   Use `cat` instead of `warning` because sometimes the warnings are
  #   witheld from printed output of a subfunction in RStudio, and only
  #   visible with a call to `warning()`.
  if (!file.exists(wb_path)) {
    cat(paste0(
      "WARNING: The `wb_path` option value '",
      wb_path, "' does not seem to reference an existing directory or file. ",
      "If `wb_path` is relative and the current working directory has changed, ",
      "the new path needs to be given with `ciftiTools.setOption('wb_path', ...)`. ",
      "Using an absolute path instead of a relative path could avoid this problem.\n\n",
      "Will try to use `wb_path` anyway, but the command will most likely fail.\n"
    ))
  # Complain if `wb_path` doesn't seem to be the command.
  } else if (!grepl("wb_command$|wb_command\\.exe$", wb_path)) {
    cat(paste0(
      "WARNING: The `wb_path` option value '", wb_path, "' appears invalid. Set it ",
      "again with `ciftiTools.setOption('wb_path', ...)`.\n\n",
      "Will try to use `wb_path` anyway, but the command will most likely fail.\n"
    ))
  }
  NULL
}

#' Wrapper for Connectome Workbench Commands
#'
#' Runs a Connectome Workbench command that has already been formatted.
#'
#' @param cmd The full command, beginning after the workbench path.
#' @param intern Return printed output? If \code{FALSE}, return
#'  logical indicating success instead. Default: \code{TRUE}.
#' @param ignore.stdout,ignore.stderr Should the standard output and standard
#'  error of the command be discarded? Should be logical or \code{NULL}.
#'  If \code{NULL} (default), the standard output will be controlled by
#'  \code{ciftiTools.getOption("suppress_msgs")} and the standard error will
#'  not be ignored. If the standard error is not ignored, anything the command
#'  writes to it is shown with \code{\link[base]{message}} when the command
#'  finishes.
#'
#' @return If \code{intern==TRUE}, the printed output of the command (an empty
#'  character vector if the standard output is ignored, which is the case by
#'  default because the \code{"suppress_msgs"} option defaults to \code{TRUE}).
#'  If \code{intern==FALSE}, \code{TRUE}. In both cases the value is returned
#'  invisibly. An error is raised if the command fails, i.e. if its exit status
#'  is not zero.
#'
#' @export
#'
run_wb_cmd <- function(cmd, intern=TRUE, ignore.stdout=NULL, ignore.stderr=NULL){
  wb_cmd <- ciftiTools.getOption("wb_path")
  confirm_wb_cmd_path(wb_cmd)

  if (is.null(ignore.stdout)) {
    ignore.stdout <- ciftiTools.getOption("suppress_msgs")
  } else {
    stopifnot(is.logical(ignore.stdout)); ignore.stdout <- ignore.stdout[1]
  }
  if (is.null(ignore.stderr)) {
    ignore.stderr <- FALSE # ciftiTools.getOption("suppress_msgs")
  } else {
    stopifnot(is.logical(ignore.stderr)); ignore.stderr <- ignore.stderr[1]
  }

  ciftiTools_msg("Using the Connectome Workbench.")

  # Run the command. The standard error is written to a file so that it can be
  #   included in the error message if the command fails.
  stderr_fname <- tempfile("ciftiTools_wb_stderr_")
  on.exit(unlink(stderr_fname), add=TRUE)
  stdout <- if (isTRUE(ignore.stdout)) { FALSE } else if (intern) { TRUE } else { "" }
  out <- suppressWarnings(system2(
    path.expand(wb_cmd), cmd, stdout=stdout, stderr=stderr_fname
  ))
  if (isTRUE(stdout)) {
    status <- attr(out, "status")
    if (is.null(status)) { status <- 0 }
  } else {
    status <- out
    out <- character(0)
  }
  wb_stderr <- if (file.exists(stderr_fname)) {
    readLines(stderr_fname, warn=FALSE)
  } else {
    character(0)
  }
  wb_stderr <- wb_stderr[nzchar(trimws(wb_stderr))]

  # A failed command is an error: the files it was supposed to write will be
  #   missing, or left over from a previous command.
  if (!isTRUE(status == 0)) {
    stop(
      "The Connectome Workbench command failed with exit status ", status,
      ". The command was:\n", paste(sys_path(wb_cmd), cmd),
      if (length(wb_stderr) > 0) {
        paste0(
          "\nThe Workbench output was:\n",
          paste(utils::tail(wb_stderr, 30), collapse="\n")
        )
      } else {
        ""
      }
    )
  }

  if (!isTRUE(ignore.stderr) && length(wb_stderr) > 0) {
    message(paste(wb_stderr, collapse="\n"))
  }

  if (!intern) { out <- TRUE }
  invisible(out)
}