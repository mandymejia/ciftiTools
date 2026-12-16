#' Request \code{"wb_path"}
#' 
#' Print a message requesting that the \code{ciftiTools} option \code{"wb_path"}
#'  be set.
#' 
#' @keywords internal
#' @return The message (length 1 character vector)
wb_path_request <- function() {
  # Mention an environment variable which is set, but was not usable.
  bad_env <- NULL
  for (env_name in c("CIFTITOOLS_WB_PATH", "CARET7DIR")) {
    env_val <- Sys.getenv(env_name)
    if (nzchar(env_val)) {
      bad_env <- c(bad_env, paste0(
        "  (`", env_name, "` is '", env_val, "', but `wb_command` is not there.)"
      ))
    }
  }
  paste(c(
    "\nciftiTools requires the Connectome Workbench, but did not find it.",
    bad_env,
    "  Give the path to the Workbench folder, or to `wb_command(.exe)`,",
    "  in one of these ways:                                          ",
    "    * > ciftiTools.setOption('wb_path', 'path/to/workbench')     ",
    "    * Set the environment variable `CIFTITOOLS_WB_PATH`, e.g.    ",
    "      with this line in the '~/.Renviron' file:                  ",
    "          CIFTITOOLS_WB_PATH=path/to/workbench                   ",
    "    * Add the folder which contains `wb_command` to the `PATH`.  ",
    "  The default install locations are searched too: see           ",
    "  `help(ciftiTools.setOption)`.                                  ",
    "                                                                 ",
    "  If you do not have the Connectome Workbench, install it here:  ",
    "      humanconnectome.org/software/get-connectome-workbench      "
    ), collapse='\n'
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

#' Default install locations of the Connectome Workbench
#'
#' The default (or common) locations of the Connectome Workbench for this
#'  operating system. Used by \code{\link{find_wb_cmd}}.
#'
#' @return Character vector of paths to folders or executables, which do not
#'  necessarily exist.
#'
#' @keywords internal
#'
wb_default_paths <- function() {
  sysname <- unname(Sys.info()["sysname"])
  if (identical(sysname, "Darwin")) {
    c(
      "/Applications/ConnectomeWorkbench.app",
      "~/Applications/ConnectomeWorkbench.app",
      "/Applications/wb_view.app",
      "~/Applications/wb_view.app",
      "/Applications/workbench",
      "~/Applications/workbench",
      "~/workbench",
      "/opt/homebrew/bin/wb_command",
      "/usr/local/bin/wb_command",
      "/usr/local/workbench",
      "/opt/workbench"
    )
  } else if (identical(.Platform$OS.type, "windows")) {
    win_dirs <- Sys.getenv(
      c("ProgramFiles", "ProgramW6432", "ProgramFiles(x86)", "USERPROFILE"),
      unset=NA
    )
    win_dirs <- gsub("\\\\", "/", win_dirs[!is.na(win_dirs) & nzchar(win_dirs)])
    unique(c("C:/workbench", file.path(win_dirs, "workbench"), "~/workbench"))
  } else {
    c(
      "/usr/bin/wb_command",
      "/usr/local/bin/wb_command",
      "/opt/workbench",
      "/usr/local/workbench",
      "~/workbench",
      "~/Applications/workbench"
    )
  }
}

# Where the Workbench which was found automatically is remembered for the
#   session, and whether the user has been told about it.
.wb_found <- new.env(parent=emptyenv())

#' Find the Connectome Workbench
#'
#' Look for the Connectome Workbench executable. This is used when the
#'  \code{"wb_path"} option is not set: see the "Connectome Workbench path"
#'  section of \code{\link{ciftiTools.setOption}}.
#'
#' In order, these are tried:
#'  \enumerate{
#'    \item{\code{"env"}: the environment variable \code{CIFTITOOLS_WB_PATH}
#'      (the executable, or the Workbench folder, as for the option), and then
#'      \code{CARET7DIR} (the folder which contains the executable, as for the
#'      HCP Pipelines).}
#'    \item{\code{"PATH"}: the \code{wb_command} on the \code{PATH}.}
#'    \item{\code{"default"}: the default install locations for the operating
#'      system.}
#'  }
#'
#' Never raises an error or a warning, and does not print anything. A
#'  Workbench which was found is remembered for the session, as long as the
#'  environment variables do not change and the executable still exists.
#'
#' @param methods Which of \code{"env"}, \code{"PATH"} and \code{"default"} to
#'  try. Default: all.
#' @return \code{NULL} if the Workbench was not found. Otherwise, a list with
#'  entries \code{"path"} (the path to the executable) and \code{"how"} (a
#'  description of how it was found).
#'
#' @keywords internal
#'
find_wb_cmd <- function(methods=c("env", "PATH", "default")) {
  env_names <- c("CIFTITOOLS_WB_PATH", "CARET7DIR")
  search1 <- function() {
    # The first existing executable for each of `wb_paths`.
    first_wb_cmd <- function(wb_paths) {
      for (wb_path in wb_paths) {
        if (is.na(wb_path) || !nzchar(wb_path)) { next }
        wb_path <- path.expand(gsub("/$", "", gsub("\\\\", "/", wb_path)))
        wb_cmd <- wb_cmd_candidates(wb_path)
        if (length(wb_cmd) > 0) { return(wb_cmd[1]) }
      }
      NULL
    }

    if ("env" %in% methods) {
      for (env_name in env_names) {
        wb_cmd <- first_wb_cmd(Sys.getenv(env_name))
        if (!is.null(wb_cmd)) {
          return(list(
            path=wb_cmd,
            how=paste0("the environment variable `", env_name, "`")
          ))
        }
      }
    }
    if ("PATH" %in% methods) {
      wb_cmd <- unname(Sys.which("wb_command"))
      # On Windows, `Sys.which` gives the short (8.3) path, which does not end
      #   in "wb_command.exe": get the long path.
      if (identical(.Platform$OS.type, "windows") && !is.na(wb_cmd) && nzchar(wb_cmd)) {
        wb_cmd <- normalizePath(wb_cmd, winslash="/", mustWork=FALSE)
      }
      wb_cmd <- first_wb_cmd(wb_cmd)
      if (!is.null(wb_cmd)) { return(list(path=wb_cmd, how="the `PATH`")) }
    }
    if ("default" %in% methods) {
      wb_cmd <- first_wb_cmd(wb_default_paths())
      if (!is.null(wb_cmd)) {
        return(list(path=wb_cmd, how="a default install location"))
      }
    }
    NULL
  }

  suppressWarnings(tryCatch({
    # Search again if what the search depends on has changed.
    key <- paste(
      c(Sys.getenv(c(env_names, "PATH")), sort(methods)), collapse="\n"
    )
    found <- .wb_found$found
    if (!identical(.wb_found$key, key) || is.null(found) || !file.exists(found$path)) {
      found <- search1()
      .wb_found$key <- key
      .wb_found$found <- found
    }
    found
  }, error=function(e) { NULL }))
}

#' Message about the Connectome Workbench which was found
#'
#' @param found The result of \code{\link{find_wb_cmd}}.
#' @return The message (length 1 character vector)
#' @keywords internal
#'
wb_found_msg <- function(found) {
  # Mention an environment variable which was tried first, but was not usable.
  env_names <- c("CIFTITOOLS_WB_PATH", "CARET7DIR")
  env_names <- env_names[seq_len(match(TRUE, vapply(
    env_names, grepl, FALSE, found$how, fixed=TRUE
  ), nomatch=3) - 1)]
  env_names <- env_names[nzchar(Sys.getenv(env_names))]
  paste0(
    "ciftiTools found the Connectome Workbench using ", found$how, ": '",
    found$path, "'. ",
    if (length(env_names) > 0) {
      paste0(
        "(The environment variable `", paste(env_names, collapse="` and `"),
        "` is set, but `wb_command` was not found there.) "
      )
    },
    "To use a different one, see `help(ciftiTools.setOption)`."
  )
}

#' Get the Connectome Workbench command path
#' 
#' Retrieves the path to the Connectome Workbench executable from a file path
#'  that may point to the executable itself, or to the Workbench folder which
#'  contains it (i.e., "path/to/workbench/bin_linux64/wb_command" or 
#'  "path/to/workbench".)
#' 
#' Only \code{wb_path} itself and the folders within it are searched. (To search
#'  the default install locations, do not set the \code{"wb_path"} option: see
#'  \code{\link{ciftiTools.setOption}}.)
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

  # If the Workbench was found automatically, say so the first time.
  if (is.null(getOption("ciftiTools_wb_path"))) {
    if (!identical(.wb_found$told, wb_cmd) && !ciftiTools.getOption("suppress_msgs")) {
      message(wb_found_msg(find_wb_cmd()))
      .wb_found$told <- wb_cmd
    }
  }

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