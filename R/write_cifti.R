#' Write a CIFTI file from a \code{"xifti"} object
#'
#' Write out a \code{"xifti"} object as a CIFTI file and (optionally) GIFTI
#'  surface files.
#' 
#' See \code{\link{write_xifti2}} to write a \code{"xifti"} object out as
#'  separate GIFTI and/or NIFTI files instead.
#'
#' @inheritParams xifti_Param
#' @inheritParams cifti_fname_Param
#' @param surfL_fname,surfR_fname If the \[left/right\] surface is present, it
#'  will be written to a GIFTI file at this file path. If \code{NULL}
#'  (default), do not write out the surface.
#' @inheritParams verbose_Param_TRUE
#'
#' @return Named character vector of the written files
#'
#' @family common
#' @family writing
#' @export
#'
#' @section Connectome Workbench:
#' This function interfaces with the \code{"-cifti-create-dense-timeseries"},
#'  \code{"-cifti-create-dense-scalar"}, or \code{"-cifti-create-label"} Workbench
#'  command, depending on the input.
#'
#' @section Label keys:
#' The Connectome Workbench reserves the Key 0 of a label table for the
#'  unlabeled label, named "???". If a different label has the Key 0 in the
#'  label table of a dlabel \code{"xifti"}, the Workbench moves every label to
#'  a new Key when it creates the CIFTI file (and changes the data values to
#'  match), so \code{write_cifti} changes the Keys and data values back
#'  afterward with the \code{"-cifti-label-modify-keys"} Workbench command. The
#'  file which is written has the same data values and the same label table
#'  (Keys, names and colors) as the \code{"xifti"}, with no "???" label unless
#'  the \code{"xifti"} has one. (Before version 22.0 the file had "???" at Key 0
#'  and usually every other Key and every data value was one greater than in
#'  the \code{"xifti"}.)
#'
#'  Colors are saved with six decimal places. If the label table has "???" at
#'  Key 0, or has no label with Key 0, the Workbench does not move any label.
#'  In the latter case it adds "???" at Key 0 to the label table.
#'
write_cifti <- function(
  xifti, cifti_fname, surfL_fname=NULL, surfR_fname=NULL, verbose=TRUE) {
  
  xifti <- fix_xifti(xifti)
  stopifnot(is.xifti(xifti))

  # Infer extension from name, and add it to `xifti`.
  extn_cifti <- get_cifti_extn(cifti_fname)
  if (extn_cifti == "dlabel.nii" && !isTRUE(xifti$meta$cifti$intent == 3007)) {
    stop(
      "The `xifti` does not have label data, so it cannot be written to a ",
      "\"dlabel.nii\" file. Convert it first with ",
      "`convert_xifti(xifti, \"dlabel\")`, or use a different file extension."
    )
  }
  if (extn_cifti %in% c("dtseries.nii", "dlabel.nii", "dscalar.nii")) {
    intent_cifti <- supported_intents()$value[
      match(extn_cifti, supported_intents()$extension)
    ]

    if (!is.null(xifti$meta$cifti$intent)) {
      if (intent_cifti != xifti$meta$cifti$intent) {
        ciftiTools_warn(paste0(
          "The `xifti` intent is ", xifti$meta$cifti$intent, ", but writing a ",
          gsub(".nii", "", extn_cifti), " (", intent_cifti,
          ") instead to match the output file name.\n"
        ))
      }
    } else {
      xifti$meta$cifti$intent <- intent_cifti
    }

  } else if (!is.null(xifti$meta$cifti$intent)) {
    # Add correct file extension.
    extn_cifti <- supported_intents()$extension[
      match(xifti$meta$cifti$intent, supported_intents()$value)
    ]
    cifti_fname <- paste0(cifti_fname, ".", extn_cifti)
  }

  # Problem with label xifti that has NA/NaN data
  if (extn_cifti=="dlabel.nii") {
    if (any(is.na(as.matrix(xifti)))) {
      warning(
        "Cannot write out label data with NA/NaN values. ",
        "Creating a new label for NA/NaN values using ",
        "`ciftiTools:::replace_NA_with_label`."
      )
      xifti <- replace_NA_with_label(xifti)
    }
  }

  # Label xifti's with multiple columns having different label tables need to be
  #   written one column at a time, because GIFTI/NIFTI files only permit one
  #   label table at a time, even for multi-column data.
  if (extn_cifti=="dlabel.nii" && length(unique(xifti$meta$cifti$labels)) > 1) {
    ccol_fnames <- tempfile(paste0("col",seq(ncol(xifti))), fileext=".dlabel.nii")
    on.exit(unlink(ccol_fnames), add=TRUE)
    for (cc in seq(ncol(xifti))) {
      write_cifti(select_xifti(xifti, cc), ccol_fnames[cc], verbose=FALSE)
    }
    cmd <- paste(
      "-cifti-merge", sys_path(cifti_fname),
      paste("-cifti", sys_path(ccol_fnames), collapse=" ")
    )
    run_wb_cmd(cmd, ignore.stderr=TRUE)

  } else {
    # Write the components to a temporary directory for this call only, so
    #   that concurrent calls cannot interfere. Delete it afterward.
    tdir <- tempfile("ciftiTools_")
    dir.create(tdir)
    on.exit(unlink(tdir, recursive=TRUE), add=TRUE)
    sep_fnames <- write_xifti2(xifti=xifti, write_dir=tdir, verbose=verbose)
    if (verbose) { message("Creating CIFTI file from separated components.") }
    wcfs_kwargs <- list(
      cifti_fname=cifti_fname,
      timestep = xifti$meta$cifti$time_step,
      timestart = xifti$meta$cifti$time_start,
      timeunit = xifti$meta$cifti$time_unit,
      names = xifti$meta$cifti$names
    )
    if ("cortexL" %in% names(sep_fnames)) {
      wcfs_kwargs$cortexL_fname <- sep_fnames["cortexL"]
      if ("ROIcortexL" %in% names(sep_fnames)) {
        wcfs_kwargs$ROIcortexL_fname <- sep_fnames["ROIcortexL"]
      }
    }
    if ("cortexR" %in% names(sep_fnames)) {
      wcfs_kwargs$cortexR_fname <- sep_fnames["cortexR"]
      if ("ROIcortexR" %in% names(sep_fnames)) {
        wcfs_kwargs$ROIcortexR_fname <- sep_fnames["ROIcortexR"]
      }
    }
    if ("subcortVol" %in% names(sep_fnames)) {
      wcfs_kwargs$subcortVol_fname <- sep_fnames["subcortVol"]
      if ("subcortLabs" %in% names(sep_fnames)) {
        wcfs_kwargs$subcortLabs_fname <- sep_fnames["subcortLabs"]
      }
    }
    # If a label other than "???" has the key 0, the "???" label which the
    #   Workbench adds is not used by the data: keep it out of the label table.
    if (extn_cifti=="dlabel.nii" && length(xifti$meta$cifti$labels) > 0) {
      label_table <- xifti$meta$cifti$labels[[1]]
      wcfs_kwargs$unlabeled_key <- if ("???" %in% rownames(label_table)) {
        label_table$Key[rownames(label_table) == "???"][1]
      } else {
        NA
      }
    }
    do.call(write_cifti_from_separate, wcfs_kwargs)
  }

  # Surfaces
  do_left_surf <- !is.null(surfL_fname) && !is.null(xifti$surf$cortex_left)
  do_right_surf <- !is.null(surfR_fname) && !is.null(xifti$surf$cortex_right)
  if (do_left_surf || do_right_surf) {
    if (verbose) { message("Writing surface geometry GIFTI(s).") }

    if (do_left_surf) {
      write_surf_gifti(xifti$surf$cortex_left, surfL_fname, "left")
    }
    if (do_right_surf) {
      write_surf_gifti(xifti$surf$cortex_right, surfR_fname, "right")
    }
  }

  out <- unlist(list(
    cifti=cifti_fname,
    surfL=surfL_fname, surfR=surfR_fname
  ))
}

#' @rdname write_cifti
#' @export
writeCIfTI <- function(
  xifti, cifti_fname,
  surfL_fname=NULL, surfR_fname=NULL,
  verbose=TRUE) {
  write_cifti(
    xifti=xifti, cifti_fname=cifti_fname,
    surfL_fname=surfL_fname, surfR_fname=surfR_fname,
    verbose=verbose
  )
}

#' @rdname write_cifti
#' @export
writecii <- function(
  xifti, cifti_fname,
  surfL_fname=NULL, surfR_fname=NULL,
  verbose=TRUE) {
  write_cifti(
    xifti=xifti, cifti_fname=cifti_fname,
    surfL_fname=surfL_fname, surfR_fname=surfR_fname,
    verbose=verbose
  )
}

#' @rdname write_cifti
#' @export
write_xifti <- function(
  xifti, cifti_fname,
  surfL_fname=NULL, surfR_fname=NULL,
  verbose=TRUE) {
  write_cifti(
    xifti=xifti, cifti_fname=cifti_fname,
    surfL_fname=surfL_fname, surfR_fname=surfR_fname,
    verbose=verbose
  )
}
