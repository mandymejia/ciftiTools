#' Read the label names and keys of a label GIFTI or NIFTI
#'
#' Read the label names and keys of a label GIFTI or a label NIFTI volume, with
#'  the \code{-label-export-table} or \code{-volume-label-export-table}
#'  Workbench command. The unlabeled label ("???") is not exported by the
#'  Workbench, so it is not included.
#'
#' @param fname The label GIFTI or NIFTI file.
#' @param type \code{"gifti"} or \code{"nifti"}.
#'
#' @return A \code{data.frame} with columns \code{"name"} and \code{"key"}, or
#'  \code{NULL} if the label table could not be read.
#'
#' @keywords internal
read_wb_label_keys <- function(fname, type=c("gifti", "nifti")) {
  type <- match.arg(type, c("gifti", "nifti"))
  table_fname <- tempfile(fileext=".txt")
  on.exit(unlink(table_fname), add=TRUE)
  cmd <- switch(type,
    gifti = paste("-label-export-table", sys_path(fname), sys_path(table_fname)),
    nifti = paste("-volume-label-export-table", sys_path(fname), "1", sys_path(table_fname))
  )
  out <- try(run_wb_cmd(cmd, ignore.stderr=TRUE), silent=TRUE)
  if (inherits(out, "try-error") || !file.exists(table_fname)) { return(NULL) }
  x <- readLines(table_fname, warn=FALSE)
  # Two lines per label: the name, and then the key and the color.
  if (length(x) < 2 || length(x) %% 2 != 0) { return(NULL) }
  key <- suppressWarnings(as.numeric(vapply(
    strsplit(trimws(x[seq(2, length(x), 2)]), "\\s+"), '[', "", 1
  )))
  if (anyNA(key)) { return(NULL) }
  data.frame(name=x[seq(1, length(x), 2)], key=key, stringsAsFactors=FALSE)
}

#' Change the label keys of a dlabel CIFTI or label GIFTI
#'
#' Change the label keys of a dlabel CIFTI or label GIFTI, and the data values
#'  along with them, using the \code{-cifti-label-modify-keys} or
#'  \code{-label-modify-keys} Workbench command. A label which is not being
#'  changed, but whose key is taken by a label which is, is moved by the
#'  Workbench to an unused key.
#'
#' @param fname,out_fname The file to change, and where to write the result.
#' @param key_old,key_new The keys to change, and their new values.
#' @param type \code{"cifti"} or \code{"gifti"}.
#'
#' @return \code{out_fname}, invisibly
#'
#' @keywords internal
modify_wb_label_keys <- function(
  fname, out_fname, key_old, key_new, type=c("cifti", "gifti")) {

  type <- match.arg(type, c("cifti", "gifti"))
  stopifnot(length(key_old) == length(key_new))
  remap_fname <- tempfile(fileext=".txt")
  on.exit(unlink(remap_fname), add=TRUE)
  writeLines(paste(
    format(key_old, scientific=FALSE, trim=TRUE),
    format(key_new, scientific=FALSE, trim=TRUE)
  ), remap_fname)
  run_wb_cmd(paste(
    switch(type, cifti="-cifti-label-modify-keys", gifti="-label-modify-keys"),
    sys_path(fname), sys_path(remap_fname), sys_path(out_fname)
  ), ignore.stderr=TRUE)
  invisible(out_fname)
}

#' Undo the label key shift in a new dlabel CIFTI
#'
#' The Workbench reserves the key 0 for the unlabeled label, "???", when it
#'  creates a dlabel CIFTI from label GIFTI and NIFTI files. So if another
#'  label has the key 0 in these files, the keys of the labels and the data
#'  values in the new CIFTI are different from those in the files (usually,
#'  they are all one greater). This function changes the keys and data values
#'  in the CIFTI back to what they are in the files.
#'
#' Nothing is done if no label other than "???" has the key 0 in the component
#'  files, or if the label tables of the component files or of the CIFTI
#'  columns disagree with one another.
#'
#' The Workbench requires an unlabeled label, so by default "???" is moved to
#'  an unused key which the Workbench chooses. Use \code{unlabeled_key} to
#'  choose its key, or to remove it from the label table where possible.
#'
#' @param cifti_fname The dlabel CIFTI file which was created. It is changed
#'  in place.
#' @param gifti_fnames,nifti_fnames The label GIFTI files and label NIFTI
#'  volume which the CIFTI was created from.
#' @param unlabeled_key The key for the "???" label. If \code{NULL} (default),
#'  the Workbench chooses an unused key. If \code{NA}, remove the "???" label
#'  where possible: only use this if no data location has this label.
#'
#' @return \code{TRUE} if the keys were changed, and \code{FALSE} otherwise,
#'  invisibly.
#'
#' @keywords internal
restore_cifti_label_keys <- function(
  cifti_fname, gifti_fnames=NULL, nifti_fnames=NULL, unlabeled_key=NULL) {

  # Get the label names and keys of the component files.
  src <- c(
    lapply(gifti_fnames, read_wb_label_keys, type="gifti"),
    lapply(nifti_fnames, read_wb_label_keys, type="nifti")
  )
  if (length(src) < 1 || any(vapply(src, is.null, FALSE))) { return(invisible(FALSE)) }
  src <- unique(do.call(rbind, src))
  # No label other than "???" has the key 0: the keys were not changed.
  if (!any(src$key == 0 & src$name != "???")) { return(invisible(FALSE)) }
  # The component files disagree.
  if (any(duplicated(src$name)) || any(duplicated(src$key))) { return(invisible(FALSE)) }

  # Get the label names and keys of the CIFTI: same for each column.
  get_cii_keys <- function(fname) {
    x <- try(info_cifti(fname)$cifti$labels, silent=TRUE)
    if (inherits(x, "try-error") || length(x) < 1) { return(NULL) }
    x <- unique(lapply(x, function(y){ data.frame(
      name=rownames(y), key=y$Key, stringsAsFactors=FALSE
    ) }))
    if (length(x) != 1) { return(NULL) }
    x[[1]]
  }
  # Do the labels of the component files have their original keys?
  keys_restored <- function(x) {
    if (is.null(x)) { return(FALSE) }
    idx <- match(src$name, x$name)
    !anyNA(idx) && all(x$key[idx] == src$key) && all(x$name %in% c(src$name, "???"))
  }

  cii <- get_cii_keys(cifti_fname)
  if (is.null(cii) || !all(src$name %in% cii$name)) { return(invisible(FALSE)) }
  if (keys_restored(cii)) { return(invisible(FALSE)) }
  key_old <- cii$key[match(src$name, cii$name)]
  key_new <- src$key
  changed <- key_old != key_new
  key_old <- key_old[changed]; key_new <- key_new[changed]

  # Change the keys in a copy, and replace the CIFTI if it worked.
  tmp_fname <- tempfile(fileext=".dlabel.nii")
  on.exit(unlink(tmp_fname), add=TRUE)
  done <- FALSE
  # First try to move "???" to its key too. To drop it, move it to a key which
  #   is not in use: since a label is being moved to the key it has now, the
  #   Workbench then removes it, or leaves it at the unused key.
  unlabeled <- which(cii$name == "???" & !(cii$name %in% src$name))
  if (!is.null(unlabeled_key) && length(unlabeled) == 1) {
    if (is.na(unlabeled_key)) { unlabeled_key <- min(c(cii$key, src$key, 0)) - 1 }
    if (!(unlabeled_key %in% src$key)) {
      out <- try(modify_wb_label_keys(
        cifti_fname, tmp_fname,
        c(cii$key[unlabeled], key_old), c(unlabeled_key, key_new), "cifti"
      ), silent=TRUE)
      done <- !inherits(out, "try-error") && keys_restored(get_cii_keys(tmp_fname))
    }
  }
  if (!done) {
    out <- try(modify_wb_label_keys(
      cifti_fname, tmp_fname, key_old, key_new, "cifti"
    ), silent=TRUE)
    done <- !inherits(out, "try-error") && keys_restored(get_cii_keys(tmp_fname))
  }
  if (!done) {
    warning(
      "The label with key 0 is not \"???\", so the Connectome Workbench ",
      "changed the label keys and the data values when it created the ",
      "dlabel CIFTI, and they could not be changed back."
    )
    return(invisible(FALSE))
  }
  if (!file.copy(tmp_fname, cifti_fname, overwrite=TRUE)) {
    stop("Could not overwrite ", cifti_fname, ".")
  }
  invisible(TRUE)
}

#' Label keys to restore after separating a dlabel CIFTI
#'
#' Get the label names and keys of a dlabel CIFTI, if the Workbench will change
#'  them in the label GIFTI files it is separated into, and if they can be
#'  changed back: a label other than "???" has the key 0, and the label tables
#'  of the CIFTI columns do not give different keys to the same label, or
#'  different labels to the same key.
#'
#' @param labels The list of label tables of the CIFTI, i.e.
#'  \code{info_cifti(cifti_fname)$cifti$labels}.
#'
#' @return A \code{data.frame} with columns \code{"name"} and \code{"key"}, or
#'  \code{NULL} if the keys will not be changed or cannot be changed back.
#'
#' @keywords internal
label_keys_to_restore <- function(labels) {
  if (length(labels) < 1) { return(NULL) }
  src <- unique(do.call(rbind, lapply(labels, function(y){ data.frame(
    name=rownames(y), key=y$Key, stringsAsFactors=FALSE
  ) })))
  if (!any(src$key == 0 & src$name != "???")) { return(NULL) }
  if (any(duplicated(src$name)) || any(duplicated(src$key))) { return(NULL) }
  src
}

#' Undo the label key shift in a label GIFTI separated from a dlabel CIFTI
#'
#' The Workbench reserves the key 0 for the unlabeled label, "???", when it
#'  separates a dlabel CIFTI into label GIFTI files. So if another label has the
#'  key 0 in the CIFTI, the keys of the labels and the data values in the GIFTI
#'  are different from those in the CIFTI (usually, they are all one greater).
#'  This function changes the keys and data values in the GIFTI back to what
#'  they are in the CIFTI. The "???" label is moved to an unused key.
#'
#' Nothing is done if no label other than "???" has the key 0 in the CIFTI, or
#'  if the label tables of the CIFTI columns give different keys to the same
#'  label, or different labels to the same key.
#'
#' @param gifti_fname The label GIFTI file. It is changed in place.
#' @param labels The list of label tables of the CIFTI, i.e.
#'  \code{info_cifti(cifti_fname)$cifti$labels}.
#'
#' @return \code{TRUE} if the keys were changed, and \code{FALSE} otherwise,
#'  invisibly.
#'
#' @keywords internal
restore_gifti_label_keys <- function(gifti_fname, labels) {
  src <- label_keys_to_restore(labels)
  if (is.null(src)) { return(invisible(FALSE)) }

  gii <- read_wb_label_keys(gifti_fname, "gifti")
  if (is.null(gii)) { return(invisible(FALSE)) }
  # "???" is not in `gii`: it has the key 0 in the GIFTI. If it is in the
  #   CIFTI, move it to the key it has there. Otherwise it is moved to an unused
  #   key by the Workbench.
  unlabeled_key <- src$key[src$name == "???"]
  src <- src[src$name != "???",]
  idx <- match(gii$name, src$name)
  if (anyNA(idx)) { return(invisible(FALSE)) }
  changed <- gii$key != src$key[idx]
  if (!any(changed)) { return(invisible(FALSE)) }
  key_old <- gii$key[changed]; key_new <- src$key[idx][changed]
  if (length(unlabeled_key) == 1 && !(0 %in% gii$key)) {
    key_old <- c(0, key_old); key_new <- c(unlabeled_key, key_new)
  }

  tmp_fname <- tempfile(fileext=".label.gii")
  on.exit(unlink(tmp_fname), add=TRUE)
  out <- try(
    modify_wb_label_keys(gifti_fname, tmp_fname, key_old, key_new, "gifti"),
    silent=TRUE
  )
  gii <- if (inherits(out, "try-error")) { NULL } else { read_wb_label_keys(tmp_fname, "gifti") }
  idx <- if (is.null(gii)) { NA } else { match(gii$name, src$name) }
  if (anyNA(idx) || !all(gii$key == src$key[idx])) {
    warning(
      "The label with key 0 is not \"???\", so the Connectome Workbench ",
      "changed the label keys and the data values when it separated the ",
      "dlabel CIFTI, and they could not be changed back in ", gifti_fname, "."
    )
    return(invisible(FALSE))
  }
  if (!file.copy(tmp_fname, gifti_fname, overwrite=TRUE)) {
    stop("Could not overwrite ", gifti_fname, ".")
  }
  invisible(TRUE)
}
