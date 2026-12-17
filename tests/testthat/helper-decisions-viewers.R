# Helpers for "test-decisions-viewers*.R": regression tests for decisions about
# the viewers and the graphics devices.

# A small subcortical `xifti` on the grid of the MNI structural image, with
# continuous data or (`qual`) with labels.
dv_sub_xifti <- function(qual = FALSE, ncol = 1) {
  d <- dim(RNifti::readNifti(
    system.file("extdata/MNI152_T1_2mm_crop.nii.gz", package = "ciftiTools")
  ))
  labs <- array(0, d)
  labs[10:20, 20:30, 20:28] <- 5
  labs[30:36, 20:26, 22:26] <- 6
  mask <- labs > 0
  n <- sum(mask)
  dat <- if (qual) {
    matrix(c(2, 3)[labs[mask] - 4], n, ncol)
  } else {
    matrix(seq(-1, 1, length.out = n * ncol), n, ncol)
  }
  xii <- as.xifti(subcortVol = dat, subcortLabs = labs[mask], subcortMask = mask)
  if (qual) { xii <- convert_xifti(xii, "dlabel") }
  xii
}

# A cortical `xifti` with labels or (`qual = FALSE`) with continuous data.
dv_surf_xifti <- function(qual = FALSE, ncol = 1) {
  xii <- load_parc()
  if (qual) { return(xii) }
  xii <- convert_xifti(xii, "dscalar")
  n <- nrow(as.matrix(xii))
  newdata_xifti(xii, matrix(seq(-1, 1, length.out = n * ncol), n, ncol))
}

# Make `view_xifti_surface` write PNG files without rgl or Chrome.
# (The mocked functions are restored when the test exits: any `on.exit` in the
# test after this needs `add = TRUE`, or it replaces that and the mocks stay.)
dv_mock_surf_png <- function(env = parent.frame()) {
  local_mocked_bindings(
    check_render_backend = function(fname = FALSE) { invisible(NULL) },
    web_render_active = function() { TRUE },
    web_snapshot = function(fname) { png::writePNG(array(1, c(40, 60, 3)), fname) },
    .env = env
  )
}

# The functions which the tests below mock, to check that they are restored.
dv_mocked <- c(
  "check_render_backend", "web_render_active", "web_snapshot", "view_comp"
)
dv_not_mocked <- mget(dv_mocked, envir = asNamespace("ciftiTools"))

# Evaluate `code` as a user who has two graphics devices open, the second one
# being the active one (closing a third device makes the first one active,
# unless the active device is restored). Return what happened to the user's devices:
#   `drawn`: the number of pages started on a user's device, or on a default
#     device which was opened.
#   `drawn_other`: the number of those pages which were not started on the
#     device which was active.
#   `same_devs`: are the same devices open, and is the same one active?
# The user's devices, and the default device, are "postscript" devices, to
# tell them apart from the "png" and "pdf" devices of the view functions.
dv_user_devs <- function(code) {
  grDevices::graphics.off()
  ps_dev <- function(...) { grDevices::postscript(file = tempfile(fileext = ".ps")) }
  drawn <- drawn_other <- 0
  active <- NULL
  old_opt <- options(device = function(...) { drawn <<- drawn + 1; ps_dev() })
  hook <- function(...) {
    # (A default device which gets opened was counted already.)
    if (names(grDevices::dev.cur()) == "postscript") {
      drawn <<- drawn + 1
      if (!identical(grDevices::dev.cur(), active)) { drawn_other <<- drawn_other + 1 }
    }
  }
  old_hooks <- list(
    before.plot.new = getHook("before.plot.new"),
    before.grid.newpage = getHook("before.grid.newpage")
  )
  for (hh in names(old_hooks)) { setHook(hh, hook, "append") }
  on.exit({
    for (hh in names(old_hooks)) { setHook(hh, old_hooks[[hh]], "replace") }
    options(old_opt)
    grDevices::graphics.off()
  })
  ps_dev(); ps_dev()
  devs <- grDevices::dev.list()
  active <- devs[2]
  grDevices::dev.set(active)
  suppressWarnings(suppressMessages(force(code)))
  list(
    drawn = drawn, drawn_other = drawn_other,
    same_devs = identical(grDevices::dev.list(), devs) &&
      identical(grDevices::dev.cur(), active)
  )
}
