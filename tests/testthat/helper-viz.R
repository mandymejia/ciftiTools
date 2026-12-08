# Can `view_xifti_surface` write PNG files on this machine? With the rgl web
# backend (e.g. on macOS 26+) that requires webshot2 and Chrome.
can_write_surf_png <- function() {
  !inherits(
    try(suppressWarnings(ciftiTools:::check_render_backend("x.png")), silent=TRUE),
    "try-error"
  )
}

skip_if_no_surf_png <- function() {
  if (!can_write_surf_png()) {
    testthat::skip("Cannot write surface PNG files (the rgl web backend needs webshot2 and Chrome).")
  }
}
