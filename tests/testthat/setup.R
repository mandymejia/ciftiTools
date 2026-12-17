# Several view functions draw on the default graphics device when they are used
# as in an interactive session: `view_xifti_surface` prints the color legend,
# `view_xifti_volume` draws the slices and the color bar, and `view_comp` draws
# the composite. In a non-interactive session the default device is a PDF file,
# so the tests left a "Rplots.pdf" in "tests/testthat".
#
# So when the tests are not run interactively, make the default device a PDF
# device which doesn't write a file, so that the tests do not have to open
# a device themselves. The option is not restored: a non-interactive session
# which runs the tests ends with them.
if (!interactive()) {
  options(device = function(...) grDevices::pdf(NULL))
}

# On the web render backend, each surface PNG waits for Chrome to draw the
# scene before the screenshot: 3 seconds by default. A much shorter wait gives
# the same image for the small test meshes, and saves minutes over the tests.
options(ciftiTools_snapshot_delay = 0.2)
