# Several view functions draw on the default graphics device when they are used
# as in an interactive session: `view_xifti_surface` prints the color legend,
# `view_xifti_volume` draws the slices and the color bar, and `view_comp` draws
# the composite. In a non-interactive session the default device is a PDF file,
# so the tests left a "Rplots.pdf" in "tests/testthat".
#
# So when the tests are not run interactively, make the default device a PDF
# device which doesn't write a file. (Opening `pdf(NULL)` within a test is not
# enough, because `view_xifti_surface` closes all the open graphics devices
# when it starts.) The option is not restored: a non-interactive session which
# runs the tests ends with them.
if (!interactive()) {
  options(device = function(...) grDevices::pdf(NULL))
}
