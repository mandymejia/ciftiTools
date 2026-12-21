## Resubmission (2)

The second pre-test still had two Windows test failures in
`test-audit-viz2.R`, again from the test, not the package. Its check of
colored pixels in plots of all-`NA` data ignored features up to 2 pixels
wide, but the ClearType fringes of text can be wider. Only pixels at the
center of a 9 x 9 block of colored pixels are now counted. Text is too thin
to count, and the plotted data are blocks tens of pixels wide.

## Resubmission (1)

This resubmission fixes the issues found by the incoming pre-tests:

* Windows: three test failures in `test-audit-viz2.R`, caused by the tests
  rather than the package. One compared a path from `dirname()` with
  `tempdir()`, which differ only in the path separator on Windows; the paths
  are now normalized before comparing. Two counted colored pixels in plots of
  all-`NA` data, and counted the colored fringes of text drawn with ClearType
  anti-aliasing by the Windows `png` device; thin features are now ignored.
* Debian: the NOTE on (possibly) invalid URLs lists the CRAN links in
  README.md, with the error "Could not resolve host" for CRAN.R-project.org.
  We believe this was a temporary DNS failure on the check machine: the links
  are valid.

## Submission summary

This is an update of ciftiTools from 0.21.1 to 0.22.0.

It fixes the check ERROR currently reported for 0.21.1 on the macOS flavors
("re-building of vignette outputs"; fix requested before 2027-01-09). The
vignette saved a surface plot to a PNG file and then included it, but the file
is not written where neither an OpenGL device nor headless Chrome is available.
The vignette now tries once to write a plot, and skips the plot chunks if that
is not possible.

## Test environments

* local: macOS Tahoe (aarch64-apple-darwin23), R 4.6.1, with and without the
  Connectome Workbench

## R CMD check results

0 errors | 0 warnings | 0 notes

On versions of R which report it as a NOTE:

> checking installed package size ... NOTE
    installed size is  9.0Mb
    sub-directories of 1Mb or more:
      R         2.9Mb
      extdata   4.3Mb
      help      1.0Mb

The data are small example CIFTI files, surface geometry, and a brain template,
which the plotting functions and the tests need. They have already been
resampled or cropped to reduce their size, and the larger files in the
development repository are excluded from the CRAN package.

## Reverse dependencies

There are 8 reverse dependencies on CRAN: BayesfMRI, hrf, SparseICA (Imports);
BayesBrainMap, fMRIscrub, fMRItools, neuromapr, templateICAr (Suggests). We
checked them with this version, on a machine with the Connectome Workbench.

* BayesBrainMap, BayesfMRI, fMRIscrub, neuromapr, templateICAr: no new
  problems.
* hrf: a vignette error which also occurs with the CRAN version of ciftiTools,
  and is unrelated.
* SparseICA: could not be compiled on our machine with either version of
  ciftiTools. It only uses `read_cifti`, which is unchanged.
* fMRItools: no new problems on machines without the Connectome Workbench (as
  on CRAN). Where it is installed, one test which was previously skipped now
  runs, and fails because of a missing `ciftiTools::` prefix in that test. This
  will be fixed in fMRItools, which has the same maintainers.
