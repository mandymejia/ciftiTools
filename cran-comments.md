## Submission summary

This is an update of ciftiTools from 0.21.1 to 0.22.0.

It fixes the check ERROR currently reported for 0.21.1 on the macOS flavors
("re-building of vignette outputs"; fix requested before 2027-01-09). The
vignette saved a surface plot to a PNG file and then included it, but the file
is not written where neither an OpenGL device nor headless Chrome is available.
The vignette now tries once to write a plot, and skips the plot chunks if that
is not possible.

Other changes (see NEWS.md): many bug fixes with regression tests, and
corrected documentation, following an audit of the package. Changes to
existing behavior which users may notice:

* `convert_to_dlabel`: the default label Keys are now 1 to N rather than 0 to
  N-1, because the Connectome Workbench reserves Key 0.
* `merge_xifti(xifti_list=)` is renamed to `xii_list`, and
  `apply_parc(mwall_value=)` to `mwall_values`. The old names still work, with
  a deprecation warning.
* Progress updates are printed with `message()` rather than `cat()`.
* The plotting functions no longer close graphics devices which the user has
  open.

The Connectome Workbench (external software, not available on CRAN machines) is
needed to read and write CIFTI files. Tests which need it are skipped on CRAN.
The vignette does not need it.

## Test environments

* local: macOS Tahoe (aarch64-apple-darwin23), R 4.6.1, with and without the
  Connectome Workbench
* win-builder: R-devel, R-release [TO DO: run and fill in]
* macOS builder (mac.r-project.org) [TO DO: run and fill in]

## R CMD check results

0 errors | 0 warnings | 0 notes [TO DO: confirm on the submitted tarball]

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
  problems. [TO DO: BayesfMRI relies on the previous default Keys of
  `convert_to_dlabel`; see the note to the maintainer before submitting.]
* hrf: a vignette error which also occurs with the CRAN version of ciftiTools,
  and is unrelated.
* SparseICA: could not be compiled on our machine with either version of
  ciftiTools. It only uses `read_cifti`, which is unchanged.
* fMRItools: no new problems on machines without the Connectome Workbench (as
  on CRAN). Where it is installed, one test which was previously skipped now
  runs, and fails because of a missing `ciftiTools::` prefix in that test. This
  will be fixed in fMRItools, which has the same maintainers.
