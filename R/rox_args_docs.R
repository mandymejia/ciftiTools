#' labels
#'
#' @section Label Levels:
#'  \code{xifti$meta$subcort$labels} is a factor with the following levels:
#'
#'  \enumerate{
#'    \item Cortex-L
#'    \item Cortex-R
#'    \item Accumbens-L
#'    \item Accumbens-R
#'    \item Amygdala-L
#'    \item Amygdala-R
#'    \item Brain Stem
#'    \item Caudate-L
#'    \item Caudate-R
#'    \item Cerebellum-L
#'    \item Cerebellum-R
#'    \item Diencephalon-L
#'    \item Diencephalon-R
#'    \item Hippocampus-L
#'    \item Hippocampus-R
#'    \item Pallidum-L
#'    \item Pallidum-R
#'    \item Putamen-L
#'    \item Putamen-R
#'    \item Thalamus-L
#'    \item Thalamus-R
#'    \item Other
#'  }
#'
#'  These correspond to the same structures as given by
#'  \code{ft_read_cifti} in the \code{cifti-matlab} MATLAB toolbox. Note that
#'  the first two levels (left and right cortex) are not used.
#' @name labels_Description
#' @keywords internal
NULL

#' brainstructures
#'
#' @param brainstructures Character vector indicating which brain structure(s)
#'  to read in: \code{"left"} (left cortex), \code{"right"} (right cortex)
#'  and/or \code{"subcortical"} (subcortex and cerebellum). Can also be
#'  \code{"all"} (read all three brain structures), or \code{"existing"} 
#'  (read all brain structures in the file). Default: \code{"existing"}.
#'
#'  If a brain structure is indicated but does not exist, a warning will be
#'  raised and that brain structure will be skipped.
#' @name brainstructures_Param_existing
#' @keywords internal
NULL

#' cifti_fname
#'
#' @param cifti_fname File path to a CIFTI file (ending in ".d*.nii").
#' @name cifti_fname_Param
#' @keywords internal
NULL

#' idx
#'
#' @param idx Numeric vector indicating the data indices (columns) to read. If
#'  \code{NULL} (default), read in all the data. Must be a subset of the indices
#'  present in the file, or an error will occur.
#'
#'  For high-resolution CIFTI files, reading in only a subset of the data saves
#'  memory, but will be slower than reading in the entire file due to the
#'  required intermediate steps.
#'
#'  For a dtseries file read in as a \code{"xifti"}, the time metadata
#'  (\code{time_start} and \code{time_step}) is updated to match the columns
#'  which are read, as in \code{\link{select_xifti}}: if \code{idx} is not an
#'  evenly spaced,
#'  increasing sequence, the two are removed with a message.
#' @name idx_Param
#' @keywords internal
NULL

#' original_fnames: for resampling
#'
#' @param original_fnames The files to resample. This is a named list
#'  where each element's name is a file type label, and each element's value
#'  is a file name. Labels must be one of the following: "cortexL", "cortexR",
#'  "ROIcortexL", "ROIcortexR", "surfL", or "surfR". If
#'  \code{read_dir} is not \code{NULL}, then all these file names should be
#'  relative to \code{read_dir}.
#' @name original_fnames_Param_resampled
#' @keywords internal
NULL

#' original_fnames: for remapping
#'
#' @param original_fnames The files to remap. This is a named list
#'  where each element's name is a file type label, and each element's value
#'  is a file name. Labels must be one of the following: "cortexL", "cortexR",
#'  "ROIcortexL", "ROIcortexR". If \code{read_dir} is not \code{NULL}, then all
#'  these file names should be relative to \code{read_dir}.
#' @name original_fnames_Param_remapped
#' @keywords internal
NULL

#'  read_dir: separated files
#'
#' @param read_dir Directory to append to the path of every file being read,
#'  e.g. \code{cortexL_original_fname}. If \code{NULL} (default), do not append
#'  any directory to the path.
#'
#'  \code{read_dir} must already exist, or an error will be raised.
#' @name read_dir_Param_separated
#' @keywords internal
NULL

#' resamp_res: required
#'
#' @param resamp_res Target resolution for resampling (number of
#'  cortical surface vertices per hemisphere).
#' @name resamp_res_Param_required
#' @keywords internal
NULL

#' resamp_res: optional
#'
#' @param resamp_res (Optional) Target resolution for resampling (number of
#'  cortical surface vertices per hemisphere). If \code{NULL} (default), do not
#'  perform resampling.
#' @name resamp_res_Param_optional
#' @keywords internal
NULL

#' resamp_method
#' 
#' @param resamp_method \code{"barycentric"} or \code{"adaptive"}
#'  resampling for the metric or label data. These options correspond to the
#'  Workbench command options \code{"BARYCENTRIC"} and \code{"ADAP_BARY_AREA"}, 
#'  respectively. 
#' 
#'  The Connectome Workbench recommends adaptive resampling for metric and
#'  label data, because it uses all of the original data when downsampling,
#'  whereas barycentric resampling interpolates each new vertex from only
#'  three original vertices. The two methods give nearly the same result when
#'  upsampling. Adaptive resampling requires
#'  \code{area[L/R]_original_fname}: an error occurs without it.
#'
#'  If \code{NULL} (default), the adaptive method is used if
#'  \code{area[L/R]_original_fname} is provided for each cortex which is
#'  resampled (with a message saying so: set \code{resamp_method} to hide
#'  it), and otherwise the barycentric method.
#'
#'  Surface geometry is always resampled with the barycentric method, which
#'  the Workbench recommends for anatomical surfaces, regardless of
#'  \code{resamp_method}.
#' @name resamp_method_Param
#' @keywords internal
NULL

#' area_original_Param
#' 
#' @param areaL_original_fname,areaR_original_fname File paths to the surfaces
#'  to use for vertex area correction during adaptive resampling. (Only used if
#'  resampling with the adaptive method.) \code{area[L/R]_original_fname} should
#'  match the current resolution of the data. The Workbench recommends the
#'  subject's midthickness surface for individual data. For group-average
#'  data it recommends vertex areas averaged across subjects' midthickness
#'  surfaces rather than a group-average surface, which has lost surface area.
#'
#'  A vertex area metric file (".shape.gii") can be given instead of a surface
#'  only to the functions which also have the \code{area[L/R]_target_fname}
#'  argument, and that must be given too. The other functions require a
#'  surface here.
#' 
#'  For resampling: the Workbench command for adaptive resampling requires the 
#'  target surfaces for area correction too. But to make the workflow easier, 
#'  \code{ciftiTools} will resample \code{area[L/R]_original_fname} with the 
#'  barycentric method and use that for the target area.
#' 
#'  For remapping: \code{area[L/R]_target_fname} must be directly provided.
#' 
#' @name area_original_Param
#' @keywords internal
NULL

#' area_target_Param
#' 
#' @param areaL_target_fname,areaR_target_fname File paths to the surfaces 
#'  to use for vertex area correction during adaptive resampling. (Only used if
#'  resampling with the adaptive method.) \code{area[L/R]_target_fname} should
#'  match the target resolution of the data, and be the same kind of file as
#'  \code{area[L/R]_original_fname} (both surfaces, or both vertex area
#'  metrics, ".shape.gii").
#' 
#' @name area_target_Param
#' @keywords internal
NULL

#' ROI_brainstructures
#'
#' @param ROI_brainstructures Character vector indicating which ROIs should be
#'  obtained. \code{"all"} (default) to obtain ROIs for each of the
#'  \code{brainstructures}, or \code{NULL} to not get any ROIs. Otherwise, this
#'  should be a subset of the \code{brainstructures} argument.
#'
#' ROIs are typically the medial wall masks for the left and right cortex, and
#'  the subcortical mask for the subcortex.
#' @name ROI_brainstructures_Param_all
#' @keywords internal
NULL

#' surfL
#'
#' @param surfL (Optional) Left brain surface model. Can be a file
#'  path to a GIFTI surface geometry file (ends in "*.surf.gii"), a
#'  \code{"gifti"} object representing surface geometry, a \code{"surf"}
#'  object, or the name of an fs_LR surface included in \code{ciftiTools}:
#'  "inflated", "very inflated", or "midthickness".
#' @name surfL_Param_optional
#' @keywords internal
NULL

#' surfR
#'
#' @param surfR (Optional) Right brain surface model. Can be a file
#'  path to a GIFTI surface geometry file (ends in "*.surf.gii"), a
#'  \code{"gifti"} object representing surface geometry, a \code{"surf"}
#'  object, or the name of an fs_LR surface included in \code{ciftiTools}:
#'  "inflated", "very inflated", or "midthickness".
#' @name surfR_Param_optional
#' @keywords internal
NULL

#' surfL_fname
#'
#' @param surfL_fname (Optional) File path to a GIFTI surface geometry
#'  file representing the left cortex.
#' @name surfL_fname_Param
#' @keywords internal
NULL

#' surfL_original_fname
#'
#' @param surfL_original_fname (Optional) File path to a GIFTI surface geometry
#'  file representing the left cortex.
#' @name surfL_original_fname_Param
#' @keywords internal
NULL

#' surfL_target_fname
#'
#' @param surfL_target_fname (Optional) Where to save the resampled GIFTI
#'  surface geometry file representing the left cortex.
#' @name surfL_target_fname_Param
#' @keywords internal
NULL

#' surfR_fname
#'
#' @param surfR_fname (Optional) File path to a GIFTI surface geometry
#'  file representing the right cortex.
#' @name surfR_fname_Param
#' @keywords internal
NULL

#' surfR_original_fname
#'
#' @param surfR_original_fname (Optional) File path to a GIFTI surface geometry
#'  file representing the right cortex.
#' @name surfR_original_fname_Param
#' @keywords internal
NULL

#' surfR_target_fname
#'
#' @param surfR_target_fname (Optional) Where to save the resampled GIFTI
#'  surface geometry file representing the right cortex.
#' @name surfR_target_fname_Param
#' @keywords internal
NULL

#' verbose: FALSE
#'
#' @param verbose Should occasional updates be printed? Default: \code{FALSE}.
#' @name verbose_Param_FALSE
#' @keywords internal
NULL

#' verbose: TRUE
#'
#' @param verbose Should occasional updates be printed? Default: \code{TRUE}.
#' @name verbose_Param_TRUE
#' @keywords internal
NULL

#' write_dir: generic
#'
#' @param write_dir Where should the separate files be placed? \code{NULL}
#'  (default) will write them to the current working directory.
#'
#'  \code{write_dir} must already exist, or an error will occur.
#' @name write_dir_Param_generic
#' @keywords internal
NULL

#' xifti
#'
#' @param xifti A \code{"xifti"} object.
#' @name xifti_Param
#' @keywords internal
NULL

#' x: xifti
#'
#' @param x A \code{"xifti"} object.
#' @name x_Param_xifti
#' @keywords internal
NULL

#' Navigating and Embedding the Interactive Plots
#'
#' @section Navigating and Embedding the Interactive Plots:
#'
#'  To navigate the interactive OpenGL window and htmlwidget, left click and
#'  drag the cursor to rotate the meshes. Use the scroll wheel or right click
#'  and drag to zoom. Press the scroll wheel and drag to change the field-of-view.
#'  For OpenGL windows, execute
#'  \code{\link[rgl]{snapshot3d}} to save the current window as a .png file,
#'  \code{\link[rgl:open3d]{close3d}} to close the window, and
#'  \code{\link[rgl:viewpoint]{view3d}} to programmatically control the
#'  perspective.
#'
#'  To embed an interactive plot in an R Markdown document, first execute
#'  \code{rgl::setupKnitr()} to prepare the document for embedding the widget.
#'  Then execute the plot command as you normally would to create a widget (i.e.
#'  without specifying \code{fname}, and by requesting more than one \code{idx}
#'  or by setting \code{widget} to \code{TRUE}). When the R Markdown document is
#'  knitted, the interactive widget should be displayed below the chunk in which
#'  the plot command was executed. See the vignette for an example.
#' @name rgl_interactive_plots_Description
#' @keywords internal
NULL

#' Embedding the Static Plots
#'
#' @section Embedding the Static Plots:
#'
#'  To embed a static plot in an R Markdown document, first execute
#'  \code{rgl::setupKnitr()} to prepare the document for embedding the snapshot
#'  of the OpenGL window. Then execute the plot command as you normally would
#'  to create an OpenGL window (i.e. without specifying \code{fname}, and by
#'  requesting only one \code{idx}). In the options for the chunk in which the
#'  plot command is executed, set \code{rgl=TRUE, format="png"}. You can also
#'  control the image dimensions here e.g. \code{fig.height=3.8, fig.width=5}.
#'  When the R Markdown document is knitted, the static plots should be
#'  displayed below the chunk in which the plot command was executed. See the
#'  vignette for an example.
#'
#' @name rgl_static_plots_Description
#' @keywords internal
NULL

#' Surface plot
#'
#' @param view Which view to display: \code{"both"} (default),
#'  \code{"lateral"}, or \code{"medial"}. Each view will be plotted in a
#'  separate panel row.
#' @param widget Display the plot in an htmlwidget? Should be logical or
#'  \code{NULL} (default), in which case a widget will be used only if needed
#'  (\code{length(idx)>1 & isFALSE(fname)}, \code{fname} is a file path to an
#'  .html file, \code{isFALSE(fname)} with the web render backend, or
#'  \code{rgl.useNULL()} without the web render backend). With the web render
#'  backend a widget is not used when .png files are being saved, although
#'  \code{rgl.useNULL()} is \code{TRUE}.
#' @param title Optional title(s) for the plot(s). It will be printed at the top
#'  in a separate subplot with 1/5 the height of the brain cortex subplots.
#'
#'  Default: \code{NULL} will not use any title if \code{length(idx)==1}.
#'  Otherwise, it will use the time index (dtseries) or name
#'  (dscalar or dlabel) of each data column.
#'
#'  To use a custom title(s), use a length 1 character vector (same title for
#'  each plot) or length \code{length(idx)} character vector (different title
#'  for each plot). Set to an empty character (\code{""}) to omit the title.
#'
#'  If the title is non-empty but does not appear, try lowering \code{cex.title}.
#' @param fname Save the plot(s) (and color legend if applicable)?
#'
#'  If \code{isFALSE(fname)} (default), no files will be written.
#'
#'  If \code{fname} is a length-1 character vector ending in ".html", an html
#'  with an interactive widget will be written.
#'
#'  If neither of the cases above apply, a png image will be written for each
#'  \code{idx}. If \code{isTRUE(fname)} the files will be named by the
#'  data column names (underscores will replace spaces). Or, set \code{fname} to a
#'  length 1 character vector to name files by this prefix followed by the
#'  \code{fname_suffix} (if there is more than one \code{idx}). Or, set
#'  \code{fname} to a character vector with the same
#'  length as \code{idx} to name the files exactly.
#' @param fname_suffix Either the data column names (\code{"names"}) or the
#'  index value (\code{"idx"}).
#' @param cex.title Font size multiplier for the title. \code{NULL} (default)
#'  will use the width in pixels of a brain hemisphere subplot divided by 250
#'  (e.g. \code{2} for a 500 pixel wide subplot, as in the default OpenGL
#'  window showing both hemispheres and both views) for titles up to 20
#'  characters long, and smaller sizes for increasingly longer titles.
#' @param text_color Color for text in title and colorbar legend. Default:
#'  \code{"black"}.
#' @param bg Background color. \code{NULL} (default) will use \code{"white"}.
#'  Also used as the background of the color bar if it is saved to a separate
#'  file. Does not affect the color legend (qualitative data) if printed
#'  separately: it will always have a white background.
#' @param NA_color The color for the medial wall and \code{NA} values. Default:
#'  \code{"white"}.
#' @param alpha Transparency value for mesh coloring, between 0 and 1. Default:
#'  \code{1.0} (no transparency).
#' @param edge_color Outline each edge in this color. Default: \code{NULL} (do
#'  not outline the edges).
#' @param vertex_color Draw each vertex in this color. Default:
#'  \code{NULL} (will use \code{"black"}). Vertices are only drawn if
#'  \code{vertex_size > 0}.
#' @param vertex_size Draw each vertex with this size. Default: \code{0}
#'  (do not draw the vertices).
#' @param material A list of materials from \code{\link[rgl]{material3d}}
#'  to use. For example, \code{list(lit=FALSE, smooth=FALSE)} will use exact colors
#'  from the color scale, rather than adding geometric shading and interpolating
#'  vertex colors. If \code{NULL}, use defaults.
#' @param width,height The dimensions of the RGL window, in pixels. If both are
#'  \code{NULL} (default), these dimensions depend on type of output (OpenGL
#'  window or widget) and subplots (\code{hemisphere}, \code{view}, \code{title},
#'  and \code{slider_title}) and are chosen to be the largest plot within a
#'  1500 x 700 area (OpenGL window) or 600 x 700 area (widget) that maintains
#'  a brain hemisphere subplot dimensions ratio of 10 x 7. Specifying only one
#'  will set the other to maintain this aspect ratio. Both can be specified to
#'  set the dimensions exactly, but note that the dimensions cannot be larger
#'  than the screen resolution. (These arguments do not affect the size of the
#'  legend, which cannot be controlled.)
#'
#'  The plot will be taller than \code{height} to accommodate a title or color
#'  bar.
#'
#'  If multiple \code{idx} are being composited with \code{together}, these
#'  arguments refer to a single \code{idx} within the composited plot, and not
#'  the composited plot itself.
#' @param zoom Adjust the sizes of the brain meshes. Default: \code{NULL} (will
#'  be set to 0.6 for the OpenGL window, 0.67 for the widget, and 0.68 for the
#'  web render backend.)
#' @name surface_plot_Params
#' @keywords internal
NULL

#' faces
#'
#' @param faces An \eqn{F \times 3} matrix, where each row contains the vertex
#'  indices for a given triangular face in the mesh. \eqn{F} is the number of
#'  faces in the mesh.
#'
#' @name faces_Param
#' @keywords internal
NULL

#' vertices
#'
#' @param vertices A \eqn{V \times 3} matrix, where each row contains the Euclidean
#'  coordinates at which a given vertex in the mesh is located. \eqn{V} is the
#'  number of vertices in the mesh.
#'
#' @name vertices_Param
#' @keywords internal
NULL

#' mask: vertices
#'
#' @param mask A length \eqn{V} logical vector indicating if each vertex is
#'  within the input mask.
#'
#' @name mask_Param_vertices
#' @keywords internal
NULL
