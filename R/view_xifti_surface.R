#' Sort out surface & hemisphere args for \code{view_xifti_surface}
#'
#' See \code{\link{view_xifti_surface}} for details.
#'
#' @inheritParams xifti_Param
#' @param surfL Left surface
#' @param surfR Right surface
#' @param hemisphere Hemisphere
#'
#' @return A list with entries "surfL", "surfR" and "hemisphere"
#'
#' @keywords internal
#'
view_xifti_surface.surf_hemi <- function(
  xifti, surfL, surfR, hemisphere){

  # Make hemisphere one of: "left", "right", or c("left", "right")
  if (!is.null(hemisphere)) {
    hemisphere <- unique(vapply(hemisphere, match.arg, "", c("left", "right", "both")))
    if ("both" %in% hemisphere) { hemisphere <- c("left", "right") }
  }

  # Prioritize the surface argument, the surface in the xifti, and the example
  #   surface in that order. Only use the example surface if that cortex data
  #   is present, or if it is indicated in "hemisphere".
  use_example_surf <- c("left"=FALSE, "right"=FALSE)
  for (this_h in c("left", "right")) {
    surf <- switch(this_h, left=surfL, right=surfR)
    surf2 <- switch(this_h, left=xifti$surf$cortex_left, right=xifti$surf$cortex_right)
    surf3 <- ciftiTools.files()$surf[this_h]
    dat <- switch(this_h, left=xifti$data$cortex_left, right=xifti$data$cortex_right)

    if (!is.null(surf)) {
      surf <- read_surf(surf, this_h)
    } else if (!is.null(surf2)) {
      surf <- read_surf(surf2, this_h)
    } else if (this_h %in% hemisphere) {
      surf <- read_surf(surf3, this_h)
      use_example_surf[this_h] <- TRUE
    } else if (is.null(hemisphere)) {
      if (!is.null(dat)) {
        surf <- read_surf(surf3, this_h)
        use_example_surf[this_h] <- TRUE
      }
    }

    if (this_h == "left") {
      surfL <- surf
    } else {
      surfR <- surf
    }
  }

  # Check: at least one surface will be plotted.
  if (is.null(surfL) && is.null(surfR)) {
    stop("No cortical data nor surfaces were provided.")
  }

  # Check: warn if the surfaces might not match.
  if (!is.null(surfL) && !is.null(surfR)) {
    if (all(use_example_surf == c("left"=TRUE, "right"=FALSE))) {
      warning(paste(
        "Using default surface for left hemisphere, which may not match",
        "provided surface for right hemisphere. To avoid this problem, set",
        "`hemisphere=\"right\"` to only plot the right hemisphere, or",
        "provide the matching left hemisphere.\n"
      ))
    }
    if (all(use_example_surf == c("left"=FALSE, "right"=TRUE))) {
      warning(paste(
        "Using default surface for right hemisphere, which may not match",
        "provided surface for left hemisphere. To avoid this problem, set",
        "`hemisphere=\"left\"` to only plot the left hemisphere or",
        "provide the matching right hemisphere.\n"
      ))
    }
  }

  # Check: each surface is the correct hemisphere.
  if (!is.null(surfL$hemisphere) && surfL$hemisphere == "right") {
    warning("The left surface actually corresponds to the right cortex.\n")
  }
  if (!is.null(surfR$hemisphere) && surfR$hemisphere == "left") {
    warning("The right surface actually corresponds to the left cortex.\n")
  }

  if (is.null(hemisphere)) {
    if (!is.null(surfL)) { hemisphere <- "left" }
    if (!is.null(surfR)) { hemisphere <- c(hemisphere, "right") }
  }

  if (length(hemisphere) == 2) { hemisphere <- c("left", "right") } # left first

  list(
    surfL=surfL,
    surfR=surfR,
    hemisphere=hemisphere
  )
}


#' Get the mesh(es) and data values for \code{view_xifti_surface}
#'
#' See \code{\link{view_xifti_surface}} for details.
#'
#' @param xifti The \code{"xifti"}
#' @param surfL Left surface
#' @param surfR Right surface
#' @param hemisphere Hemisphere
#' @param idx Index
#' @param material \code{rgl} material properties
#'
#' @return A list with entries "mesh" and "values"
#'
#' @keywords internal
#'
view_xifti_surface.mesh_val <- function(xifti, surfL, surfR, hemisphere, idx, material=NULL) {

  # ----------------------------------------------------------------------------
  # Get the data values. -------------------------------------------------------
  # ----------------------------------------------------------------------------

  mesh <- list(left=NULL, right=NULL)
  values <- list(left=NULL, right=NULL)

  # solve for cortical resolution.
  res <- infer_resolution(xifti, surfL, surfR)

  # get the mesh and values for each hemisphere
  for (h in hemisphere) {
    h2 <- switch(h, left="right", right="left")
    surf_h <- switch(h, left=surfL, right=surfR)
    mwall_h <- xifti$meta$cortex$medial_wall_mask[[h]]
    cor_h <- switch(h, left="cortex_left", right="cortex_right")
    cor_h2 <- switch(h, left="cortex_right", right="cortex_left")
    res_h <- switch(h, left=res[1], right=res[2])

    # Use empty surface
    if (is.na(res_h)) {
      res_h <- NULL
    } else if (res_h==0) {
      res_h <- switch(h, left=res[2], right=res[1])
      mwall_h <- xifti$meta$cortex$medial_wall_mask[[h2]]
      if (is.na(res_h) || res_h==0) { res_h <- NULL }
    }

    if (is.null(mwall_h)) {
      if (is.null(res_h) || (!is.null(xifti$data[[cor_h]]) && (nrow(xifti$data[[cor_h]]) != res_h))) {
        stop(
          "Cannot infer medial wall locations on ", h,
          " cortex. Please provide $meta$cortex$medial_wall_mask$", h
        )
      } else {
        mwall_h <- rep(TRUE, res_h)
      }
    }

    if (nrow(surf_h$vertices) != res_h) {
      ciftiTools_msg(paste(
        "The",h,"surface is not in the inferred resolution,", res_h, ".",
        "Resampling the",h,"surface. (This requires the Connectome Workbench:",
        "if it cannot be found an error will occur; set the \"wb_path\" option",
        "or correct the surface prior to plotting.)"
      ))

      surf_h <- resample_surf(surf_h, res_h, hemisphere=h)

      if (nrow(surf_h$vertices) != res_h) {
        stop(paste(
          "The",h,"surface could not be resampled to match the inferred resolution,",
          res_h, ". Check that the `xifti` dimensions are as expected?",
          "If no surface was provided, you can also try adding one to the `xifti` object",
          "with `add_surf`."
        ))
      }
    }

    # Get data values.
    values[[h]] <- matrix(NA, ncol=length(idx), nrow=res_h)
    if (!is.null(xifti$data[[cor_h]])) {
      if (ncol(xifti$data[[cor_h]]) == 0) {
        stop("There are zero data columns in the `xifti`.")
      } else if (!all(idx %in% seq_len(ncol(xifti$data[[cor_h]])))) {
        stop(paste0(
          "At least one requested index/indices was not a valid column in",
          " the xifti (between 1 and ", ncol(xifti$data[[cor_h]]), ")."
        ))
      }
      values[[h]][mwall_h,] <- xifti$data[[cor_h]][,idx, drop=FALSE]
    }

    ## Construct the mesh.
    vertices_h <- t(cbind(
      surf_h$vertices,
      ### Add homogenous coordinates
      rep(1, nrow(surf_h$vertices))
    ))
    faces_h <- t(surf_h$faces)
    mesh[[h]] <- rgl::tmesh3d(
      vertices_h, faces_h, meshColor = "vertices",
      material=material
    )
    ## Add normals for smooth coloring.
    mesh[[h]] <- rgl::addNormals(mesh[[h]])
  }

  list(mesh=mesh, values=values)
}

#' Get the palettes and data color mapping for \code{view_xifti_surface}
#'
#' See \code{\link{view_xifti_surface}} for details.
#'
#' @param hemisphere,values,idx see \code{\link{view_xifti_surface}}
#' @param colors,color_mode,zlim,digits see
#'  \code{\link{view_xifti_surface}}
#' @param xifti_meta \code{xifti$meta}
#' @param surfL,surfR see \code{\link{view_xifti_surface}}
#'
#' @return A list with entries "pal_base", "pal", "color_vals", and "unique_vals"
#'
#' @keywords internal
#'
view_xifti_surface.color <- function(
  hemisphere, values, idx,
  colors, color_mode, zlim, digits,
  xifti_meta,
  surfL, surfR) {

  # For qualitative color legend if xifti was not dlabel
  unique_vals <- NULL

  # Put values together (to use data bounds across all measurements/columns)
  nvertL <- ifelse("left" %in% hemisphere, nrow(values$left), 0)
  if (!is.null(values)) {
    values <- do.call(rbind, values)
    values[is.nan(values)] <- NA
    if (all(is.na(values))) { values <- NULL }
  }

  any_colors <- !is.null(values)
  if (any_colors) {

    if (is.null(digits)) {
      signif_digits <- 3
    } else {
      signif_digits <- digits
    }
    DATA_MIN <- signif(min(values, na.rm=TRUE), signif_digits)
    DATA_MAX <- signif(max(values, na.rm=TRUE), signif_digits)

    # A palette `data.frame` provides the color limits itself.
    if (color_mode != "qualitative" && is.data.frame(colors)) {
      stopifnot(ncol(colors)==2 && all(colnames(colors)==c("color", "value")))
      colors <- colors[order(colors$value),]
      zlim <- range(colors$value)
    }

    if (is.null(zlim)) {
      if (color_mode=="qualitative") {
        if (!is.null(zlim)) { warning("`zlim` not supported for qualitative data. Ignoring.") }
        # Placeholder: the color limits will actually be 1 to the number of unique values.
        # This variable `zlim` won't be used.
        zlim <- c(0,1)
      } else {
        zlim <- view_xifti.zlim(values, color_mode, digits)
      }
    }

    zlim[zlim==-Inf] <- DATA_MIN
    zlim[zlim==Inf] <- DATA_MAX

    # Make base palette and full palette.
    if (color_mode=="qualitative") {
      # For .dlabel files, use the included labels metadata colors.
      if ((!is.null(xifti_meta$cifti$intent) && xifti_meta$cifti$intent==3007)) {
        if (length(unique(xifti_meta$cifti$labels[idx])) > 1) {
          message("Color labels from first requested column will be used.")
        }
        labs <- xifti_meta$cifti$labels[[idx[1]]]
        # Map the data from the keys to the rows of the label table, sorted
        # by key. This way the palette values are ascending and contiguous
        # whatever the keys are. (Keys not in the table become `NA`.)
        labs <- labs[order(labs$Key),]
        values[,] <- match(values, labs$Key)
        if (is.null(colors)) {
          pal_base <- data.frame(
            color = grDevices::rgb(labs$Red, labs$Green, labs$Blue, labs$Alpha),
            value = seq_len(nrow(labs))
          )
        } else {
          # One color for each label in the table.
          pal_base <- make_color_pal(
            colors=colors, color_mode=color_mode, zlim=nrow(labs)
          )
        }
      # Otherwise, use the usual colors.
      } else {
        unique_vals <- sort(unique(as.vector(values[!is.na(values)])))
        values[,] <- as.numeric(factor(values, levels=unique_vals))
        pal_base <- make_color_pal(
          colors=colors, color_mode=color_mode, zlim=length(unique_vals)
        )
      }
      pal <- pal_base
    } else {
      if (is.data.frame(colors)) {
        stopifnot(ncol(colors)==2 && all(colnames(colors)==c("color", "value")))
        pal_base <- colors
      } else {
        pal_base <- make_color_pal(colors=colors, color_mode=color_mode, zlim=zlim)
      }
      pal <- expand_color_pal(pal_base)
    }

    # Map each vertex to a color by its value.
    values[,] <- use_color_pal(as.vector(values), pal, indices=TRUE)

    # Put values back apart into left and right cortex
    if (length(hemisphere) == 2) {
      values <- list(
        left = values[1:nvertL,, drop=FALSE],
        right = values[(nvertL+1):nrow(values),, drop=FALSE]
      )
    } else if (hemisphere == "left") {
      values <- list(
        left = values,
        right = NULL
      )
    } else if (hemisphere == "right") {
      values <- list(
        left = NULL,
        right = values
      )
    }

  } else {
    pal <- pal_base <- NULL
    # Will become NA_color
    values <- list(left=matrix(0), right=matrix(0))
  }

  list(pal_base=pal_base, pal=pal, color_vals=values, unique_vals=unique_vals)
}

#' Get the outline data for \code{view_xifti_surface}
#'
#' See \code{\link{view_xifti_surface}} for details.
#'
#' @param outline See \code{\link{view_xifti_surface}}.
#' @param xifti The \code{"xifti"} being plotted.
#' @param idx The indices being plotted.
#'
#' @return A list with entries \code{"left"} and \code{"right"}: for each
#'  cortex, a matrix of the outline values with one row per vertex (the medial
#'  wall is \code{NA}), and either one column or one column per \code{idx}
#'  (in the order of \code{idx}).
#'  An entry is \code{NULL} if \code{outline} has no data for that cortex.
#'
#' @keywords internal
#'
view_xifti_surface.outline_data <- function(outline, xifti, idx) {
  out <- list(left=NULL, right=NULL)

  if (is.xifti(outline, messages=FALSE)) {
    for (h in c("left", "right")) {
      dat <- outline$data[[paste0("cortex_", h)]]
      if (is.null(dat)) { next }
      mwall <- outline$meta$cortex$medial_wall_mask[[h]]
      if (!is.null(mwall)) { dat <- unmask_cortex(dat, mwall, mwall_fill=NA) }
      out[[h]] <- dat
    }
    if (is.null(out$left) && is.null(out$right)) {
      stop("`outline` has no cortical data.")
    }

  } else {
    if (!(is.numeric(outline) || is.logical(outline))) {
      stop(
        "`outline` should be a \"xifti\" object, or a logical or numeric ",
        "vector or matrix with one row per data location of `xifti`."
      )
    }
    outline <- as.matrix(outline)
    if (nrow(outline) != nrow(xifti)) {
      stop(
        "`outline` has ", nrow(outline), " rows, but `xifti` has ",
        nrow(xifti), " data locations. Each row of `outline` should ",
        "correspond to a data location of `xifti` (as in `as.matrix(xifti)`)."
      )
    }
    first_row <- 0
    for (h in c("left", "right")) {
      dat <- xifti$data[[paste0("cortex_", h)]]
      if (is.null(dat)) { next }
      rows <- first_row + seq_len(nrow(dat))
      first_row <- first_row + nrow(dat)
      dat <- outline[rows,,drop=FALSE]
      mwall <- xifti$meta$cortex$medial_wall_mask[[h]]
      if (!is.null(mwall)) { dat <- unmask_cortex(dat, mwall, mwall_fill=NA) }
      out[[h]] <- dat
    }
  }

  # Check the number of columns.
  n_col <- unique(vapply(out[!vapply(out, is.null, FALSE)], ncol, 0))
  if (length(n_col) > 1) {
    stop("`outline` has a different number of columns for each cortex.")
  }
  if (n_col > 1 && n_col == ncol(xifti)) {
    # One column for each column of `xifti`: use the columns being plotted.
    for (h in c("left", "right")) {
      if (!is.null(out[[h]])) { out[[h]] <- out[[h]][,idx,drop=FALSE] }
    }
  } else if (!(n_col %in% c(1, length(idx)))) {
    stop(
      "`outline` has ", n_col, " columns. It should have one column, which ",
      "is used for every `idx`, one column for each column of `xifti` (",
      ncol(xifti), "), or one column for each `idx` (", length(idx), ")."
    )
  }

  out
}

#' Get the outline vertices for \code{view_xifti_surface}
#'
#' Identify the vertices on either side of the border between regions of
#'  different values. Two vertices are neighbors if they share a face. The
#'  outer side of a border is the side with the lower value: for a mask,
#'  outside the mask. The first ring of the outline is on the outer side, the
#'  second on the inner side, and the rings alternate from there: so there are
#'  \code{ceiling(width/2)} rings on the outer side and \code{floor(width/2)}
#'  on the inner side. Each ring stays within the region it starts in.
#'
#' @param vals The values at each vertex. \code{NA} values are not part of any
#'  region: no border is drawn between them and other vertices.
#' @param faces The \eqn{F \times 3} matrix of the surface faces.
#' @param width The width of the outline, in vertices.
#'
#' @return Logical vector indicating the vertices on the outline.
#'
#' @keywords internal
#'
view_xifti_surface.outline_verts <- function(vals, faces, width) {
  vals <- as.numeric(vals)

  # Each edge of each face, in both directions.
  edges <- rbind(faces[,c(1,2)], faces[,c(2,3)], faces[,c(3,1)])
  edges <- rbind(edges, edges[,c(2,1)])
  val_from <- vals[edges[,1]]
  val_to <- vals[edges[,2]]
  lower <- (val_from < val_to) %in% TRUE
  same <- (val_from == val_to) %in% TRUE

  # Add `n_rings - 1` rings to `is_side`, each within the same region.
  grow <- function(is_side, n_rings) {
    for (rr in seq_len(n_rings - 1)) {
      new <- edges[same & is_side[edges[,1]] & !is_side[edges[,2]], 2]
      if (length(new) == 0) { break }
      is_side[new] <- TRUE
    }
    is_side
  }

  # First ring on each side: vertices with a neighbor of a higher value (outer)
  #   or of a lower value (inner).
  outer <- inner <- rep(FALSE, length(vals))
  outer[edges[lower, 1]] <- TRUE
  inner[edges[lower, 2]] <- TRUE

  is_outline <- grow(outer, ceiling(width/2))
  if (width >= 2) { is_outline <- is_outline | grow(inner, floor(width/2)) }
  is_outline
}

#' Draw title in RGL
#'
#' See \code{\link{view_xifti_surface}} for details.
#'
#' @param title Title text or \code{NULL}
#' @param xifti_meta \code{xifti$meta}
#' @param this_idx The index
#' @param cex.title,text_color See \code{\link{view_xifti_surface}}
#' @param indiv_panel_width The width of the panel to write the title in
#'
#' @return The RGL object ID for the title
#'
#' @keywords internal
#'
view_xifti_surface.draw_title <- function(title, xifti_meta, this_idx, cex.title, text_color, indiv_panel_width){

  if (is.null(title)) {
    title <- view_xifti.title(xifti_meta, this_idx)
  }

  if (is.null(cex.title)) {
    cex.title <- indiv_panel_width / 250
    if (nchar(title) > 20) { cex.title <- cex.title * sqrt(20 / nchar(title)) }
    cex.title <- round(cex.title*100)/100
  }

  rgl::text3d(
    x=0, y=0, z=0,
    cex=cex.title,
    adj = c(.5, .5),
    font=2, # Forget if this made a difference...
    color=text_color,
    text=title
  )
}

#' Draw a title as a 2D background of the current subscene
#'
#' Like \code{\link{view_xifti_surface.draw_title}}, but the title can be
#'  placed anywhere along the width of the subscene. Used for the slider
#'  title, to center it beneath the color bar.
#'
#' @param title The title text.
#' @param x Horizontal position of the center of the title, as a fraction of
#'  the subscene width.
#' @inheritParams view_xifti_surface.draw_title
#' @param bg The background color.
#'
#' @return The RGL object ID for the background
#'
#' @keywords internal
#'
view_xifti_surface.draw_title_2d <- function(title, x, cex.title, text_color, indiv_panel_width, bg){
  if (is.null(cex.title)) {
    cex.title <- indiv_panel_width / 250
    if (nchar(title) > 20) { cex.title <- cex.title * sqrt(20 / nchar(title)) }
    cex.title <- round(cex.title*100)/100
  }

  magnify <- 2 # render at 2x the viewport size, for sharp text
  rgl::bgplot3d({
    graphics::par(mar=c(0,0,0,0))
    graphics::plot.new()
    graphics::text(
      x=x, y=.5, labels=title, adj=c(.5, .5),
      # Match the size of text drawn with `rgl::text3d`.
      cex=cex.title * magnify * 1.65,
      col=text_color
    )
  }, bg.color=bg, magnify=magnify)
}

#' Draw brain hemisphere mesh in RGL
#'
#' See \code{\link{view_xifti_surface}} for details.
#'
#' @param mesh RGL brain mesh
#' @param mesh_color The color at each vertex
#' @param alpha,vertex_color,vertex_size,edge_color,material See
#'  \code{\link{view_xifti_surface}}
#'
#' @return A list of the RGL object IDs for the mesh (\code{"mesh_col"}) and, if
#'  drawn, the vertices (\code{"mesh_vert"}) and edges (\code{"mesh_edge"})
#'
#' @keywords internal
#'
view_xifti_surface.draw_mesh <- function(
  mesh, mesh_color, alpha,
  vertex_color, vertex_size, edge_color, material){

  specular <- "black"
  if (!is.null(material) && "specular" %in% names(material)) {
    specular <- material[["specular"]]
  }

  # Draw the mesh.
  mesh_col <- rgl::shade3d(
    mesh,
    color=mesh_color,
    specular=specular,
    alpha=alpha,
    legend=TRUE
  )

  ## Vertices.
  if (vertex_size > 0) {
    mesh_vert <- rgl::shade3d(
      mesh,
      color=vertex_color, size=vertex_size,
      specular=specular,
      front="points", back="points",
      legend=FALSE
    )
  } else {
    mesh_vert <- NULL
  }

  ## Edges.
  if (!is.null(edge_color)) {
    mesh_edge <- rgl::shade3d(
      mesh,
      color=edge_color,
      specular=specular,
      front="lines", back="lines",
      legend=FALSE
    )
  } else {
    mesh_edge <- NULL
  }

  out <- list(mesh_col=mesh_col, mesh_vert=mesh_vert, mesh_edge=mesh_edge)
  out[!vapply(out, is.null, FALSE)]
}

#' View cortical surface data in a \code{"xifti"}
#'
#' Visualize \code{"xifti"} cortical data using an interactive OpenGL window
#'  or htmlwidget made with \code{rgl}. The \code{rmarkdown} package is
#'  required for the htmlwidget functionality.
#'
#' @inheritSection rgl_interactive_plots_Description Navigating and Embedding the Interactive Plots
#' @inheritSection rgl_static_plots_Description Embedding the Static Plots
#'
#' @inheritParams xifti_Param
#' @param surfL,surfR (Optional) The brain surface model to use. Each can be a
#'  \code{"surf"} object, any valid argument to \code{\link{read_surf}}, or one
#'  of \code{"very inflated"}, \code{"inflated"}, or \code{"midthickness"}. If
#'  provided, it will override \code{xifti$surf$cortex_left} or
#'  \code{xifti$surf$cortex_right} if it exists. Leave as \code{NULL} (default)
#'  to use \code{xifti$surf$cortex_left} or \code{xifti$surf$cortex_right} if it
#'  exists, or the default inflated surfaces if it does not exist.
#'
#' @param color_mode (Optional) \code{"sequential"}, \code{"qualitative"},
#'  \code{"diverging"}, or \code{"auto"} (default). Auto mode will use the
#'  qualitative color mode if the \code{"xifti"} object represents a .dlabel
#'  CIFTI (intent 3007). Otherwise, if \code{zlim} has length 3 it will use the
#'  diverging mode, and if \code{zlim} has length 2 it will use the diverging
#'  mode if the limits have opposite signs and the sequential mode if not. If
#'  \code{zlim} is not provided (or has any other length), it will use the
#'  diverging mode if the 5th
#'  percentile of the data is negative and the 95th percentile is positive, and
#'  the sequential mode if not (i.e. if at least 95\% of the values are
#'  non-negative, or at least 95\% are non-positive). See
#'  \code{\link{make_color_pal}} for more details.
#' @param zlim (Optional) Controls the mapping of values to each
#'  color in \code{colors}. If the length is longer than
#'  one, using -Inf will set the value to the data minimum, and Inf will set
#'  the value to the data maximum. See \code{\link{make_color_pal}}
#'  description for more details.
#' @param colors (Optional) \code{"ROY_BIG_BL"}, vector of colors to use,
#'  the name of a ColorBrewer palette (see \code{RColorBrewer::brewer.pal.info}
#'  and colorbrewer2.org), the name of a viridisLite palette, or a data.frame
#'  with columns \code{"color"} and \code{"value"} (will override \code{zlim}).
#'  If \code{NULL}
#'  (default), will use the positive half of \code{"ROY_BIG_BL"}, or its negative
#'  half if the 5th percentile of the data is negative (sequential),
#'  \code{"Set2"} (qualitative), or the full \code{"ROY_BIG_BL"} (diverging). An
#'  exception to these defaults is if the \code{"xifti"} object represents a
#'  .dlabel CIFTI (intent 3007), in which case the colors in the label table
#'  will be used. See \code{\link{make_color_pal}} for more details.
#' @param idx The time/column index of the data to display. \code{NULL} (default)
#'  will display the first column.
#'
#'  If its length is greater than one, and \code{isFALSE(fname)},
#'  a widget must be used since a single OpenGL window cannot show multiple
#'  indexes. A slider will be added to the widget to control what time/column
#'  is being displayed.
#' @param hemisphere Which brain cortex to display: \code{"both"},
#'  \code{"left"}, or \code{"right"}. Each will be plotted in a separate panel
#'  column.
#'
#'  If a brain cortex is requested but no surface is available, a default
#'  inflated surface will be used.
#'
#'  This argument can also be \code{NULL} (default). In this case, each cortex
#'  with a surface (from \code{surfL}/\code{surfR} or \code{xifti$surf}) or with
#'  data (i.e. if \code{xifti$data$cortex_left} and/or
#'  \code{xifti$data$cortex_right} exist) will be displayed; the default
#'  inflated surface included with \code{ciftiTools} will be used for a cortex
#'  with data but no surface.
#'
#'  Surfaces without data will be colored white.
#' @param together Requires saving image files: if \code{isFALSE(fname)}, the
#'  composite image will be written to a temporary file, and a message will
#'  report its path.
#'  Use this argument to create and save a composite image which combines
#'  multiple plots. \code{NULL} (default) will not combine any plots. Otherwise,
#'  this argument should be a character vector with one or more of the
#'  following entries:
#'
#'  \code{"leg"} to combine the color legend with each \code{"xifti"} data plot.
#'  Overrides/ignores \code{legend_embed}.
#'
#'  \code{"idx"} to place all the plots for the different \code{"idx"} in a grid.
#'  If the data is not qualitative, a shared color bar will be added to the bottom
#'  of the composite. If the data is qualitative, a shared color legend will be
#'  added to the bottom only if \code{"leg"} is in \code{together}.
#
#  \code{"bs"} (\code{view_xifti} only) to place the cortical and subcortical plots
#  side-by-side.
#
#'  For greater control see \code{view_comp} or \code{gridExtra::arrangeGrob}.
#' @param together_ncol If \code{"idx" \%in\% together}, this determines the number
#'  of columns to use in the array of subplots for different indices.
#'  By default, the number of columns and rows will be determined such that they
#'  are about equal.
#' @param together_title If a composite image is made based on \code{together},
#'  use this argument to add a grand title to the composite image. Should be
#'  a length-one character vector or \code{NULL} (default) to not add a grand title.
#' @inheritParams surface_plot_Params
#' @param slider_title Text at bottom of plot that will be added if a slider
#'  is used, to provide a title for it. Default: \code{"Index"}.
#'  If \code{NULL} or an empty character, no title will be added.
#' @param legend_fname Save the color legend? Since the legend is the same
#'  for each \code{idx} only one legend is written even if \code{length(idx)>1}.
#'  This argument can be \code{NULL} or \code{FALSE} to not save the legend
#'  (if the plot is written to a file with \code{fname} and the legend is not
#'  embedded in it, then the legend is not drawn at all), an exact file
#'  path, or a length-one character vector with "\[fname\]" in it, which will
#'  name the legend based on \code{fname[1]}. For example, if \code{fname[1]}
#'  is \code{"plots/my_cifti.png"} and \code{legend_fname} is \code{"[fname]_legend"}
#'  (default), then the legend plot will be saved to \code{"plots/my_cifti_legend.png"}.
#' @param legend_ncol Number of columns in color legend. If
#'  \code{NULL} (default), use about \code{0.8 * sqrt(n)} columns, where
#'  \code{n} is the number of legend entries. Only applies if the color
#'  legend is used (qualitative data).
#' @param legend_alllevels Show all label levels in the color legend? If
#'  \code{FALSE} (default), just show the levels present in the data being
#'  viewed. Only applies if the color legend is used (qualitative data).
#' @param legend_embed Should the colorbar be embedded in the plot?
#'  It will be positioned in the bottom-left corner, in a separate subplot
#'  with 1/5 the height of the brain cortex subplots. Default: \code{NULL},
#'  which is treated as \code{TRUE} for the color bar. If \code{FALSE},
#'  print it separately instead, or save it separately if the plot is written
#'  to a file (see \code{legend_fname}).
#'
#'  Applies to the color bar (sequential or diverging data), or if
#'  \code{"leg" \%in\% together}. Otherwise the color legend
#'  (qualitative data) cannot be embedded at the moment: if \code{TRUE} for
#'  qualitative data, a color bar showing the colors in order will be embedded
#'  instead, with a warning.
#' @param digits The number of digits for the colorbar legend ticks.
#'  If \code{NULL} (default), let \code{\link{format}} decide.
#' @param scientific Use scientific notation? If \code{NA} (default), let
#'  \code{\link{format}} decide.
#' @param borders Only applicable if \code{color_mode} is \code{"qualitative"}.
#'  Border vertices will be identified (those that share a face with at least
#'  one vertex of a different value) and colored over. If this argument is
#'  \code{TRUE} borders will be colored in black; provide the name of a different
#'  color to use that instead. If \code{FALSE} (default) or \code{NULL}, do
#'  not draw borders.
#' @param outline (Optional) Regions to outline on top of the plot, e.g.
#'  significant clusters. Vertices along the border between regions of
#'  different values are colored with \code{outline_color}, whatever the
#'  \code{color_mode} (see \code{outline_width}). So, for a binary mask the
#'  outline is drawn around the mask, and for a "dlabel" parcellation it is
#'  drawn around each parcel.
#'
#'  \code{outline} can be a \code{"xifti"} object with cortical data in the
#'  same resolution as \code{xifti}, e.g. \code{xifti > 2}. Or, it can be a
#'  logical or numeric vector or matrix with one row per data location of
#'  \code{xifti} (as in \code{as.matrix(xifti)}). It should have one column,
#'  which is used for every \code{idx}; one column for each column of
#'  \code{xifti}, of which the \code{idx} columns are used; or one column for
#'  each \code{idx}.
#'  \code{NA} values and the medial wall are not part of any region, so no
#'  outline is drawn between them and other vertices.
#'
#'  If \code{NULL} (default) or \code{FALSE}, no outline is drawn. The outline
#'  is drawn over \code{borders}.
#' @param outline_color The color of the outline. Default: \code{"black"}.
#' @param outline_width The width of the outline, in vertices. The outer side
#'  of the border between two regions is the side with the lower value: for a
#'  mask, outside the mask (\code{FALSE} or \code{0}). \code{1} (default)
#'  colors the ring of vertices just outside the border, \code{2} adds the
#'  ring just inside it, \code{3} adds a second ring outside, and so on,
#'  alternating. So there are \code{ceiling(outline_width/2)} rings outside the
#'  border and \code{floor(outline_width/2)} inside. Since each ring is one
#'  vertex wide, the width on the plot depends on the resolution of the
#'  surface.
#' @param shadows Number from 0 (maximum added lighting) to 1 (no added
#'  lighting) to control the darkness and extent of shadowing on the 3D surface.
#'  Default: \code{1}. Shadows help render the shape of the surface, but can
#'  be distracting if interpretation of the data depends on small differences in
#'  brightness along the color scale.
#' @return If a png or html file(s) were written, the names of the files for
#'  each index (and color legend if applicable) will be returned. Otherwise,
#'  the widget itself is returned if a widget was used, and the rgl object IDs
#'  are returned if an OpenGL window was used. The rgl object IDs are useful
#'  for further programmatic manipulation of the OpenGL window.
#'
#' @importFrom grDevices dev.list dev.off png rgb
#' @importFrom stats quantile
#' @family visualizing
#' @export
view_xifti_surface <- function(
  xifti=NULL, surfL=NULL, surfR=NULL,
  color_mode="auto", zlim=NULL, colors=NULL,
  idx=NULL, hemisphere=NULL,
  together=NULL, together_ncol=NULL, together_title=NULL,
  view=c("both", "lateral", "medial"), widget=NULL,
  title=NULL, slider_title="Index",
  fname=FALSE, fname_suffix=c("names", "idx"), legend_fname="[fname]_legend",
  legend_ncol=NULL, legend_alllevels=FALSE, legend_embed=NULL,
  digits=NULL, scientific=NA,
  cex.title=NULL, text_color="black", bg=NULL,
  NA_color="white", borders=FALSE,
  outline=NULL, outline_color="black", outline_width=1,
  alpha=1.0,
  edge_color=NULL, vertex_color=NULL, vertex_size=0,
  material=NULL, shadows=1,
  width=NULL, height=NULL, zoom=NULL
  ) {

  # `surfL`, `surfR`
  if (is.character(surfL) && length(surfL)==1 && surfL %in% c("inflated", "very inflated", "midthickness")) {
    surfL <- load_surf("left", surfL)
  }
  if (is.character(surfR) && length(surfR)==1 && surfR %in% c("inflated", "very inflated", "midthickness")) {
    surfR <- load_surf("right", surfR)
  }

  # If there is no `xifti`, plot the surfaces alone. Do this first, so that the
  # arguments are passed on as they were provided.
  if (is.null(xifti)) {
    if (is.null(surfL) && is.null(surfR)) {
      warning("Nothing to plot in `view_xifti_surface`.\n")
      return(NULL)
    } else {
      if (!is.null(idx) && (length(idx)>1 || idx!=1)) {
        warning("Ignoring `idx` argument, since there is no data to plot.\n")
      }
      return(
        view_xifti_surface(
          xifti=make_xifti(surfL=surfL, surfR=surfR),
          colors=colors, hemisphere=hemisphere,
          together=together, together_ncol=together_ncol,
          together_title=together_title,
          view=view, widget=widget,
          title=title, slider_title=slider_title,
          fname=fname, fname_suffix=fname_suffix, legend_fname=legend_fname,
          legend_ncol=legend_ncol, legend_embed=legend_embed, digits=digits,
          cex.title=cex.title, text_color=text_color, bg=bg,
          NA_color=NA_color, borders=borders,
          outline=outline, outline_color=outline_color,
          outline_width=outline_width, alpha=alpha,
          edge_color=edge_color,
          vertex_color=vertex_color, vertex_size=vertex_size,
          material=material, shadows=shadows,
          width=width, height=height, zoom=zoom
        )
      )
    }
  }

  # Close the graphics devices which are opened here when the function exits,
  #   even if there is an error. Leave the other devices as they are (e.g.
  #   those opened by the user), with the same one being active.
  # Formerly, all the open devices were closed here, to try to avoid this
  #   error with the color bar, which happens if the device is too small:
  #     Error in par(old.par) :
  #     invalid value specified for graphical parameter "pin"
  #   It is not needed for that: the color bar of a file is drawn on a new
  #   device, and the error is caught where the color bar is drawn.
  devs <- view_dev.start()
  on.exit(view_dev.end(devs), add=TRUE)

  # ----------------------------------------------------------------------------
  # Check arguments ------------------------------------------------------------
  # ----------------------------------------------------------------------------

  # Determine output type.
  # Based on: `idx`, `widget`, and `fname`.
  if (is.null(idx)) { idx <- 1 }
  if (is.null(fname)) { fname <- FALSE }
  if (is.null(legend_fname)) { legend_fname <- FALSE }
  idx <- as.numeric(idx)
  if (length(widget) > 1) {
    warning("Using the first entry of `widget`.")
    widget <- as.logical(widget[[1]])
  }

  fname <- resolve_together_fname(together, fname)

  # Check that the backend can make the requested output, now that `fname` is
  # known: PNG files need webshot2 and Chrome on the web-render backend.
  check_render_backend(fname)

  # rgl can't make pixels but no platform override enabled the web backend:
  # fall back to an HTML widget so the user always gets *something*.
  if (!web_render_active() && rgl::rgl.useNULL()) {
    if (is.character(fname) && any(endsWith(fname, ".png"))) {
      warning(
        "Cannot render PNG: rgl is in null-device mode and no web backend is ",
        "enabled. Saving an HTML widget instead. Either set up xvfb + native ",
        "rgl, or install webshot2 + Chrome and `options(ciftiTools.web_render = TRUE)`.\n",
        call. = FALSE
      )
    }
    if (length(fname) > 1) {
      warning("Using first entry of `fname`, since only one html file is being written.\n")
      fname <- fname[1]
    }
    widget <- TRUE
  } else if (isFALSE(fname)) {
    if (web_render_active()) {
      # Web-render backend has no native OpenGL window; interactive view = widget.
      if (isFALSE(widget)) {
        warning(
          "`widget=FALSE` is not supported on the web-render backend. ",
          "Setting `widget` to `TRUE`.\n",
          call. = FALSE
        )
      }
      widget <- TRUE
    } else if (isFALSE(widget) && (length(idx) > 1)) {
      warning(
        "`widget` is `FALSE` but `length(idx) > 1`. ",
        "This is not permissible since the OpenGL window can only show one measurement at a time. ",
        "Setting `widget` to `TRUE`. ",
        "To view multiple measurements without a widget, set `fname` to save .png files or an .html file. ",
        "Or, select a single `idx` to view in the OpenGL window.\n"
      )
      widget <- TRUE
    }
    if (is.null(widget)) { widget <- length(idx) > 1 }
  } else {
    if (is.character(fname)) {
      fname_dirs <- unique(dirname(fname))
      if (!all(dir.exists(fname_dirs))) { stop("`fname` directory does not exist.") }
      fname_is_html <- grepl("\\.html$", fname)
      if (any(fname_is_html)) {
        if (length(fname) > 1) { warning("Using the first entry of `fname` which ends in `'.html'`.\n") }
        fname <- fname[fname_is_html][1]
        if (isFALSE(widget)) { warning("Saving an .html file requires rendering a widget. Setting `widget=TRUE`.\n") }
        widget <- TRUE
      } else {
        if (isTRUE(widget)) {
          warning(
            "`fname` is not `FALSE` but `widget` is `TRUE`. ",
            "`view_xifti_surface` assumes the user wants to save a .png file(s), but these can only be rendered using the Open GL window. ",
            "Setting `widget` to `FALSE` in order to render .png file(s) using OpenGL. ",
            "To save an html file instead, append `'.html'` to `fname`. ",
            "Or, to view a widget rather than writing any files, set `fname` to `FALSE`.\n"
          )
        }
        widget <- FALSE
      }
    } else if (isTRUE(fname)) {
      if (isTRUE(widget)) {
        warning(
          "`fname` is not `FALSE` but `widget` is `TRUE`. ",
          "`view_xifti_surface` assumes the user wants to save a .png file(s), but these can only be rendered using the Open GL window. ",
          "Setting `widget` to `FALSE` in order to render .png file(s) using OpenGL. ",
          "To save an html file instead, append `'.html'` to `fname`. ",
          "Or, to view a widget rather than writing any files, set `fname` to `FALSE`.\n"
        )
      }
      widget <- FALSE
    }
  } # `widget` should be `TRUE` or `FALSE` now.

  saving_file <- !isFALSE(fname)

  # File saving: `together`
  if (!is.null(together)) {

    # TO DO: allow display of static composites in the widget?

    if (widget) { stop(
      "Composite images are not compatible with widget. ",
      "Set `together=NULL` or `widget=FALSE`."
    ) }

    if (!saving_file) { stop(
      "Composite images are not compatible with OpenGL window. ",
      "Set `together=NULL` or file path(s) for `fname`."
    ) }

    # Check packages
    pkg <- vapply(c("png", "grid", "gridExtra"), requireNamespace, quietly=TRUE, FALSE)
    if (any(!pkg)) {
      stop(
        "These packages need to be installed to use `view_comp`: ",
        paste(names(pkg)[!pkg], collapse=", "), call.=FALSE
      )
    }

    # check `together`
    together <- match.arg(together, c("leg", "idx"), several.ok=TRUE)
    together_leg <- "leg" %in% together
    together_idx <- "idx" %in% together
    together <- TRUE

    # check `together_title`
    if (!is.null(together_title)) {
      together_title <- as.character(together_title)
      if (length(together_title) > 1) {
        warning("Using the first entry of `together_title`.\n")
        together_title <- together_title[1]
      }
    }
  } else {
    together <- together_leg <- together_idx <- FALSE
  }

  # File saving: `fname`
  comp_fname <- NULL
  legend_embed2 <- FALSE
  if (saving_file) {

    fname_use_names <- !together_idx && !is.null(xifti$meta$cifti$names)

    # Use default file name(s) if `fname==TRUE`.
    if (isTRUE(fname)) {
      if (together_idx) {
        fname <- "xifti_surf"
        comp_fname <- fname
      } else if (fname_use_names) {
        fname <- gsub(" ", "_", xifti$meta$cifti$names[idx], fixed=TRUE)
        if (length(fname) != length(unique(fname))) {
          warning(
            "Non-unique names in the `xifti` ",
            "(note spaces were replaced with underscores)... proceeding anyway. ",
            "If this is not intended, set `fname` to the exact unique file ",
            "name(s) you want to use for each `idx`.\n"
          )
        }
      } else {
        fname <- "xifti_surf"
      }
    } else {
      fname <- as.character(fname)
    }

    # `fname` if saving htmlwidget.
    if (any(grepl("\\.html$", fname)) || widget) {
      if (!requireNamespace("htmlwidgets", quietly = TRUE)) {
        stop(
          "Package \"htmlwidgets\" will be needed by `view_xifti_surface` to ",
          "write the widget to an html file. Please install it.\n"
        )
      }
      if (length(fname) > 1) {
        warning("Using first entry of `fname`, since only one html file is being written.\n")
        fname <- fname[1]
      }
      if (!grepl("\\.html$", fname)) {
        fname <- paste0(fname, ".html")[1]
      }

    # `fname` if saving png.
    } else {
      # Strip file extension.
      fname <- gsub("\\.pdf$", "", fname)
      fname <- gsub("\\.png$", "", fname)
      # Check length.
      if (!(length(fname) %in% c(1, length(idx)))) {
        warning("Using first entry of `fname` since its length is not 1, or the length of `idx`.\n")
        fname <- fname[1]
      }
      # Save `fname` to use for composite.
      if (together_idx && is.null(comp_fname)) {
        comp_fname <- fname
        if (length(comp_fname) > 1) {
          warning("Using the first entry of `fname` (since compositing, there's only one file to save).\n")
          comp_fname <- comp_fname[1]
        }
      }

      # Modify `fname`
      if (together) {
        legend_embed2 <- !isFALSE(legend_embed)
        legend_embed <- FALSE
      }
      if (together_idx) {
        fname <- paste0(tempfile(as.character(seq(length(idx)))), ".png")
        comp_fname <- paste0(comp_fname, ".png")
      } else {
        # Add suffix if multiple `idx`.
        if (length(fname) == 1 && length(idx) > 1) {
          fname_suffix <- match.arg(fname_suffix, c("names", "idx"))
          if (fname_suffix == "names" && fname_use_names) {
            fname <- paste0(fname, "_", xifti$meta$cifti$names[idx])
          } else {
            fname <- paste0(fname, "_", as.character(idx))
          }
        }
        # Add png file extension.
        fname <- paste0(fname, ".png")
      }

      # Check that `fname` are unique.
      if (length(fname) != length(unique(fname))) {
        warning(
          "Non-unique file names... proceeding anyway. ",
          "If this is not intended, set `fname` to the exact unique file ",
          "name(s) you want to use for each `idx`.\n"
        )
      }
    }

    # Check that `fname` directories exist.
    fname_dirs <- unique(dirname(fname))
    if (!all(dir.exists(fname_dirs))) {
      stop(
        "These directories for `fname` do not exist: ",
        paste0(fname_dirs[!dir.exists(fname_dirs)],
        collapse=" ")
      )
    }

    # `legend_fname`
    if (together_leg) {
      legend_fname <- paste0(tempfile(), ".png")
    } else if (!isFALSE(legend_fname)) {
      if (!(length(legend_fname) == 1)) {
        warning("Using first entry of `legend_fname`.\n")
        legend_fname <- legend_fname[1]
      }
      if (grepl("\\[fname\\]", legend_fname)) {
        legend_fname <- gsub(
          "\\[fname\\]",
          gsub("\\.png|\\.html", "", ifelse(together_idx, basename(comp_fname), basename(fname[1]))),
          basename(legend_fname)
        )
        legend_fname <- file.path(
          ifelse(together_idx, dirname(comp_fname), dirname(fname[1])), legend_fname
        )
      }
      if (!endsWith(legend_fname, ".png")) { legend_fname <- paste0(legend_fname, ".png") }
    }

    # Check that `legend_fname` directory exists.
    if (!isFALSE(legend_fname)) {
      if (!dir.exists(dirname(legend_fname))) {
        stop(
          "The directory for `legend_fname` does not exist: ",
          dirname(legend_fname)
        )
      }
    }
  } else {
    legend_fname <- FALSE
  }

  # Check `rmarkdown`
  if (widget && !requireNamespace("rmarkdown", quietly = TRUE)) {
    stop(paste(
      "Package \"rmarkdown\" will be needed by `view_xifti_surface` to",
      "display a widget. Please install it.\n"
    ))
  }

  # `xifti`, `surfL`, `surfR`
  stopifnot(is.xifti(xifti))
  x <- view_xifti_surface.surf_hemi(xifti, surfL, surfR, hemisphere)
  surfL <- x$surfL; surfR <- x$surfR; hemisphere <- x$hemisphere

  # `color_mode`
  if (is.null(color_mode)) { color_mode <- "auto" }
  if (color_mode == "auto") {
    if (!is.null(xifti$meta$cifti$intent) && xifti$meta$cifti$intent==3007) {
      color_mode <- "qualitative"
    }
    # Otherwise, set after call to view_xifti_surface.mesh_val
  } else {
    color_mode <- match.arg(color_mode, c("sequential", "qualitative", "diverging"))
  }

  # `zlim`, `colors` handled later

  # `hemisphere`
  hemisphere <- as.character(hemisphere)
  hemisphere <- unique(vapply(hemisphere, match.arg, "", c("left", "right", "both")))
  if ("both" %in% hemisphere) { hemisphere <- c("left", "right") }
  if (length(hemisphere) > 1) { hemisphere <- c("left", "right") } # left first

  # `view`
  if (is.null(view)) { view <- "both" }
  view <- as.character(view)
  view <- unique(vapply(view, match.arg, "", c("lateral", "medial", "both")))
  if ("both" %in% view) { view <- c("lateral", "medial") }
  if (length(view) > 1) { view <- c("lateral", "medial") } # lateral first

  # `title`
  use_title <- TRUE
  if (!is.null(title)) {
    if (length(title) == 1){
      title <- rep(title, length(idx))
    } else if (length(title) != length(idx)) {
      stop("Length of `title` must be 1 or the same as the length of `idx`.")
    }
    if (all(title == "")) { use_title <- FALSE }
  } else {
    if (length(idx)==1) { use_title <- FALSE }
  }

  # `slider_title`
  use_slider_title <- widget && length(idx)>1 && !is.null(slider_title)
  if (use_slider_title) {
    slider_title <- as.character(slider_title)[1]
    use_slider_title <- widget && (slider_title != "")
  }

  # `legend_ncol`, `digits`
  if (!is.null(legend_ncol)) { legend_ncol <- as.numeric(legend_ncol) }
  if (!is.null(digits)) { digits <- as.numeric(digits) }
  # handle `legend_embed` later

  # `cex.title`, `text_color`, "bg"
  if (!is.null(cex.title)) { cex.title <- as.numeric(cex.title) }
  text_color <- as.character(text_color)
  if (!is.null(bg)) { bg <- as.character(bg) }

  # `borders`, `alpha`, `edge_color`, `vertex_color`, `vertex_size`
  if (!is.null(borders)) {
    if (length(borders) > 1) { warning("Using first entry of `borders` only.\n") }
    borders <- borders[1]
    if (isFALSE(borders)) {
      borders <- NULL
    } else if (isTRUE(borders)) {
      borders <- "black"
    } else {
      borders <- as.character(borders)
    }
  }
  # `outline`, `outline_color`, `outline_width`
  if (isFALSE(outline)) { outline <- NULL }
  if (!is.null(outline)) {
    outline <- view_xifti_surface.outline_data(outline, xifti, idx)
    if (length(outline_color) > 1) { warning("Using first entry of `outline_color` only.\n") }
    outline_color <- as.character(outline_color[1])
    outline_width <- as.numeric(outline_width)
    if (!(length(outline_width) == 1 && !is.na(outline_width) && outline_width >= 1)) {
      stop("`outline_width` should be a single number, 1 or greater.")
    }
    outline_width <- round(outline_width)
  }
  alpha <- as.numeric(alpha)
  if (!is.null(edge_color)) { edge_color <- as.character(edge_color) }
  vertex_color <- if (is.null(vertex_color)) "black" else as.character(vertex_color)
  if (!is.null(vertex_size)) { vertex_size <- as.numeric(vertex_size) }

  # `width`, `height`, `zoom`
  # [TO DO]: Improve this?
  if (is.null(zoom)) {
    if (widget) {
      zoom <- .67
    } else if (web_render_active()) {
      # Webshot/WebGL render is tighter than native at same zoom; back off slightly.
      zoom <- .68
    } else {
      zoom <- .6
    }
  }
  if (!is.null(width)) { width <- as.numeric(width) }
  if (!is.null(height)) { height <- as.numeric(height) }

  # Former arguments that are now internal
  render_rgl <- TRUE # for debugging
  close_after_save <- TRUE # always close after saving
  widget_idx_warn <- TRUE # always warn if widget might take a while to load

  # ----------------------------------------------------------------------------
  # Get the data values and surface models, and construct the mesh. ------------
  # ----------------------------------------------------------------------------

  x <- view_xifti_surface.mesh_val(xifti, surfL, surfR, hemisphere, idx, material)
  mesh <- x$mesh; values <- x$values

  # Get the outline vertices of each hemisphere: a logical matrix with one
  #   column for each column of `outline`.
  if (!is.null(outline)) {
    for (h in c("left", "right")) {
      if (is.null(outline[[h]])) { next }
      if (!(h %in% hemisphere)) { outline[h] <- list(NULL); next }
      nV_h <- ncol(mesh[[h]]$vb)
      if (nrow(outline[[h]]) != nV_h) {
        stop(
          "The ", h, " cortex of `outline` has ", nrow(outline[[h]]),
          " vertices (including any medial wall), but the ", h,
          " surface has ", nV_h, "."
        )
      }
      faces_h <- t(mesh[[h]]$it)
      outline[[h]] <- apply(
        outline[[h]], 2, view_xifti_surface.outline_verts,
        faces=faces_h, width=outline_width
      )
    }
  }

  # Set `color_mode` if `"auto"`; set `colors` if `NULL`
  if (color_mode == "auto" || (color_mode!="qualitative" && is.null(colors))) {
    x <- view_xifti.color_mode(do.call(c, values), color_mode, colors, zlim)
    color_mode <- x$color_mode; colors <- x$colors
  }

  # Warn user if widget rendering may take a while.
  if (widget && !is.null(values)) {
    if (widget_idx_warn && length(idx) * max(vapply(values, length, 0)) > 200000) {
      warning(paste(
        "There are many brain meshes being drawn.",
        "The render time for the htmlwidget might be slow.\n"
      ))
    }
  }

  # ----------------------------------------------------------------------------
  # Get the palettes and vertex coloring. --------------------------------------
  # ----------------------------------------------------------------------------

  x <- view_xifti_surface.color(
    hemisphere, values, idx,
    colors, color_mode, zlim, digits,
    xifti$meta, surfL, surfR
  )
  pal_base <- x$pal_base; pal <- x$pal
  color_vals <- x$color_vals; unique_vals <- x$unique_vals
  any_colors <- !all(unlist(lapply(color_vals, dim)) == 1)

  # Return `rgl` input info instead of rendering mesh (for debugging).
  if (!render_rgl) {
    return(
      list(mesh=mesh, values=values, pal_base=pal_base, pal=pal, color_vals=color_vals)
    )
  }

  # ----------------------------------------------------------------------------
  # Get the colorbar/legend arguments. ----------------------------------------
  # ----------------------------------------------------------------------------

  use_cleg <- FALSE
  if (any_colors) {
    # Use color legend (except in the weird case).
    if (color_mode == "qualitative") {
      if (isTRUE(legend_embed) && !together_leg) {
        warning(
          "`legend_embed` is `TRUE` and `color_mode` is `'qualitative'`. ",
          "However, the color legend for qualitative data cannot be embedded. ",
          "Embedding a color bar that shows the colors in order, instead of the color legend. ",
          "To view the color legend separately (as recommended) set `legend_embed` to `FALSE`.\n"
        )
        colorbar_kwargs <- view_xifti.cbar(pal_base, pal, color_mode, text_color, digits, scientific=scientific)
      } else {
        colorbar_kwargs <- NULL
        legend_embed <- FALSE; use_cleg <- TRUE
        # Get the labels for the color legend list.
        if (is.null(xifti$meta$cifti$intent) || (xifti$meta$cifti$intent != "3007")) {
          if (!is.null(unique_vals)) {
            cleg_labs <- unique_vals
          } else {
            cleg_labs <- paste0("Label ", seq(nrow(pal_base)))
          }
        } else {
          # In the same order as `pal_base`: sorted by key.
          cleg_labs <- xifti$meta$cifti$labels[[idx[1]]]
          cleg_labs <- rownames(cleg_labs)[order(cleg_labs$Key)]
        }
        cleg_labs <- as.character(cleg_labs)
        cleg <- pal_base
        cleg$labels <- factor(cleg_labs, levels=unique(cleg_labs))
        if ((!legend_alllevels) && (is.null(unique_vals))) {
          # `color_vals` has the row of the palette for each vertex.
          cleg <- cleg[seq_len(nrow(cleg)) %in% unlist(color_vals),]
        }
        # Skip if there are too many legend labels, or only one label.
        if (nrow(cleg) < 1) {
          use_cleg <- FALSE
        } else if (nrow(cleg) > 200) {
          use_cleg <- FALSE
          if (isFALSE(fname) || !isFALSE(legend_fname)) {
            warning("Too many labels (> 200) for qualitative color legend. Not rendering it.\n")
          }
        } else {
          if (!requireNamespace("ggpubr", quietly = TRUE)) {
            use_cleg <- FALSE
            warning("Package \"ggpubr\" needed to make the color legend. Please install it. Skipping the color legend for now.\n")
          } else {
            # Get the color legend list dimensions.
            if (is.null(legend_ncol)) {
              legend_ncol <- max(1, floor(.8 * sqrt(nrow(cleg))))
            }
            colorlegend_nrow <- ceiling(nrow(cleg) / legend_ncol)
            cleg <- view_xifti.cleg(cleg, legend_ncol, text_color)
          }
        }
      }

    # Color bar
    } else {
      if (is.null(legend_embed)) { legend_embed <- TRUE }
      if (together_leg) { legend_embed <- FALSE }
      colorbar_kwargs <- view_xifti.cbar(pal_base, pal, color_mode, text_color, digits, scientific=scientific)
    }

  } else {
    if (isTRUE(legend_embed)) {
      warning(
        "`legend_embed` is `TRUE`, but there is no data. Setting to `FALSE`.\n"
      )
    }
    if (isTRUE(together_leg)) {
      warning(
        "`together` includes `\"leg\"`, but there is no data. Not adding a legend.\n"
      )
    }
    colorbar_kwargs <- NULL
    legend_embed <- together_leg <- FALSE
  }

  # ----------------------------------------------------------------------------
  # Set up the RGL window. -----------------------------------------------------
  # ----------------------------------------------------------------------------

  # Check width and height.
  brain_panels_nrow <- length(view)
  brain_panels_ncol <- length(hemisphere)

  all_panels_nrow <- brain_panels_nrow + 1*use_title + 1*legend_embed + 1*use_slider_title
  all_panels_ncol <- brain_panels_ncol

  if (is.null(width) || is.null(height)) {
    DEF_ASPECT_PER_BRAIN_PANEL <- c(10, 7) # aspect ratio
    def_aspect <- DEF_ASPECT_PER_BRAIN_PANEL * c(brain_panels_ncol, brain_panels_nrow)
    if (widget) { DEF_MAX_SIZE <- c(600, 700) } else { DEF_MAX_SIZE <- c(1500, 700) }

    if (is.null(width) & is.null(height)) {
      brain_panels_dims <- def_aspect*floor(min(DEF_MAX_SIZE/def_aspect))
    } else if (is.null(width)) {
      height <- round(height)
      brain_panels_dims <- c(floor(height*def_aspect[1]/def_aspect[2]), height)
    } else if (is.null(height)) {
      width <- round(width)
      brain_panels_dims <- c(width, floor(width*def_aspect[2]/def_aspect[1]))
    }
    brain_panels_dims <- as.integer(brain_panels_dims)
  } else {
    brain_panels_dims <- as.integer(round(c(width, height)))
  }

  together_scale <- brain_panels_dims[1]/300

  indiv_panel_width <- brain_panels_dims[1]/brain_panels_ncol
  indiv_panel_height <- brain_panels_dims[2]/brain_panels_nrow

  TITLE_AND_LEGEND_HEIGHT_RATIO <- 1/5 # formerly 1/6
  all_panels_width <- brain_panels_dims[1]
  # Add to height to account for title and slider title.
  all_panels_height <- brain_panels_dims[2] +
    (indiv_panel_height * TITLE_AND_LEGEND_HEIGHT_RATIO) * (all_panels_nrow - brain_panels_nrow)

  panels_rel_heights <- rep.int(1, brain_panels_nrow)
  if (use_title) { panels_rel_heights <- c(TITLE_AND_LEGEND_HEIGHT_RATIO, panels_rel_heights) }
  if (legend_embed) { panels_rel_heights <- c(panels_rel_heights, TITLE_AND_LEGEND_HEIGHT_RATIO) }
  if (use_slider_title) { panels_rel_heights <- c(panels_rel_heights, TITLE_AND_LEGEND_HEIGHT_RATIO) }

  rglIDs <- vector("list", length(idx))
  names(rglIDs) <- idx

  # For each idx...
  for (jj in seq_len(length(idx))) {
    this_idx <- idx[jj]

    # Open a new window at the start, as well as with each new image.
    if (jj == 1 || (saving_file && !widget)) {
      rgl::open3d()
      if (is.null(bg)) { bg <- "white" }
      rgl::bg3d(color=bg)
      stopifnot(is.numeric(shadows) && shadows>=0 && shadows<=1)
      if (shadows < 1) {
        more_light <- 1- shadows
        # Set maximum to 25% brightness.
        more_light <- more_light/4
        # Convert to a grayscale hex color.
        more_light <- round(more_light*255)
        more_light <- as.hexmode(more_light)
        more_light <- paste0("#", paste0(rep(more_light, 3), collapse=""))
        # Lights from top and bottom
        rgl::light3d(
          theta=0, phi=80,
          viewpoint.rel = TRUE,
          diffuse = more_light,
        )
        rgl::light3d(
          theta=0, phi=-80,
          viewpoint.rel = TRUE,
          diffuse = more_light,
        )
        # Lights from sides
        rgl::light3d(
          theta=80, phi=0,
          viewpoint.rel = TRUE,
          diffuse = more_light,
        )
        rgl::light3d(
          theta=-80, phi=0,
          viewpoint.rel = TRUE,
          diffuse = more_light,
        )
      }
      rgl::par3d(windowRect = 40 + c(0, 0, round(all_panels_width), round(all_panels_height)))
      # Wait for the window to be resized. (There is no window to wait for
      #   with the null device.)
      #   https://stackoverflow.com/questions/58546011/how-to-draw-to-the-full-window-in-rgl
      if (!rgl::rgl.useNULL()) { Sys.sleep(1) }
      if (use_title && length(hemisphere) > 1) {
        layout_matrix <- matrix(c(1, seq(all_panels_ncol*all_panels_nrow - 1)), nrow=all_panels_nrow, byrow=TRUE)
      } else {
        layout_matrix <- matrix(seq(all_panels_ncol*all_panels_nrow), nrow=all_panels_nrow, byrow=TRUE)
      }
      subscenes <- rgl::layout3d(
        layout_matrix,
        widths=rep.int(1, all_panels_ncol),
        heights=panels_rel_heights,
        parent = NA, sharedMouse = TRUE
      )
    }

    # Determine the panel layout.
    brain_panels <- as.character(t(outer(view, hemisphere, paste, sep="_"))) # by row
    n_brain_panels <- length(brain_panels)
    rglIDs[[jj]] <- vector("list", length=n_brain_panels+1)
    names(rglIDs[[jj]]) <- c(brain_panels, "title")

    # --------------------------------------------------------------------------
    # Draw title, brain, and color bar. ----------------------------------------
    # --------------------------------------------------------------------------

    # Make the title (if applicable).
    if (use_title) {
      names(subscenes)[subscenes == rgl::subsceneInfo()$id] <- "title"
      rglIDs[[jj]][["title"]] <- view_xifti_surface.draw_title(
        title[jj], xifti$meta, this_idx, cex.title, text_color, indiv_panel_width
      )

      rgl::next3d(current = NA, clear = FALSE, reuse = FALSE)
      # if(all_panels_ncol==2){
      #   rgl::next3d(current = NA, clear = FALSE, reuse = FALSE)
      # }
    }

    # Make the brain.
    for(ii in 1:n_brain_panels) {
      p <- brain_panels[ii]
      names(subscenes)[subscenes == rgl::subsceneInfo()$id] <- p

      # Get the hemisphere.
      if (grepl("left", p)) {
        h <- "left"; h2 <- "right"
      } else if (grepl("right", p)) {
        h <- "right"; h2 <- "left"
      } else {
        stop()
      }

      # Get the rotation.
      if (grepl("lateral", p)) {
        rot <- h
      } else if (grepl("medial", p)) {
        rot <- h2
      } else {
        rot <- "ID"
      }
      rot <- switch(rot,
        left = rbind( # Outer side of left surface toward viewer
          c( 0,-1, 0, 0),
          c( 0, 0, 1, 0),
          c(-1, 0, 0, 0),
          c( 0, 0, 0, 1)
        ),
        right = rbind( # Outer side of right surface toward viewer
          c( 0, 1, 0, 0),
          c( 0, 0, 1, 0),
          c( 1, 0, 0, 0),
          c( 0, 0, 0, 1)
        ),
        ID = diag(4)
      )

      # If the lateral view was already drawn, re-use that mesh.
      if ((length(view)==2 && grepl("medial", p))) {
        this_mesh <- rglIDs[[jj]][[gsub("medial", "lateral", p)]]
        rgl::addToSubscene3d(this_mesh$mesh_col)
        if (!is.null(this_mesh$mesh_vert)) { rgl::addToSubscene3d(this_mesh$mesh_vert) }
        if (!is.null(this_mesh$mesh_edge)) { rgl::addToSubscene3d(this_mesh$mesh_edge) }
        rglIDs[[jj]][[p]] <- this_mesh

      # Otherwise, draw the mesh.
      } else {
        # Get the color.
        if (any_colors) {
          mesh_color <- c(NA_color, as.character(pal$color))[color_vals[[h]][,jj] + 1]
        } else {
          mesh_color <- rep(NA_color, nrow(switch(h, left=surfL, right=surfR)$vertices))
        }
        # Draw border.
        if (!is.null(borders) && color_mode=="qualitative") {
          mesh_color[parc_borders(values[[h]][,jj], surf=t(mesh[[h]]$it))] <- borders
        }
        # Draw outline.
        if (!is.null(outline[[h]])) {
          mesh_color[outline[[h]][,min(jj, ncol(outline[[h]]))]] <- outline_color
        }
        # Draw the mesh.
        rglIDs[[jj]][[p]] <- view_xifti_surface.draw_mesh(
          mesh[[h]], mesh_color,
          alpha, vertex_color, vertex_size, edge_color, material
        )
      }

      rgl::view3d(userMatrix=rot, fov=0, zoom=zoom)
      rgl::next3d(current = NA, clear = FALSE, reuse = FALSE)
    }

    # Make (and save) the colorbar (if applicable).
    if (any_colors) {

      if (legend_embed) {
        if (jj == 1 || (saving_file && !widget)) {
          names(subscenes)[subscenes == rgl::subsceneInfo()$id] <- "legend"
          if (widget) {
            if (length(hemisphere)==1) {
              # [TO DO] Somehow fix colorbar stretching. Changing x doesn't work
              invisible()
            }
          }

          if (!requireNamespace("fields", quietly = TRUE)) {
            stop("Package \"fields\" needed to render the color bar for `view_xifti_surface`. Please install it.", call. = FALSE)
          }

          rgl::bgplot3d(
            # Warning: calling par(new=TRUE) with no plot
            # Error in par(old.par) :
            #   invalid value specified for graphical parameter "pin"
            try(suppressWarnings(do.call(fields::image.plot, colorbar_kwargs)), silent=TRUE),
            bg.color=bg,
            magnify = 1.2  # render colorbar texture at 1.2x viewport for sharpness
          )
        }

        rgl::next3d(current = NA, clear = FALSE, reuse = FALSE)
        if(all_panels_ncol==2){
          rgl::next3d(current = NA, clear = FALSE, reuse = FALSE)
        }

      } else {
        if (jj == 1) {
          if (use_cleg) {
            # Print the color legend, unless the plot is written to a file. Then
            #   the legend is written to `legend_fname`, or not made at all.
            if (isFALSE(fname)) { print(cleg) }
            if (!isFALSE(fname) && !isFALSE(legend_fname)) {
              cleg_h_per_row <- 1/3 #inches
              cleg_w_factor <- mean(nchar(cleg_labs)*1/4) + 3
              ggplot2::ggsave(
                filename = legend_fname, plot = cleg,
                height = (2 + colorlegend_nrow) * cleg_h_per_row, # add 2 for title
                width = (legend_ncol) * cleg_h_per_row * cleg_w_factor
              )
            }

          # (There is no color bar if the color legend was skipped. And it is
          #   not drawn if the plot is written to a file, but the legend isn't.)
          } else if (!is.null(colorbar_kwargs) && (isFALSE(fname) || !isFALSE(legend_fname))) {
            if (!requireNamespace("fields", quietly = TRUE)) {
              stop("Package \"fields\" needed to render the color bar for `view_xifti_surface`. Please install it.", call. = FALSE)
            }
            if (!isFALSE(fname) && !isFALSE(legend_fname)) {
              view_dev.open(devs, png(
                legend_fname, bg=bg,
                width=brain_panels_dims[1], height=ceiling(brain_panels_dims[1]*.4)
              ))
            } else {
              # Start a new page, to not draw over a plot on the active device.
              try(suppressWarnings(graphics::plot.new()), silent=TRUE)
            }
            colorbar_kwargs$smallplot <- c(.15, .85, .7, .9) # x1 x2 y1 y2
            # Make labels smaller (cex.axis) and lower to compensate (mgp)
            colorbar_kwargs$axis.args$cex.axis <- colorbar_kwargs$axis.args$cex.axis * together_scale * .85
            colorbar_kwargs$axis.args$mgp <- c(3,.5+together_scale,0)

            try(suppressWarnings(do.call(fields::image.plot, colorbar_kwargs)), silent=TRUE)
            if (!isFALSE(fname) && !isFALSE(legend_fname)) { if (close_after_save) { view_dev.close(devs) } }
          }
        }
      }
    }

    if (use_slider_title) {
      if (jj==1) {
        if (legend_embed && !is.null(colorbar_kwargs$smallplot)) {
          # Center the slider title beneath the embedded color bar, which is
          #   not centered in its panel. Text drawn with `rgl::text3d` can only
          #   be centered, so draw it as a 2D background instead.
          rglIDs[[jj]][["slider_title"]] <- view_xifti_surface.draw_title_2d(
            slider_title, mean(colorbar_kwargs$smallplot[c(1,2)]),
            cex.title, text_color, indiv_panel_width, bg
          )
        } else {
          rglIDs[[jj]][["slider_title"]] <- view_xifti_surface.draw_title(
            slider_title, xifti$meta, this_idx, cex.title, text_color, indiv_panel_width
          )
        }
      }
      rgl::next3d(current = NA, clear = FALSE, reuse = FALSE)
      if(all_panels_ncol==2){
        rgl::next3d(current = NA, clear = FALSE, reuse = FALSE)
      }
    }

    if (!widget && saving_file) {
      if (web_render_active()) {
        # Tahoe / headless web backend: webshot2 + Chrome rasterizes the scene.
        web_snapshot(fname[jj])
      } else {
        rgl::rgl.snapshot(fname[jj])
      }
      rgl::close3d()
    }
  }

  names(subscenes)[is.na(names(subscenes))] <- "Empty"

  fname_all <- fname
  if (!isFALSE(legend_fname) && !legend_embed) {
    # The legend is not written if it was skipped (e.g. too many labels).
    if (use_cleg || (any_colors && !is.null(colorbar_kwargs))) {
      fname_all <- c(fname, legend_fname)
    }
  }

  if (widget) {

    titleIDs <- titleScenes <- NULL
    leftIDs <- leftScenes <- rightIDs <- rightScenes <- NULL
    controls <- vector("list", 0)

    if (use_title) {
      titleIDs <- lapply(rglIDs, `[[`, "title")
      titleIDs <- unlist(titleIDs)
      if (length(unique(titleIDs)) > 1) {
        titleScenes <- as.integer(subscenes[names(subscenes)=="title"])
        titleControl <- rgl::subsetControl(1, subsets=titleIDs, subscenes=titleScenes)
        controls <- c(controls, list(titleControl))
      }
    }

    if ("left" %in% hemisphere) {
      leftIDs <- lapply(rglIDs, function(x){unique( lapply(x[grepl("left", names(x))], unlist) )})
      leftIDs <- unlist(leftIDs)
      leftScenes <- as.integer(subscenes[grepl("left", names(subscenes))])
      leftControl <- rgl::subsetControl(1, subsets=leftIDs, subscenes=leftScenes)
      controls <- c(controls, list(leftControl))
    }

    if ("right" %in% hemisphere) {
      rightIDs <- lapply(rglIDs, function(x){unique( lapply(x[grepl("right", names(x))], unlist) )})
      rightIDs <- unlist(rightIDs)
      rightScenes <- as.integer(subscenes[grepl("right", names(subscenes))])
      rightControl <- rgl::subsetControl(1, subsets=rightIDs, subscenes=rightScenes)
      controls <- c(controls, list(rightControl))
    }

    # Explicit pixel dims override sizingPolicy fill in htmlwidgets, so pass
    # NULL when we want the widget to track its container (Viewer / browser).
    knitting <- isTRUE(getOption("knitr.in.progress"))
    play_height <- 40 # `rgl::playwidget` default
    if (saving_file) {
      out <- rgl::rglwidget(
        height=round(all_panels_height/1.1),
        width=round(all_panels_width/1.1)
      )
    } else if (knitting) {
      # In a knitted document the widget (and the slider's container) gets a
      # fixed pixel size from the chunk options. Use the chunk's `fig.width`
      # and derive the height from the plot's natural aspect ratio, so the
      # brain, title and legend are not stretched and nothing overflows.
      knit_width <- knitr::opts_current$get("fig.width")
      knit_dpi <- knitr::opts_current$get("dpi")
      if (is.null(knit_width)) { knit_width <- 7 }
      if (is.null(knit_dpi)) { knit_dpi <- 96 }
      knit_width <- round(knit_width * knit_dpi)
      knit_height <- round(knit_width * all_panels_height / all_panels_width)
      out <- rgl::rglwidget(width=knit_width, height=knit_height)
    } else {
      out <- rgl::rglwidget(width=NULL, height=NULL)
      out$sizingPolicy <- htmlwidgets::sizingPolicy(
        defaultWidth = "100%",
        viewer.fill = TRUE,
        browser.fill = TRUE,
        padding = 0
      )
      # Lock natural aspect ratio so legend + brain scale together without
      # distortion. Scope the rule to this widget, not every rgl widget.
      out <- htmlwidgets::prependContent(out, htmltools::tags$style(sprintf(
        "#%s { aspect-ratio: %d / %d !important; height: auto !important; }",
        out$elementId, all_panels_width, all_panels_height
      )))
    }
    if (length(idx) > 1) {
      out <- rgl::playwidget(
        out, start=0, stop=length(idx)-1, interval=1,
        components="Slider", controls, height=play_height
      )
      if (knitting && !saving_file) {
        # The slider is combined with the plot in a container that would
        # otherwise take the chunk's `fig.width` x `fig.height`.
        out$width <- knit_width
        out$height <- knit_height + play_height
      }
    }
    rgl::close3d()
  }

  # Does this ever happen?
  if (!file.exists(as.character(legend_fname))) { legend_fname <- NULL }
  # Compositing `together`
  if (together_idx) {
    if (is.null(together_ncol)) {
      together_ncol <- ceiling(sqrt(length(idx)))
    }
    together_nrow <- ceiling(length(idx)/together_ncol)
    comp_width <- all_panels_width * together_ncol
    comp_height <- all_panels_height * together_nrow
    title_height <- .2/together_nrow
    leg_height <- .3/together_nrow
    comp_height_mult <- 1
    if (together_leg || !use_cleg) { comp_height_mult <- comp_height_mult + leg_height }
    if (!is.null(together_title)) { comp_height_mult <- comp_height_mult + title_height }
    view_dev.open(devs, png(comp_fname, bg=bg, width=comp_width, height=comp_height * comp_height_mult))
    fname_all <- comp_fname
    if ((!legend_embed2) || (!together_leg && use_cleg)) {
      fname_all <- c(fname_all, legend_fname)
      legend_fname <- NULL
    }
    view_comp(
      fname, ncol=together_ncol,
      legend=legend_fname, legend_height=leg_height,
      title=together_title, title_height=title_height,
      title_fsize=1.5 * together_scale
    )
    view_dev.close(devs)
    if (!together_leg && !use_cleg && legend_embed2 && (!is.null(legend_fname))) {
      tfile <- paste0(tempfile(), ".png")
      file.copy(legend_fname, tfile, overwrite=TRUE)
      file.remove(legend_fname)
    }
    if (!together_leg && use_cleg && !legend_embed && (!is.null(legend_fname))) {
      tfile <- paste0(tempfile(), ".png")
      file.copy(legend_fname, tfile, overwrite=TRUE)
      file.remove(legend_fname)
    }
    # comp_fname <- crop_image(comp_fname)
  } else if (together_leg) {
    for (ff in seq(length(fname))) {
      tfile <- tempfile()
      view_dev.open(devs, png(tfile, bg=bg, width=all_panels_width, height=floor(all_panels_height*1.3)))
      view_comp(fname[ff], legend=legend_fname)
      view_dev.close(devs)
      file.copy(tfile, fname[ff], overwrite=TRUE)
      file.remove(tfile)
    }
    fname_all <- fname
  }


  # Return values.
  if (widget) {
    if (saving_file) {
      htmlwidgets::saveWidget(out, fname, background=bg, title="ciftiTools surface plot")
      return(invisible(fname))
    } else {
      return(out)
    }
  } else if (saving_file) {
    return(invisible(fname_all))
  } else {
    return(invisible(rglIDs))
  }
}

#' @rdname view_xifti_surface
#' @export
view_cifti_surface <- function(
  xifti=NULL, surfL=NULL, surfR=NULL,
  color_mode="auto", zlim=NULL, colors=NULL,
  idx=NULL, hemisphere=NULL,
  together=NULL, together_ncol=NULL, together_title=NULL,
  view=c("both", "lateral", "medial"), widget=NULL,
  title=NULL, slider_title="Index",
  fname=FALSE, fname_suffix=c("names", "idx"), legend_fname="[fname]_legend",
  legend_ncol=NULL, legend_alllevels=FALSE, legend_embed=NULL,
  digits=NULL, scientific=NA,
  cex.title=NULL, text_color="black", bg=NULL,
  NA_color="white", borders=FALSE,
  outline=NULL, outline_color="black", outline_width=1,
  alpha=1.0,
  edge_color=NULL, vertex_color=NULL, vertex_size=0,
  material=NULL, shadows=1,
  width=NULL, height=NULL, zoom=NULL){

  view_xifti_surface(
    xifti=xifti, surfL=surfL, surfR=surfR,
    color_mode=color_mode, zlim=zlim, colors=colors,
    idx=idx, hemisphere=hemisphere,
    together=together, together_ncol=together_ncol, together_title=together_title,
    view=view, widget=widget,
    title=title, slider_title=slider_title,
    fname=fname, fname_suffix=fname_suffix, legend_fname=legend_fname,
    legend_ncol=legend_ncol, legend_alllevels=legend_alllevels, legend_embed=legend_embed,
    digits=digits, scientific=scientific,
    cex.title=cex.title, text_color=text_color, bg=bg,
    NA_color=NA_color, borders=borders,
    outline=outline, outline_color=outline_color, outline_width=outline_width,
    alpha=alpha,
    edge_color=edge_color, vertex_color=vertex_color, vertex_size=vertex_size,
    material=material, shadows=shadows,
    width=width, height=height, zoom=zoom
  )
}

#' @rdname view_xifti_surface
#' @export
viewCIfTI_surface <- function(
  xifti=NULL, surfL=NULL, surfR=NULL,
  color_mode="auto", zlim=NULL, colors=NULL,
  idx=NULL, hemisphere=NULL,
  together=NULL, together_ncol=NULL, together_title=NULL,
  view=c("both", "lateral", "medial"), widget=NULL,
  title=NULL, slider_title="Index",
  fname=FALSE, fname_suffix=c("names", "idx"), legend_fname="[fname]_legend",
  legend_ncol=NULL, legend_alllevels=FALSE, legend_embed=NULL,
  digits=NULL, scientific=NA,
  cex.title=NULL, text_color="black", bg=NULL,
  NA_color="white", borders=FALSE,
  outline=NULL, outline_color="black", outline_width=1,
  alpha=1.0,
  edge_color=NULL, vertex_color=NULL, vertex_size=0,
  material=NULL, shadows=1,
  width=NULL, height=NULL, zoom=NULL){

  view_xifti_surface(
    xifti=xifti, surfL=surfL, surfR=surfR,
    color_mode=color_mode, zlim=zlim, colors=colors,
    idx=idx, hemisphere=hemisphere,
    together=together, together_ncol=together_ncol, together_title=together_title,
    view=view, widget=widget,
    title=title, slider_title=slider_title,
    fname=fname, fname_suffix=fname_suffix, legend_fname=legend_fname,
    legend_ncol=legend_ncol, legend_alllevels=legend_alllevels, legend_embed=legend_embed,
    digits=digits, scientific=scientific,
    cex.title=cex.title, text_color=text_color, bg=bg,
    NA_color=NA_color, borders=borders,
    outline=outline, outline_color=outline_color, outline_width=outline_width,
    alpha=alpha,
    edge_color=edge_color, vertex_color=vertex_color, vertex_size=vertex_size,
    material=material, shadows=shadows,
    width=width, height=height, zoom=zoom
  )
}

#' @rdname view_xifti_surface
#' @export
viewcii_surface <- function(
  xifti=NULL, surfL=NULL, surfR=NULL,
  color_mode="auto", zlim=NULL, colors=NULL,
  idx=NULL, hemisphere=NULL,
  together=NULL, together_ncol=NULL, together_title=NULL,
  view=c("both", "lateral", "medial"), widget=NULL,
  title=NULL, slider_title="Index",
  fname=FALSE, fname_suffix=c("names", "idx"), legend_fname="[fname]_legend",
  legend_ncol=NULL, legend_alllevels=FALSE, legend_embed=NULL,
  digits=NULL, scientific=NA,
  cex.title=NULL, text_color="black", bg=NULL,
  NA_color="white", borders=FALSE,
  outline=NULL, outline_color="black", outline_width=1,
  alpha=1.0,
  edge_color=NULL, vertex_color=NULL, vertex_size=0,
  material=NULL, shadows=1,
  width=NULL, height=NULL, zoom=NULL){

  view_xifti_surface(
    xifti=xifti, surfL=surfL, surfR=surfR,
    color_mode=color_mode, zlim=zlim, colors=colors,
    idx=idx, hemisphere=hemisphere,
    together=together, together_ncol=together_ncol, together_title=together_title,
    view=view, widget=widget,
    title=title, slider_title=slider_title,
    fname=fname, fname_suffix=fname_suffix, legend_fname=legend_fname,
    legend_ncol=legend_ncol, legend_alllevels=legend_alllevels, legend_embed=legend_embed,
    digits=digits, scientific=scientific,
    cex.title=cex.title, text_color=text_color, bg=bg,
    NA_color=NA_color, borders=borders,
    outline=outline, outline_color=outline_color, outline_width=outline_width,
    alpha=alpha,
    edge_color=edge_color, vertex_color=vertex_color, vertex_size=vertex_size,
    material=material, shadows=shadows,
    width=width, height=height, zoom=zoom
  )
}
