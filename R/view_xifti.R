#' Ensure `together` has a file to write to
#'
#' `together` composites per-idx snapshots into one image, so it requires
#'  `saving_file = TRUE` (widget = FALSE downstream). When the caller didn't
#'  provide `fname`, generate a temp path and message where the composite
#'  will be written. Called from both `view_xifti()` and
#'  `view_xifti_surface()` so the auto-fname behavior is defined once.
#'
#' @param together The `together` arg (character or `NULL`).
#' @param fname The `fname` arg (character path, `TRUE`, `FALSE`, or `NULL`).
#'
#' @return `fname` unchanged if `together` is `NULL`; otherwise a character
#'  path guaranteed to satisfy the file-save code path.
#'
#' @keywords internal
resolve_together_fname <- function(together, fname) {
  if (!is.null(together) && (is.null(fname) || isFALSE(fname))) {
    fname <- tempfile(fileext = ".png")
    message(
      "`together` requires saving files. Composite will be written to: ",
      fname
    )
  }
  fname
}

#' Get title for \code{view_xifti_surface} or \code{view_xifti_volume}
#'
#' Determine the title(s) for the cortical surface or subcortical volume plot,
#'  if it was not provided by the user.
#'
#' @param xifti_meta \code{xifti$meta}
#' @param idx The index
#'
#' @return The title text
#'
#' @keywords internal
#'
view_xifti.title <- function(xifti_meta, idx){

  intent <- xifti_meta$cifti$intent

  if (is.null(intent)) {
    if (!is.null(xifti_meta$cifti$names) && length(xifti_meta$cifti$names)>=idx) {
      title <- xifti_meta$cifti$names[idx]
    } else {
      title <- ""
    }

  } else if (intent == 3002) {
    title <- paste("Index", idx)
    if (!any(vapply(xifti_meta$cifti[c("time_start", "time_step", "time_unit")], is.null, FALSE))) {
      title <- paste0(
        title, " (",
        xifti_meta$cifti$time_start+xifti_meta$cifti$time_step*(idx-1),
        " ", xifti_meta$cifti$time_unit, "s)"
      )
    }

  } else if (intent == 3006) {
    if (!is.null(xifti_meta$cifti$names) && length(xifti_meta$cifti$names)>=idx) {
      title <- xifti_meta$cifti$names[idx]
    } else {
      title <- ""
    }

  } else if (intent == 3007) {
    if (!is.null(xifti_meta$cifti$labels) && length(xifti_meta$cifti$labels)>=idx) {
      title <- names(xifti_meta$cifti$labels)[idx]
    } else {
      title <- ""
    }
  }

  title
}

#' Sign of the data for \code{view_xifti}
#'
#' Determine if the data to plot are mostly positive, mostly negative, or both,
#'  based on the 5th and 95th percentiles. If both percentiles are zero, as for
#'  sparse or thresholded data, the data range is used instead.
#'
#' @param values The data values
#' @param digits Round the percentiles and range to this many significant
#'  digits first. Default: \code{NULL} (do not round).
#'
#' @return \code{"pos"}, \code{"neg"}, or \code{"both"}
#'
#' @importFrom stats quantile
#' @keywords internal
#'
view_xifti.data_sign <- function(values, digits=NULL) {
  values <- as.vector(values)
  lims <- c(
    quantile(values, c(.05, .95), na.rm=TRUE, names=FALSE),
    range(values, na.rm=TRUE)
  )
  if (!is.null(digits)) { lims <- signif(lims, digits) }
  neg <- lims[1] < 0
  pos <- lims[2] > 0
  # Both percentiles are zero: use the data range.
  if (!neg && !pos) {
    neg <- lims[3] < 0
    pos <- lims[4] > 0
  }
  if (neg && pos) { "both" } else if (neg) { "neg" } else { "pos" }
}

#' Automatic color mode and colors for \code{view_xifti}
#'
#' Determine the color mode and the default colors for
#'  \code{\link{view_xifti_surface}} and \code{\link{view_xifti_volume}} based
#'  on the data, if they were not provided by the user.
#'
#' @param values The data values, across all the brain structures and columns
#'  being plotted.
#' @param color_mode \code{"auto"}, \code{"sequential"}, \code{"qualitative"},
#'  or \code{"diverging"}.
#' @param colors,zlim See \code{\link{view_xifti_surface}}.
#'
#' @return A list with entries \code{"color_mode"} and \code{"colors"}.
#'
#' @keywords internal
#'
view_xifti.color_mode <- function(values, color_mode, colors, zlim) {
  no_data <- is.null(values) || all(is.na(values))

  if (color_mode == "auto") {
    if (length(zlim) == 3 || no_data) {
      color_mode <- "diverging"
    } else if (length(zlim) == 2) {
      color_mode <- ifelse(prod(zlim) >= 0, "sequential", "diverging")
    }
  }

  if (no_data) {
    if (is.null(colors) && color_mode != "qualitative") { colors <- "ROY_BIG_BL" }

  } else if (color_mode == "auto" || (is.null(colors) && color_mode != "qualitative")) {
    data_sign <- view_xifti.data_sign(values)
    if (color_mode == "sequential") {
      colors <- ifelse(data_sign == "pos", "ROY_BIG_BL_pos", "ROY_BIG_BL_neg")
    }
    if (color_mode == "auto") {
      color_mode <- ifelse(data_sign == "both", "diverging", "sequential")
    }
    if (is.null(colors)) {
      colors <- switch(data_sign,
        both = "ROY_BIG_BL", pos = "ROY_BIG_BL_pos", neg = "ROY_BIG_BL_neg"
      )
    }
  }

  list(color_mode=color_mode, colors=colors)
}

#' Automatic color limits for \code{view_xifti}
#'
#' Determine the color limits for \code{\link{view_xifti_surface}} and
#'  \code{\link{view_xifti_volume}} based on the data, if \code{zlim} was not
#'  provided by the user: from zero to the 95th percentile for positive data,
#'  from the 5th percentile to zero for negative data, and symmetric around
#'  zero otherwise. If both percentiles are zero, as for sparse or thresholded
#'  data, the data limits are used instead. A message reports the result.
#'
#' @param values The data values, across all the brain structures and columns
#'  being plotted. Not all \code{NA}.
#' @param color_mode \code{"sequential"} or \code{"diverging"}.
#' @param digits The number of significant digits to round to. \code{NULL}
#'  (default) will use 3.
#'
#' @return The color limits: length three (minimum, zero, maximum) for
#'  diverging data of both signs, and length two otherwise.
#'
#' @importFrom stats quantile
#' @keywords internal
#'
view_xifti.zlim <- function(values, color_mode, digits=NULL) {
  values <- as.vector(values)
  signif_digits <- if (is.null(digits)) { 3 } else { digits }

  DATA_MIN <- signif(min(values, na.rm=TRUE), signif_digits)
  DATA_MAX <- signif(max(values, na.rm=TRUE), signif_digits)
  pctile_05 <- signif(quantile(values, .05, na.rm=TRUE, names=FALSE), signif_digits)
  pctile_95 <- signif(quantile(values, .95, na.rm=TRUE, names=FALSE), signif_digits)

  # If both percentiles are zero, use the data limits.
  if (pctile_05 == 0 && pctile_95 == 0) {
    pctile_05 <- DATA_MIN
    pctile_95 <- DATA_MAX
  }

  if (pctile_05 >= 0) {
    zlim <- c(0, pctile_95)
  } else if (pctile_95 <= 0) {
    zlim <- c(pctile_05, 0)
  } else {
    pctile_max <- max(abs(c(pctile_05, pctile_95)))
    if (color_mode=="diverging") {
      zlim <- c(-pctile_max, 0, pctile_max)
    } else {
      zlim <- c(-pctile_max, pctile_max)
    }
  }

  message(
    "`zlim` not provided: using color range ",
    as.character(min(zlim)), " - ", as.character(max(zlim)), " ",
    "(data limits: ", as.character(DATA_MIN), " - ",
    as.character(DATA_MAX), ")."
  )

  zlim
}

#' Make the colorbar for \code{view_xifti_surface}
#'
#' See \code{\link{view_xifti_surface}} for details.
#'
#' @param pal_base Base palette
#' @param pal Full palette
#' @param color_mode See \code{\link{view_xifti_surface}}
#' @param text_color Color of text
#' @param digits,scientific See \code{\link{view_xifti_surface}}
#'
#' @return A list of keyword arguments to \code{\link[fields]{image.plot}}
#'
#' @keywords internal
#'
view_xifti.cbar <- function(pal_base, pal, color_mode, text_color, digits, scientific=NA) {

  colorbar_breaks <- c(
    pal_base$value[1],
    pal$value[1:(length(pal$value)-1)] + diff(pal$value)/2,
    pal$value[length(pal$value)]
  )
  colorbar_breaks <- unique(colorbar_breaks)

  colorbar_labs <- switch(color_mode,
    sequential=c(
      pal_base$value[1],
      pal_base$value[nrow(pal_base)]
    ),
    qualitative=if (nrow(pal_base) <= 20) {
      seq_len(nrow(pal_base))
    } else {
      # Too many colors to label each one.
      x <- unique(round(pretty(seq_len(nrow(pal_base)), 10)))
      x[x >= 1 & x <= nrow(pal_base)]
    },
    diverging=c(
      pal_base$value[1],
      pal_base$value[as.integer(ceiling(nrow(pal_base)/2))],
      pal_base$value[nrow(pal_base)]
    )
  )

  if (length(colorbar_breaks) == 1) {
    colorbar_kwargs <- list(
      legend.only=TRUE,
      zlim=c(1,2),
      col=rep(pal$color[1], 2),
      breaks=c(0, 1, 2),
      axis.args=list(at=1, labels=colorbar_breaks)
    )
  } else {
    colorbar_kwargs <- list(
      legend.only = TRUE,
      zlim = range(pal$value),
      col = as.character(pal$color),
      breaks=colorbar_breaks,
      #legend.lab=colorbar_label,
      axis.args=list(
        cex.axis=1.7, # size of labels (numeric limits)
        at=colorbar_labs,
        col=text_color, col.ticks=text_color, col.axis=text_color,
        labels=format(colorbar_labs, digits=digits, scientific=scientific)
      )
    )
  }

  colorbar_kwargs <- c(colorbar_kwargs,
    list(
      horizontal=TRUE, # horizontal legend
      legend.cex=2, # not sure what this does?
      #legend.shrink=.5, # half the width of the legend #override by smallplot
      #legend.width=1.67, # height of colorbar #override by smallplot
      legend.line=5, # height of lines between labels and colorbar
      #legend.mar=4, # legend margin #override by smallplot
      smallplot=c(.15, .5, .65, 1) # x1 x2 y1 y2
    )
  )
}

#' Draw color legend for qualitative mode
#'
#' See \code{\link{view_xifti_surface}} for details.
#'
#' @param pal_base Base palette + labels for each row
#' @param leg_ncol Number of columns in legend.
#' @param text_color Color of text
#' @param scale Scale of the text and points. Default: \code{1}.
#' @param title_sub Use "Labels (subcortex)" instead of "Labels" as the legend
#'  title? Default: \code{FALSE}.
#'
#' @return A color legend from ggplot2
#'
#' @keywords internal
#'
view_xifti.cleg <- function(pal_base, leg_ncol, text_color, scale=1, title_sub=FALSE){

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package \"ggplot2\" needed to make the color legend. Please install it.", call. = FALSE)
  }

  if (!requireNamespace("ggpubr", quietly = TRUE)) {
    stop("Package \"ggpubr\" needed to make the color legend. Please install it.", call. = FALSE)
  }

  point_size <- 5 * scale
  legend_title_size <- 1.5 * scale
  legend_text_size <- 1.2 * scale
  if (is.null(leg_ncol)) { leg_ncol <- floor(sqrt(nrow(pal_base))) }

  colors2 <- pal_base$color; names(colors2) <- pal_base$labels

  value <- NULL
  plt <- ggplot2::ggplot(data=pal_base, ggplot2::aes(x=value, y=value, fill=labels)) +
    ggplot2::geom_point(size=point_size, shape=22, color="black") + ggplot2::theme_bw() +
    ggplot2::scale_fill_manual(values=colors2, name=ifelse(title_sub, "Labels (subcortex)", "Labels")) +
    ggplot2::guides(fill=ggplot2::guide_legend(label.theme=ggplot2::element_text(color=text_color), ncol=leg_ncol)) +
    ggplot2::theme(legend.title=ggplot2::element_text(
      size=ggplot2::rel(legend_title_size)),
      legend.text=ggplot2::element_text(color=text_color, size=ggplot2::rel(legend_text_size))
    )
  # Extracting the legend opens a graphics device if none is open, which
  #   would leave a "Rplots.pdf" file in a non-interactive session.
  if (is.null(grDevices::dev.list())) {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add=TRUE)
  }
  ggpubr::as_ggplot(ggpubr::get_legend(plt))
}

#' Keep track of the graphics devices opened by a view function
#'
#' The view functions open graphics devices to write image files. These
#'  functions let them close the devices which they opened, and only those,
#'  even if there is an error. The other open devices (e.g. those opened by the
#'  user) are left alone, and the device which was active remains active.
#'
#' Use \code{devs <- view_dev.start()} followed by
#'  \code{on.exit(view_dev.end(devs), add=TRUE)} at the start of the view
#'  function. Open each device with \code{view_dev.open(devs, png(...))}, and
#'  close the device which was opened last with \code{view_dev.close(devs)}.
#'
#' @param devs The environment from \code{view_dev.start}.
#' @param expr A call that opens a graphics device, e.g. \code{png(fname)}.
#'
#' @return \code{view_dev.start} returns an environment which keeps track of
#'  the devices. The other functions return \code{NULL}, invisibly.
#'
#' @keywords internal
#'
view_dev.start <- function() {
  devs <- new.env(parent=emptyenv())
  # The device which is active now.
  devs$active <- grDevices::dev.cur()
  # The devices which were opened, and the device which was active before each.
  devs$own <- devs$before <- NULL
  devs
}

#' @rdname view_dev.start
#' @keywords internal
view_dev.open <- function(devs, expr) {
  before <- grDevices::dev.cur()
  force(expr)
  devs$own <- c(devs$own, grDevices::dev.cur())
  devs$before <- c(devs$before, before)
  invisible(NULL)
}

#' @rdname view_dev.start
#' @keywords internal
view_dev.close <- function(devs) {
  n_own <- length(devs$own)
  if (n_own < 1) { return(invisible(NULL)) }
  own <- devs$own[n_own]; before <- devs$before[n_own]
  devs$own <- devs$own[-n_own]; devs$before <- devs$before[-n_own]
  if (own %in% grDevices::dev.list()) { grDevices::dev.off(own) }
  # `dev.off` makes the next device active, not the one which was active.
  view_dev.set(before)
  invisible(NULL)
}

#' @rdname view_dev.start
#' @keywords internal
view_dev.end <- function(devs) {
  # Close the devices which are still open, e.g. if there was an error.
  while (length(devs$own) > 0) { view_dev.close(devs) }
  view_dev.set(devs$active)
  invisible(NULL)
}

# Make the device `which` active, if it is (still) open.
view_dev.set <- function(which) {
  if (which %in% grDevices::dev.list() && which != grDevices::dev.cur()) {
    grDevices::dev.set(which)
  }
  invisible(NULL)
}

#' View a \code{"xifti"} object
#'
#' Displays the data in a \code{"xifti"} object using \code{\link{view_xifti_surface}}
#'  and/or \code{\link{view_xifti_volume}}. Compared to calling these two
#'  functions separately on the same data, this function may be more convenient
#'  since the automatic choice of color mode and limits is determined across
#'  the entire data and shared between the two plots. Also, if writing files
#'  the subcortical plots will not overwrite the cortical plots.
#'
#' @inheritParams xifti_Param
#' @param what \code{"surface"}, \code{"volume"}, or \code{"both"}. \code{NULL}
#'  will infer based on the contents of the \code{"xifti"}: if there is data,
#'  plot the surface cortex data and the volumetric subcortical data, whichever
#'  are present (\code{"both"} if both are). If there is no data, plot the
#'  surface geometry if present, and do nothing otherwise.
#' @param ... Additional arguments to pass to either view function.
#'
#' @return The return value of \code{view_xifti_surface} or
#'  \code{view_xifti_volume}. If both were called, a list of the two return
#'  values named \code{"surface"} and \code{"volume"}. \code{NULL} if there was
#'  nothing to plot.
#'
#' @family common
#' @family visualizing
#' @export
#'
view_xifti <- function(xifti, what=NULL, ...) {
  stopifnot(is.xifti(xifti))

  has_left <- !is.null(xifti$data$cortex_left)
  has_right <- !is.null(xifti$data$cortex_right)
  has_sub <- !is.null(xifti$data$subcort)
  has_surfL <- !is.null(xifti$surf$cortex_left)
  has_surfR <- !is.null(xifti$surf$cortex_right)

  out <- list(surface = NULL, volume = NULL)

  if (is.null(what)) {
    if ((has_left | has_right) & has_sub) {
      what <- "both"
    } else if (has_left | has_right) {
      what <- "surface"
    } else if (has_sub) {
      what <- "volume"
    } else if (has_surfL | has_surfR) {
      what <- "surface"
    } else {
      message("Nothing to plot: the `xifti` is empty.")
      return(NULL)
    }
  } else {
    what <- match.arg(what, c("surface", "volume", "both"))
    if (what == "both" || what == "surface") {
      if (!any(c(has_left, has_right, has_surfL, has_surfR))) {
        stop("No cortical data nor surface geometry are present in the `xifti`, so the surface cannot be plotted.")
      }
    }
    if (what == "both" || what == "volume") {
      if (!has_sub) {
        stop("No subcortical data are present in the `xifti`, so the volume cannnot be plotted.")
      }
    }
  }

  args <- list(...)

  args[["fname"]] <- resolve_together_fname(args[["together"]], args[["fname"]])

  # Mirror the web-render force in view_xifti_surface - tech debt: this should be handled in a more centralized way, but for now this is the only place that needs it.
  if (web_render_active() && (is.null(args[["fname"]]) || isFALSE(args[["fname"]]))) {
    args$widget <- TRUE
  }

  vxs <- function(
    xifti, args, color_mode, zlim, colors,
    fname, fname_sub,
    structural_img, structural_img_colors, plane, convention, n_slices, slices,
    ypos.title, xpos.title, orientation_labels, crop,
    ...
    ) {
    view_xifti_surface(
      xifti, color_mode=args$color_mode, zlim=args$zlim, colors=args$colors,
      fname=args[["fname"]], ...
    )
  }
  vxv <- function(
    xifti, args, color_mode, zlim, colors,
    fname, fname_sub,
    legend_fname,
    surfL, surfR, hemisphere, view, slider_title, NA_color, borders,
    outline, outline_color, outline_width, alpha,
    edge_color, vertex_color, vertex_size, material, shadows, zoom,
    ...
    ) {
    view_xifti_volume(
      xifti, color_mode=args$color_mode, zlim=args$zlim, colors=args$colors,
      fname=args[["fname"]], fname_sub=args[["fname_sub"]],
      legend_fname=args$legend_fname,
      ...
    )
  }

  if (length(args$widget) > 1) {
    args$widget <- as.logical(args$widget[[1]])
  }

  # If `both`, show cortex only if making a widget, and do not write out overlapping
  # file names. ----------------------------------------------------------------
  if (is.null(args[["fname_sub"]])) { args[["fname_sub"]] <- FALSE }
  if (what == "both") {
    if (isTRUE(args$widget)) {
      warning(
        "Only one widget can be made at a time. ",
        "Plotting the cortex only. ",
        "Use a separate command to display the subcortex.\n"
      )
      args$widget <- TRUE
      what <- "surface"
    } else if (length(args$idx) > 1 && (isFALSE(args[["fname"]]) || is.null(args[["fname"]]))) {
      warning(
        "A widget is needed to display more than one column for the cortex. ",
        "But, only one widget can be made at a time. ",
        "Plotting the cortex only. ",
        "Use a separate command to display the subcortex.\n"
      )
      args$widget <- TRUE
      what <- "surface"
    }
    args[["fname_sub"]] <- TRUE
  } else if (what == "surface") {
    if (length(args$idx) > 1 && (isFALSE(args[["fname"]]) || is.null(args[["fname"]]))) {
      args$widget <- TRUE
    }
  }

  # If `both`, use the same zlim, colors, and color_mode -----------------------
  made_same <- FALSE
  if (what == "both") {

    if (is.null(args$idx)) { args$idx <- 1 }
    args$idx <- as.numeric(args$idx)

    stopifnot(all(args$idx > 0) && all(args$idx <= ncol(xifti)))

    if (is.null(args$color_mode)) { args$color_mode <- "auto" }
    if (args$color_mode == "auto") {
      if (!is.null(xifti$meta$cifti$intent) && xifti$meta$cifti$intent==3007) {
        args$color_mode <- "qualitative"
      }
      # Otherwise, set after call to view_xifti_surface.mesh_val
    } else {
      args$color_mode <- match.arg(args$color_mode, c("sequential", "qualitative", "diverging"))
    }

    values <- as.vector(as.matrix(xifti)[,args$idx])

    if (!is.null(values)) {

      # Determine `color_mode` and `colors`
      if (args$color_mode == "auto" || (args$color_mode!="qualitative" && is.null(args$colors))) {
        x <- view_xifti.color_mode(values, args$color_mode, args$colors, args$zlim)
        args$color_mode <- x$color_mode
        if (!is.null(x$colors)) { args$colors <- x$colors }
      }

      # Determine `zlim`, unless qualitative or there is no data.
      if (args$color_mode != "qualitative" && is.null(args$zlim) && !all(is.na(values))) {
        args$zlim <- view_xifti.zlim(values, args$color_mode, args$digits)
      }
    }
  }
  # ----------------------------------------------------------------------------

  if (what == "both" | what == "surface") {
    out$surface <- vxs(xifti, args, ...)
  }
  if (what == "both" | what == "volume") {
    args2 <- args
    write_dummy_legend <- what == "both" && args2$color_mode != "qualitative" && isFALSE(args2$legend_embed)
    if (write_dummy_legend) {
      dummy_legend_fname <- tempfile(fileext=".png")
      args2$legend_fname <- dummy_legend_fname
    } else if (!("legend_fname" %in% names(args2))) {
      args2$legend_fname <- "[fname]_legend"
    }
    out$volume <- vxv(xifti, args2, ...)
    if (write_dummy_legend) {
      out$volume <- out$volume[!(out$volume == dummy_legend_fname)]
    }
  }

  out <- switch(what,
    both = out,
    surface = out$surface,
    volume = out$volume
  )

  if (isTRUE(args$widget)) {
    return(out)
  } else {
    return(invisible(out))
  }
}

#' S3 method: use \code{view_xifti} to plot a \code{"xifti"} object
#'
#' @inheritParams x_Param_xifti
#' @param ... Additional arguments to \code{\link{view_xifti}}.
#'
#' @return The return value of \code{\link{view_xifti}}.
#'
#' @method plot xifti
#'
#' @export
#'
plot.xifti <- function(x, ...){
  view_xifti(x, ...)
}

#' @rdname view_xifti
#' @export
view_cifti <- function(xifti, ...){
  view_xifti(xifti, ...)
}

#' @rdname view_xifti
#' @export
viewCIfTI <- function(xifti, ...){
  view_xifti(xifti, ...)
}

#' @rdname view_xifti
#' @export
viewcii <- function(xifti, ...){
  view_xifti(xifti, ...)
}
