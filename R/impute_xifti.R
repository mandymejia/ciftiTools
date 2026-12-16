#' Impute \code{"xifti"} data
#'
#' Impute locations using the values of neighboring locations.
#'
#' Cortex vertices will be imputed using the five or six other vertices which
#'  share a face. The surface geometry must be present in the \code{"xifti"}.
#'
#' Subcortex voxels will be imputed using the six immediate neighbors (ignoring
#'  any out-of-mask location): above, below, left, right, forward, and back.
#'
#' By default, these neighbors are used whichever subcortical structure they
#'  belong to, so a value can be imputed from a different structure than its
#'  own: for example, a left thalamus voxel from left caudate voxels, or from
#'  the voxels of the other hemisphere along the midline. Set
#'  \code{subcortical_merged=FALSE} to only impute a voxel from the voxels with
#'  the same subcortical label (\code{xifti$meta$subcort$labels}). This is
#'  worth using when the structures should be kept distinct: for example when
#'  their values differ in scale or meaning, when the data will be summarized
#'  or analyzed separately for each structure, or to match
#'  \code{\link{smooth_cifti}}, which by default does not smooth across the
#'  subcortical structure boundaries either. The cost is that there are fewer
#'  values to impute from, and that a voxel which cannot be reached from any
#'  value in its own structure, even through other voxels being imputed, is
#'  not imputed (see \code{subcortical_merged}).
#'
#' The cortex is not affected by \code{subcortical_merged}. Each hemisphere is
#'  imputed using its own surface, so values are never imputed from the other
#'  hemisphere, or from the subcortex; and medial wall vertices are never used
#'  to impute from, nor imputed.
#'
#' Note that during imputation, locations in \code{mask}, as well as the medial
#'  wall for the cortex, are temporarily set to \code{NA}.
#'
#' Note that handling of \code{NA} values and the mask differs slightly
#'  between the cortex and subcortex. \code{layerwise_FUN} like \code{mean} will behave
#'  similarly, but functions which change depending on the amount of neighbor
#'  locations with \code{NA} values may differ.
#'  \code{layerwise_FUN} should handle \code{NA} values accordingly.
#'  For most use cases, it will make sense to pass \code{na.rm=TRUE} to
#'  \code{...} if \code{layerwise_FUN} is a summary function like \code{mean}.
#'
#' @param xifti A \code{"xifti"} object. The corresponding surface must be
#'  included for each cortex with data. \code{\link{add_surf}} can be used to
#'  add HCP fs_LR surfaces.
#' @param mask A logical vector whose length matches the number of rows in
#'  \code{xifti}, indicating which locations in \code{xifti} to impute.
#'  (Locations that are \code{TRUE} will be imputed.)
#'
#'  If \code{NULL} (default), will impute every \code{NA} or \code{NaN} value
#'  in \code{xifti}, separately for each column. (If a location is \code{NA} or
#'  \code{NaN} in only some columns, it is only imputed in those columns: the
#'  other values at the same location are left alone.) The
#'  \code{NA} and \code{NaN} values will be replaced with numeric values
#'  (except in the case of any voxels with no immediate neighbors).
#'
#'  On the other hand, if \code{mask} is provided, the \code{NA} and \code{NaN}
#'  values originally in \code{xifti}, and not in \code{mask}, will be left
#'  alone. Only locations in \code{mask} will be imputed.
#'
#'  Can also be a matrix to impute different locations for different columns.
#' @param method The imputation method, applied to both the cortex and subcortex.
#'  \code{"laplacian"} (default) solves a sparse linear system (harmonic
#'  interpolation) to impute all masked locations simultaneously, whereas
#'  \code{"layerwise"} iteratively fills in boundary vertices/voxels one layer
#'  at a time using \code{layerwise_FUN} applied to neighboring values.
#'
#'  For high-resolution cortex data or the subcortex, the Laplacian method may
#'  run out of memory, in which case the layerwise method is an alternative.
#' @param layerwise_FUN The function to use to impute the values if
#'  \code{method=="layerwise"}. It should accept a vector of numeric values
#'  (the values of neighboring locations) and return a single numeric value (the
#'  value to assign). Default: \code{mean(..., na.rm=TRUE)}. Not used if
#'  \code{method="laplacian"}.
#' @param smooth Smooth the imputed values? Smoothing will be calculated using
#'  the original and imputed data together, but only at imputed locations will
#'  the data be replaced with the smoothed values. If \code{NULL} (default),
#'  smooth if \code{method=="layerwise"} and not if \code{method=="laplacian"},
#'  which already produces very smooth results.
#' @param smooth_args List of arguments to \code{\link{smooth_cifti}}. Ignored
#'  if \code{!smooth}. \code{x} and \code{cifti_target_fname} should not be
#'  provided: \code{x} will be set to \code{xifti}, and \code{cifti_target_fname}
#'  will remain \code{NULL}.
#' @param subcortical_merged Impute across subcortical structure boundaries?
#'  Default: \code{TRUE}, in which case a voxel is imputed using its neighbors
#'  from any subcortical structure. This has always been the behavior of
#'  \code{impute_xifti}.
#'
#'  If \code{FALSE}, a voxel is only imputed using its neighbors in the same
#'  subcortical structure, i.e. with the same label in
#'  \code{xifti$meta$subcort$labels}. (The left and right parts of a structure
#'  have different labels.) This applies to both methods. A voxel being imputed
#'  which is not connected to any voxel with a value in its own structure,
#'  directly or through other voxels being imputed in that structure, is not
#'  imputed from the other structures instead. As for a voxel without any
#'  neighbors, it will be \code{NaN} for \code{method="laplacian"}, and
#'  \code{layerwise_FUN} applied to an empty vector for
#'  \code{method="layerwise"}, which is also \code{NaN} for the default
#'  \code{layerwise_FUN}.
#'
#'  The cortex is not affected by this argument. Neither is the smoothing, if
#'  \code{smooth}: use the \code{subcortical_merged} entry of
#'  \code{smooth_args} for that. (By default, the smoothing is not across
#'  the subcortical structure boundaries. Smoothing across them is not
#'  advised if \code{subcortical_merged=FALSE} here: the smoothed values would
#'  mix the structures again, and a voxel which could not be imputed can make
#'  the smoothed values of the imputed voxels around it missing too, including
#'  those in other structures.)
#' @param ... Additional arguments to \code{layerwise_FUN}.
#'
#' @return The input \code{xifti} with imputed data values.
#'
#' @family manipulating xifti
#'
#' @export
impute_xifti <- function(
  xifti, mask=NULL, method=c("laplacian", "layerwise"),
  layerwise_FUN=function(x){mean(x, na.rm=TRUE)},
  smooth=NULL, smooth_args=NULL,
  subcortical_merged=TRUE,
  ...) {

  stopifnot(is.xifti(xifti))
  if (!is.null(xifti$meta$cifti$intent) && xifti$meta$cifti$intent==3007) {
    warning("`impute_xifti` is being applied to a `xifti` with label data.")
  }

  method <- match.arg(method)

  if (method == "laplacian") {
    if (!requireNamespace("Matrix", quietly = TRUE)) {
      stop("Package \"Matrix\" needed for Laplacian imputation. Please install or set `method` to `'layerwise'` instead.")
    }
  }

  if (is.null(smooth)) { smooth <- method=="layerwise" }
  stopifnot(isTRUE(smooth) || isFALSE(smooth))
  stopifnot(isTRUE(subcortical_merged) || isFALSE(subcortical_merged))

  nR <- nrow(xifti)
  nC <- ncol(xifti)

  # Make `mask`: `nR` x `nC` of locations to impute.
  if (is.null(mask)) {
    keep_NA <- FALSE
    mask <- is.na(as.matrix(xifti))
  } else {
    keep_NA <- TRUE
    stopifnot(is.logical(mask[]))
    if (is.matrix(mask)) {
      stopifnot(all(dim(mask) == dim(xifti)))
    } else {
      stopifnot(is.vector(mask))
      if (length(mask) != nR) {
        stop("The length of `mask` should match the number of rows in `xifti`.")
      }
      mask <- matrix(rep(mask, nC), ncol=nC)
    }
    # Get `which_NA`: for each brain structure, the locations of `NA` values
    #   that are not in `mask`.
    xdat <- is.na(as.matrix(xifti)) & (!mask)
    xdat[] <- as.numeric(xdat) # just to be nice to `newdata_xifti`
    xifti2 <- newdata_xifti(xifti, xdat)
    which_NA <- lapply(xifti2$data, function(x){which(x>0)})
    rm(xdat, xifti2)
  }

  if (smooth && !is.null(smooth_args)) {
    stopifnot(is.list(smooth_args))
    stopifnot(!("cifti_target_fname" %in% names(smooth_args)))
  }

  # Split `mask` by brain structure. -------------------------------------------
  mask_bs <- list(
    cortex_left = NULL,
    cortex_right = NULL,
    subcort = NULL
  )
  mask2 <- mask
  for (bs in c("cortex_left", "cortex_right", "subcort")) {
    if (!is.null(xifti$data[[bs]])) {
      mask_bs[[bs]] <- mask2[seq(nrow(xifti$data[[bs]])),,drop=FALSE]
      mask2 <- mask2[-seq(nrow(xifti$data[[bs]])),,drop=FALSE]
    }
  }

  mask_no_mwall <- mask # used if smoothing

  # Handle medial wall. --------------------------------------------------------
  # Keep the original metadata to restore later.
  labels_og <- xifti$meta$cifti$labels
  mwall_meta_og <- xifti$meta$cortex$medial_wall_mask

  mwall_og <- list(left=NULL, right=NULL)
  if (!is.null(xifti$data$cortex_left) || !is.null(xifti$data$cortex_right)) {
    mwall_og <- xifti$meta$cortex$medial_wall_mask
    if (!is.null(xifti$data$cortex_left) && is.null(mwall_og$left)) {
      mwall_og$left <- rep(TRUE, nrow(xifti$data$cortex_left))
    }
    if (!is.null(xifti$data$cortex_right) && is.null(mwall_og$right)) {
      mwall_og$right <- rep(TRUE, nrow(xifti$data$cortex_right))
    }
    # Unapply the medial wall mask to the input mask.
    mwall_vec <- as.logical(do.call(c, mwall_og))
    mask2c <- matrix(FALSE, nrow=length(mwall_vec), ncol=nC)
    mask2c[mwall_vec,] <- rbind(mask_bs$cortex_left, mask_bs$cortex_right)
    mask <- rbind(mask2c, mask_bs$subcort)
    rm(mwall_vec, mask2c)
    # Set mwall values to `NA` for now.
    xifti <- move_from_mwall(xifti)
  }

  # Split mask by brain structure again, after medial wall insertion.
  mask2 <- mask
  for (bs in c("cortex_left", "cortex_right", "subcort")) {
    if (!is.null(xifti$data[[bs]])) {
      mask_bs[[bs]] <- mask2[seq(nrow(xifti$data[[bs]])),,drop=FALSE]
      mask2 <- mask2[-seq(nrow(xifti$data[[bs]])),,drop=FALSE]
    }
  }

  # Cortex. ------------------------------------------------------------------
  for (hemi in c("left", "right")) {
    c_hemi <- paste0("cortex_", hemi)
    if (is.null(xifti$data[[c_hemi]])) { next }
    if (!any(mask_bs[[c_hemi]])) { next }
    if (is.null(xifti$surf[[c_hemi]])) {
      stop("The ", hemi, " surface is needed for imputing ", hemi , " cortex data.")
    }

    dat_now <- xifti$data[[c_hemi]]
    mask_now <- mask_bs[[c_hemi]]

    ## Impute loop (layerwise). ------------------------------------------------
    if (method == "layerwise") {
      for (cc in seq(nC)) {
        dat_cc <- dat_now[,cc]
        mask_cc <- mask_now[,cc]
        for (rr in seq(nR)) { # really a while(TRUE) but I figured this is safer.
          ### Precomputes same for each volume. ----------------------------------
          # `i_mask`: verts to impute bordering at least one vert not being imputed
          i_mask <- boundary_mask_surf(
            xifti$surf[[c_hemi]]$faces,
            (!mask_cc) & (mwall_og[[hemi]]),
            1
          ) & (mwall_og[[hemi]]) & mask_cc
          if (sum(i_mask) < 1) { break }
          # `j_mask`: non-imputing verts bordering at least one vert being imputed
          j_mask <- boundary_mask_surf(xifti$surf[[c_hemi]]$faces, mask_cc, 1) & mwall_og[[hemi]] & !mask_cc
          # `v_adj`: adjacency matrix between `i_mask` and `j_mask`
          v_adj <- vert_adjacency(xifti$surf[[c_hemi]]$faces, i_mask, j_mask)
          stopifnot(all(rowSums(v_adj) > 0))

          ### Calculate. ---------------------------------------------------------
          # `v_vals`: for each vert to impute, the values from which to impute.
          #   All vertices in `v_vals` should have at least one value, but there may
          #   be `NA` vals from the medial wall or if the original data was `NA`.
          j_idx <- which(j_mask)
          v_vals <- lapply(
            seq_len(nrow(v_adj)), function(ii){ dat_cc[j_idx[v_adj[ii,]]] }
          )
          # `v_impv`: The imputed values.
          v_impv <- lapply(v_vals, layerwise_FUN, ...)
          v_impv <- do.call(rbind, v_impv)

          ### Update. ----------------------------------------------------------
          # Check which vertices now have a value. (The others only border
          #   vertices without a value. They may be imputed in a later layer.)
          has_changed <- !is.na(as.vector(v_impv))

          # Set imputed values.
          dat_cc[i_mask] <- v_impv

          # Check for change.
          if (!any(has_changed)) { break }

          # Remove updated verts from mask of verts to impute.
          mask_cc[i_mask][has_changed] <- FALSE
        }
        xifti$data[[c_hemi]][,cc] <- dat_cc
      }

    ## Impute, Laplacian. ----------------------------------------------------
    } else {
      ### Begin: written by Claude! ------------------------------------------
      # Build sparse adjacency matrix from surface faces.
      faces <- xifti$surf[[c_hemi]]$faces
      nV <- nrow(xifti$surf[[c_hemi]]$vertices)
      edges <- rbind(faces[, c(1,2)], faces[, c(2,3)], faces[, c(1,3)])
      edges <- rbind(edges, edges[, c(2,1)]) # make symmetric.
      edges <- unique(edges)
      A <- Matrix::sparseMatrix(i=edges[,1], j=edges[,2], x=1, dims=c(nV, nV))

      # Impute among the vertices which are not in the medial wall.
      idx_valid <- which(mwall_og[[hemi]])
      xifti$data[[c_hemi]][idx_valid,] <- impute_laplacian(
        A[idx_valid, idx_valid, drop=FALSE],
        dat_now[idx_valid,,drop=FALSE],
        mask_now[idx_valid,,drop=FALSE]
      )
    }

    rm(dat_now)
    ### End: written by Claude! ----------------------------------------------
  }

  # Subcortex. ---------------------------------------------------------------
  if (!is.null(xifti$data$subcort) && any(mask_bs$subcort)) {

    ## Precomputes. ----------------------------------------------------------
    # Get the six neighbors for each voxel.
    sdim <- dim(xifti$meta$subcort$mask)
    # Get the index of each voxel in both vector and array form.
    # `ind_arr2vox` converts from the latter to the former.
    ind_arr2vox <- function(arr) {
      oob <- arr[1,] < 1 | arr[1,] > sdim[1] | arr[2,] < 1 | arr[2,] > sdim[2] | arr[3,] < 1 | arr[3,] > sdim[3]
      out <- arr[1,] + (arr[2,]-1)*sdim[1] + (arr[3,]-1)*sdim[2]*sdim[1]
      out[oob] <- NA
      out
    }
    ind_arr <- t(which(xifti$meta$subcort$mask, arr.ind=TRUE))
    ind_vox <- which(xifti$meta$subcort$mask)
    stopifnot(all(ind_arr2vox(ind_arr) == ind_vox)) # check
    # Jitter each voxel's array location by one step each direction (six total)
    #   and match to the vector location index. `NA`: out-of-bounds of the mask.
    ind_nbr <- cbind(
      match(ind_arr2vox(ind_arr+c(-1,0,0)), ind_vox, NA),
      match(ind_arr2vox(ind_arr+c(1,0,0)), ind_vox, NA),
      match(ind_arr2vox(ind_arr+c(0,-1,0)), ind_vox, NA),
      match(ind_arr2vox(ind_arr+c(0,1,0)), ind_vox, NA),
      match(ind_arr2vox(ind_arr+c(0,0,-1)), ind_vox, NA),
      match(ind_arr2vox(ind_arr+c(0,0,1)), ind_vox, NA)
    )

    # If not imputing across structure boundaries, treat the neighbors in a
    #   different structure like the out-of-mask neighbors.
    if (!subcortical_merged) {
      slabs <- as.integer(xifti$meta$subcort$labels)
      ind_nbr[which(matrix(slabs[ind_nbr], nrow=nrow(ind_nbr)) != slabs)] <- NA
    }

    dat_now <- xifti$data$subcort
    mask_now <- mask_bs$subcort

    ## Impute loop (layerwise). ----------------------------------------------
    if (method == "layerwise") {
      imp_vox <- function(vals_now, mask_imp) {
        vals_nbr <- matrix(vals_now[ind_nbr], nrow=nrow(ind_nbr))
        mimp_nbr <- matrix(mask_imp[ind_nbr], nrow=nrow(ind_nbr))
        mimp_nbr[is.na(mimp_nbr)] <- FALSE
        # `z`: vector of new imputed values.
        z <- rep(NA, sum(mask_imp))
        for (rr in seq_len(sum(mask_imp))) {
          rm <- which(mask_imp)[rr]
          valid_vox <- !is.na(ind_nbr[rm,]) & !mimp_nbr[rm,] # rm out-of-mask and is-being-imputed
          z[rr] <- layerwise_FUN(vals_nbr[rm,][valid_vox], ...)
        }
        z
      }

      for (cc in seq(nC)) {
        dat_cc <- dat_now[,cc]
        mask_cc <- mask_now[,cc]
        for (rr in seq(nR)) { # really a while loop
          if (!any(mask_cc)) { break }
          v_impv <- imp_vox(dat_cc, mask_cc)
          # Check which voxels now have a value. (The others only border
          #   voxels without a value. They may be imputed in a later layer.)
          has_changed <- !is.na(v_impv)
          dat_cc[mask_cc] <- v_impv
          if (!any(has_changed)) { break }
          mask_cc[mask_cc][has_changed] <- FALSE
        }
        dat_now[,cc] <- dat_cc
      }

    ## Impute (Laplacian). ---------------------------------------------------
    } else {
      ### Begin: written by Claude! ------------------------------------------
      nV <- length(ind_vox)
      # Build sparse adjacency matrix from ind_nbr (ignoring out-of-mask NAs).
      row_idx <- rep(seq(nV), times=6)
      col_idx <- as.vector(ind_nbr)
      keep    <- !is.na(col_idx)
      A <- Matrix::sparseMatrix(
        i=row_idx[keep], j=col_idx[keep], x=1,
        dims=c(nV, nV)
      )
      dat_now <- impute_laplacian(A, dat_now, mask_now)

      ### End: written by Claude! --------------------------------------------
    }

    xifti$data$subcort <- dat_now
    rm(dat_now)
  }

  # Edit cortical results, if applicable. --------------------------------------
  for (hemi in c("left", "right")) {
    c_hemi <- paste0("cortex_", hemi)
    if (is.null(xifti$data[[c_hemi]])) { next }

    # Put the medial wall back.
    if (!is.null(mwall_og[[hemi]])) {
      xifti$data[[c_hemi]] <- xifti$data[[c_hemi]][mwall_og[[hemi]],,drop=FALSE]
      xifti$meta$cortex$medial_wall_mask[hemi] <- list(mwall_meta_og[[hemi]])
    }

    # Put original `NA` values back if applicable.
    if (keep_NA) {
      xifti$data[[c_hemi]][which_NA[[c_hemi]]] <- NA
    }
  }

  if (!is.null(xifti$data$subcort)) {
    # Put original `NA` values back if applicable.
    if (keep_NA) {
      xifti$data$subcort[which_NA$subcort] <- NA
    }
  }

  # Put the original label tables back.
  if (!is.null(labels_og)) { xifti$meta$cifti$labels <- labels_og }


  # Smooth, if applicable. -----------------------------------------------------
  if (smooth) {
    # Do smoothing.
    xifti_sm <- do.call(smooth_xifti, c(list(x=xifti), smooth_args))
    # Only replace imputed locations.
    xifti_out_mat <- as.matrix(xifti)
    xifti_out_mat[mask_no_mwall] <- as.matrix(xifti_sm)[mask_no_mwall]
    xifti <- newdata_xifti(xifti, xifti_out_mat)
  }

  xifti
}

#' Laplacian imputation
#'
#' Impute values by solving the discrete Laplace equation, so that each imputed
#'  value is the mean of the values at the neighboring locations.
#'
#' Locations which are not being imputed and which have \code{NA} values are
#'  not used to impute from. Locations being imputed which are not connected,
#'  directly or through other locations being imputed, to any location with a
#'  value will be \code{NaN}.
#'
#' @param A The \eqn{V \times V} sparse, symmetric adjacency matrix of the
#'  locations.
#' @param dat The \eqn{V \times T} numeric data matrix.
#' @param mask A \eqn{V \times T} logical matrix indicating the values to
#'  impute.
#'
#' @return \code{dat} with the values in \code{mask} imputed.
#'
#' @keywords internal
impute_laplacian <- function(A, dat, mask) {
  nC <- ncol(dat)

  # The system to solve depends on which locations are being imputed, and
  #   which have a value. Solve it once for all columns with the same pattern.
  col_pattern <- vapply(seq_len(nC), function(cc){
    paste(c(which(mask[,cc]), "|", which(is.na(dat[,cc]) & !mask[,cc])), collapse=",")
  }, "")

  for (pp in unique(col_pattern)) {
    cols <- which(col_pattern == pp)
    idx_imp <- which(mask[,cols[1]])
    if (length(idx_imp) == 0) { next }
    idx_val <- which(!mask[,cols[1]] & !is.na(dat[,cols[1]]))

    A_uu <- A[idx_imp, idx_imp, drop=FALSE]
    A_uk <- A[idx_imp, idx_val, drop=FALSE]
    n_val <- Matrix::rowSums(A_uk)

    # Which locations to impute are connected to a location with a value?
    reach <- n_val > 0
    repeat {
      reach_new <- reach | (as.vector(A_uu %*% as.numeric(reach)) > 0)
      if (all(reach_new == reach)) { break }
      reach <- reach_new
    }

    # Return `NaN` instead of `0` if there's no values to impute from.
    dat[idx_imp[!reach], cols] <- NaN

    if (any(reach)) {
      deg <- (n_val + Matrix::rowSums(A_uu))[reach]
      LHS <- Matrix::Diagonal(x=deg) - A_uu[reach, reach, drop=FALSE]
      RHS <- A_uk[reach,,drop=FALSE] %*% dat[idx_val, cols, drop=FALSE]
      dat[idx_imp[reach], cols] <- as.matrix(Matrix::solve(LHS, RHS))
    }
  }

  dat
}
