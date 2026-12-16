#' Summarize a \code{"surf"} object
#'
#' Summary method for class "surf"
#'
#' @param object Object of class "surf".
#'  See \code{\link{is.surf}} and \code{\link{make_surf}}.
#' @param ... further arguments passed to or from other methods.
#'
#' @export
#'
#' @method summary surf
summary.surf <- function(object, ...) {
  out <- list(
    vertices = nrow(object$vertices),
    faces = nrow(object$faces),
    hemisphere = object$hemisphere
  )
  class(out) <- "summary.surf"
  return(out)
}

#' @rdname summary.surf
#' @export
#'
#' @param x Object of class "surf".
#'
#' @method print summary.surf
#'
print.summary.surf <- function(x, ...) {
  cat("Vertices:   ", x$vertices, "\n")
  cat("Faces:      ", x$faces, "\n")
  if (!is.null(x$hemisphere)) { cat("Hemisphere: ", x$hemisphere, "\n") }
}

#' @rdname summary.surf
#' @export
#'
#' @method print surf
#'
print.surf <- function(x, ...) {
  print.summary.surf(summary(x))
}

#' Distance from mask on surface
#'
#' Identify the vertices within \code{boundary_width} edges of a vertex in the
#'  input mask on a triangular mesh. Returns the number of edges a vertex is
#'  away from the closest mask vertex.
#'
#' @inheritParams faces_Param
#' @inheritParams mask_Param_vertices
#' @param boundary_width A positive integer representing the width of the
#'  boundary to compute. The furthest vertices from the input mask will be this
#'  number of edges away from the closest vertex in the input mask. Default:
#'  \code{10}.
#'
#' @return A length-V numeric vector. Each entry corresponds to the vertex
#'  with the same index. For vertices within the boundary, the value will be the
#'  number of vertices away from the closest vertex in the input mask.
#'  Vertices inside the input mask but at the edge of it (i.e. the vertices
#'  that define the boundary) will have value 0. Then, all other vertices will
#'  have value -1.
#'
#' @keywords internal
dist_from_mask_surf <- function(faces, mask, boundary_width=10){
  s <- ncol(faces)
  v <- length(mask)
  # For quads, dist_from_mask_surf() would count opposite vertices on a face as
  #   adjacent--that's probably not desired.
  stopifnot(s == 3)

  stopifnot(boundary_width > 0)

  verts_mask <- which(mask)
  b_layers <- rep(-1, v)
  for (ii in seq(1, boundary_width)) {
    # Identify vertices that share a face with in-mask vertices, or vertices
    #   in lower layers. Those faces occupy the next boundary layer.
    ## Vertices inside the mask, or a lower layer
    vert_maskorlower <- unique(c(verts_mask, which(b_layers > 0)))
    ## The number of "in-mask or lower-layer" vertices in each face
    face_n_maskorlower <- rowSums(matrix(faces %in% vert_maskorlower, ncol=s))
    ## Faces with a mix of "in-mask or lower-layer" vertices, and new vertices
    faces_adj_mask <- face_n_maskorlower > 0 & face_n_maskorlower < s
    if (!any(faces_adj_mask)) { break }
    ## Vertices in faces with a mix
    verts_adj <- unique(as.vector(faces[faces_adj_mask,]))

    ## For the first layer, in-mask vertices that are part of a mixed face
    ##  are "layer 0"
    if (ii == 1) {
      b_layers[verts_adj[verts_adj %in% which(mask)]] <- 0
    }

    ## The new vertices that are part of the mixed faces make up this layer.
    verts_adj <- verts_adj[!(verts_adj %in% vert_maskorlower)]
    b_layers[verts_adj] <- ii
  }

  b_layers
}

#' Boundary region of a mask
#'
#' Identify the vertices within \code{boundary_width} edges of a vertex in the
#'  input mask on a triangular mesh. Returns a logical indicating if a vertex
#'  is within \code{boundary_width} edges of the mask.
#'
#' @inheritParams faces_Param
#' @inheritParams mask_Param_vertices
#' @param boundary_width A positive integer representing the width of the
#'  boundary to compute. The furthest vertices from the input mask will be this
#'  number of edges away from the closest vertex in the input mask. Default:
#'  \code{10}.
#'
#' @return A length-V logical vector. Each entry corresponds to the vertex
#'  with the same index. The value is true if a vertex is within
#'  \code{boundary_width} edges of a vertex in the mask, but is not within the
#'  mask itself.
#'
#' @family surface-related
#' @export
boundary_mask_surf <- function(faces, mask, boundary_width=10){
  b_layers <- dist_from_mask_surf(
    faces=faces, mask=mask, boundary_width=boundary_width
  )

  b_layers > 0
}

#' Vertex Adjacency Matrix
#'
#' Make adjacency matrix between two sets of vertices on the same mesh.
#'
#' @inheritParams faces_Param
#' @param v1,v2 The first and second set of vertices. These are logical vectors
#'  with one entry per vertex indicating the vertices in each set.
#'  If \code{v2} is \code{NULL} (default), set \code{v2} to \code{v1}. Can
#'  alternatively be a vector of integers corresponding to vertex indices.
#'
#' @return Adjacency matrix
#'
#' @keywords internal
vert_adjacency <- function(faces, v1, v2=NULL){
  v_all <- unique(as.vector(faces))
  # Arguments.
  if (is.logical(v1)) { v1 <- which(v1) }
  #v1 <- sort(unique(v1))
  stopifnot(all(v1 %in% v_all))
  if (is.null(v2)) {
    v2 <- v1
  } else {
    if (is.logical(v2)) { v2 <- which(v2) }
    #v2 <- sort(unique(v2))
    stopifnot(all(v2 %in% v_all))
  }

  # Check each pair of vertices in each face.
  adj <- matrix(FALSE, nrow=length(v1), ncol=length(v2))
  for (ii in 1:3) {
    for (jj in 1:3) {
      if (ii == jj) { next }
      # Mark adjacency between (v1, v2) pairs sharing a face.
      row_match <- (faces[,ii] %in% v1) & (faces[,jj] %in% v2)
      v_pairs <- faces[row_match, c(ii,jj)]
      if (sum(row_match)==1) { v_pairs <- matrix(v_pairs, ncol=2) }
      v_pairs[,1] <- match(v_pairs[,1], v1)
      v_pairs[,2] <- match(v_pairs[,2], v2)
      adj[v_pairs] <- TRUE
    }
  }

  # Add "v" to row/colnames to not confuse with numeric index.
  rownames(adj) <- paste("v", v1); colnames(adj) <- paste("v", v2)
  adj
}


#' Mask surface
#'
#' Mask a surface mesh.
#'
#' Apply a binary mask to a \code{"surf"} object (list of vertices and
#'  corresponding faces). Vertices not in the mask are removed, and faces
#'  (triangles) with any vertices not in the mask are removed. Finally,
#'  vertex numbering for the new faces matrix is corrected.
#'
#' @param surf A \code{"surf"} object
#' @inheritParams mask_Param_vertices
#'
#' @return The masked \code{"surf"} object.
#'
#' @family surface-related
#' @export
mask_surf <- function(surf, mask){

  stopifnot(is.surf(surf))
  vertices <- surf$vertices
  faces <- surf$faces

  # Number of vertices
  nV <- nrow(vertices)

  # Check index of faces
  if(length(faces) > 0 && min(faces) == 0){
    faces <- faces + 1
  }

  mask <- as.numeric(mask)
  if(length(mask) != nV | !is.vector(mask)){
    stop("`mask` should be a vector of the same length as the number of vertices in `surf`.")
  }
  # Check only 0s and 1s
  values <- sort(unique(mask))
  if(! (min(values %in% 0:1)) ) stop("`mask` should be composed of only 0s and 1s.")

  inmask <- which(mask==1)

  # Apply mask to vertices
  vertices_new <- vertices[inmask, , drop=FALSE]

  ### Apply mask to faces (triangles)

  # Identify triangles where any vertex is outside of the mask
  faces <- faces[
    (faces[,1] %in% inmask) & (faces[,2] %in% inmask) & (faces[,3] %in% inmask),
    , drop=FALSE
  ]

  # Re-number faces
  faces_new <- matrix(as.numeric(match(faces, inmask)), ncol=ncol(faces))

  # Return updated vertices and faces
  surf_new <- list(vertices=vertices_new, faces=faces_new, hemisphere=surf$hemisphere)
  class(surf_new) <- "surf"
  surf_new
}
