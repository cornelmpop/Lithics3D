#' @title Orient a mesh using a contour
#' @description Re-orients a mesh and a specified contour so that the contour is
#' as well aligned to the xy axes as possible. This is achieved by first
#' applying a PCA on the input contour and then rotating the mesh using the same
#' rotation matrix.
#'
#' This may be useful if there is a need to orient a flake, for instance, or a
#' specific surface component, such as the ventral part, using only edge
#' landmarks.
#'
#' `r lifecycle::badge("stable")`
#'
#' @author Cornel M. Pop
#' @param coords.o A Nx3 matrix-like object containing ordered xyz coordinates
#' defining a closed contour, one coordinate per row.
#' @param npts Number of equidistant points to sample along the given contour.
#' This is so that each contour section is given equal weight in the PCA. Must
#' be an integer larger than 2; the default is 100.
#' @param mesh An object of class mesh3d to reorient.
#' @return A list containing the re-oriented mesh (mesh), including the mesh
#'         normals if present, the re-oriented input
#'         contour (contour), the re-oriented re-sampled contour (contour.res),
#'         and the PCA-derived rotation matrix (rot.mx) used for the
#'         reorientation.
#' @examples
#' \dontrun{
#' library(rgl)
#' data(demoFlake2)
#' m.rec <- mesh_recenter(demoFlake2$mesh, demoFlake2$lms)
#' m.rot <- mesh_orient_by_contour_pca(m.rec$coords, m.rec$mesh, npts=100)
#' view3d(theta=0, phi=0)
#' shade3d(m.rot$mesh, color="green")
#' points3d(m.rot$contour, color="red", size=5)
#' }
#' @note KNOWN ISSUES
#'
#' - The re-sampled contour points in the output are not guaranteed to be on the
#' mesh surface. In fact, they most likely won't be; if you want to ensure that
#' they are, create a surface path first (see the sPathConnect function), and
#' re-sample that.
#'
#' @seealso [sPathConnect()], [orient_by_vectors()]
#' @export
mesh_orient_by_contour_pca <- function(coords.o, mesh, npts = 100) {

  # Cast as matrix so the contract is respected (called functions require
  # matrix input)
  coords.o <- as.matrix(coords.o)

  # Check input to avoid unhelpful errors and silent approximations.
  # Normally some of these checks would be delegated to digit.curves.old,
  # but since that function is included as-is from an old package version of
  # geomorph, it's preferable to do the checking here
  if (length(npts) != 1 || !is.finite(npts) || npts < 3 || npts %% 1 != 0) {
    stop("'npts' must be a single finite integer greater than 2.")
  }

  # Resample contour to the desired npts. Note that this function returns
  # the initial point + npts, so for the correct output given our purposes,
  # the -1 is needed.
  contour.res <- digit.curves.old(start = coords.o[1, ],
                                  curve = coords.o[seq_len(nrow(coords.o)), ],
                                  nPoints = npts - 1, closed = TRUE)

  # Find optimal contour alignment with PCA. The PCA will give a rotation matrix
  # which can then be applied to the entire mesh:
  pca <- stats::prcomp(contour.res)

  # Check if the determinant is negative (i.e., if the geometry would be
  # reflected). When that's the case, flipping any column will do it
  if (det(pca$rotation) < 0) {
    pca$rotation[, 1] <- pca$rotation[, 1] * -1
  }

  # Rotate mesh and landmarks using the obtained rotation matrix:
  # NOTE: Inverse of rotation matrix is simply its transpose
  mesh_vb.rot <- t(t(pca$rotation) %*% mesh$vb[1:3, ])
  contour.rot <- t(t(pca$rotation) %*% t(coords.o))
  contour_res.rot <- t(t(pca$rotation) %*% t(contour.res))

  # Update vertex coords in mesh object.
  mesh$vb <- rbind(t(mesh_vb.rot), mesh$vb[4, ])

  # Update normals, if set:
  if (!is.null(mesh$normals)) {
    mesh$normals[1:3, ] <- t(pca$rotation) %*% mesh$normals[1:3, ]
  }

  return(list(mesh = mesh,
              contour = contour.rot,
              contour.res = contour_res.rot,
              rot.mx = pca$rotation))
}
