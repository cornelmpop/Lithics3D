#' @import Rvcg

#' @title Compute edge angles
#' @description Computes edge angles along a path defined by ordered surface
#' coordinates, at a given distance (`m.d`) and perpendicular to the path.
#' `r lifecycle::badge("experimental")`
#' @details
#' This function works by first computing planes perpendicular to the edge
#' using the [curve.pp] function, which returns planes at `n - 2`
#' locations (planes cannot be computed for the endpoints).
#'
#' Once these planes have been determined, the algorithm approximates a solution
#' by first identifying mesh edges that intersect
#' the planes using the [edgesOnPlane] function; next, to identify
#' the location where the mesh thickness should be measured, the intersection
#' points of these mesh edges with a sphere of radius `m.d` are computed using
#' the [e2sIntersect] function. Finally, the pair of intersection points
#' farthest apart (see note) are used to measure mesh thickness, from
#' which angles are then derived using simple trigonometry. In practice, this
#' approximation works quite well with uniformly sampled, high resolution
#' meshes (see notes).
#' @author Cornel M. Pop
#' @note
#' \itemize{
#'   \item This function may not work correctly if multiple sections of a mesh
#' are cut by a plane (i.e. if segments from a different edge are included due
#' to edge curvature).
#'   \item Note that no checks are done to ensure measurements do not extend
#' beyond central ridges, for example. Such checks would be relatively easy
#' to implement (e.g. calculating signed distance of mesh surface points to the
#' line between the LOI and the target point where thickness will be measured)
#'   \item Note that there will be some inaccuracies in angle calculations: a)
#'   the algorithm for finding local planes, which assumes edge landmarks define
#'   a circle, can be problematic at times, b) the sphere/edge intersection
#'   points will often not be on the defined plane. Inaccuracies introduced
#'   through this latter source will
#'   depend mainly on the uniformity and resolution of the mesh (i.e.,
#'   edge lengths) relative to the `m.d` parameter. When the ratio of `m.d` to
#'   mean edge length is large (e.g., 10+), as is the case with the included
#'   `demoFlake1` with `m.d = 5`, the errors will generally be minor (typically
#'   well below 1%); when the ratio is small (e.g., 2.5), the errors can
#'   be more substantial (5+%). Note that mean edge lengths may not be
#'   informative if the mesh is not uniformly sampled
#'   (see the See Also section below).
#' 
#'   \item The input points need not be equidistant, but uneven spacing
#'   can affect the orientation of the measurement planes. Always resample
#'   traced edges using [pathResample()] before measuring angles.
#'   For lithic artifacts, work in millimeters. When consecutive points
#'   are closely spaced and nearly collinear, changing units can affect
#'   the measured angle even if `m.d` is rescaled accordingly.
#' }
#' @param mesh A clean mesh3d object
#' @param c.lms A matrix-like object containing at least three rows with
#' ordered points on the mesh surface, one point per row. The first
#' three columns are taken to store X, Y, and Z coordinates, and any additional
#' columns are ignored. The points must not all lie on a single straight line.
#' @param m.d A single positive, finite numeric value specifying the
#' measuring distance from the edge, in mesh units, given as the radius
#' of a sphere centered on each landmark of interest.
#' @returns A list of length `nrow(c.lms) - 2` with angle information for
#' each requested path point (minus the endpoints). Each list element is in
#' turn a list consisting of:
#' - `angle`: a positive numeric value for the (smallest) angle, in degrees,
#' at the measured point.
#' - `intersurf.dist`: the straight-line distance between the two selected mesh
#' surface points (see `inters.pts`) at the requested `m.d.` distance. Useful
#' for diagnostics.
#' - `lm`: the XYZ coordinates of three points defining the estimated plane
#' locally perpendicular to the edge, with the measurement point in row 3.
#' Useful for visualization and diagnostics.
#' - `inters.pts`: the XYZ coordinates of the points selected on the two mesh
#' surfaces for the angle computation. Useful for visualization.
#' - `dist2plane`: the signed distance of the `inters.pts` from the plane
#' defined by `lm`. Useful for estimating the measurement error (with an exact
#' algorithm, the points should be co-planar).
#' @examples
#' data(demoFlake2)
#' e.curve = path_connect(demoFlake2$lms[1:4, ], demoFlake2$mesh,
#'                        path.choice = "ridges")
#' meshVertices<-data.frame(t(demoFlake2$mesh$vb))
#' path.res <- pathResample(as.matrix(meshVertices[e.curve,1:3]), 30,
#'                          method = "npts")
#' res = edge_angles_cp(demoFlake2$mesh, path.res, m.d = 3)
#'
#' @template edge_angles
#' @seealso [Units, scale and working ranges][Lithics3D_units]
#' @export
edgeAngles <- function(mesh, c.lms, m.d) {
  mvb <- t(mesh$vb)
  medges <- Rvcg::vcgGetEdge(mesh, unique = TRUE)

  # Currently unable to handle multiple m.d values, so make sure
  # we reject them.
  if (!is.numeric(m.d) || length(m.d) != 1 ||
      !is.finite(m.d) || m.d <= 0) {
    stop("m.d must be a single positive finite number")
  }
  
  # Basic input checking to allow for more helpful messages:
  if (length(dim(c.lms)) != 2 || dim(c.lms)[1] < 3 || dim(c.lms)[2] < 3) {
    stop("c.lms must be a two-dimensional object and have at least three rows and three columns")
  }
  c.lms <- as.matrix(c.lms[, 1:3])

  # Compute planes perpendicular to the edge at given landmarks:
  e.p <- curve.pp(c.lms, cent.method = "circle")

  # At each landmark, compute angle along the plane:
  res <- list()
  for (i in seq_along(e.p$pts)){
    eoi <- edgesOnPlane(e.p$pts[[i]], mvb, medges)
    eoi.int <- e2sIntersect(eoi, c(e.p$lms[i + 1, ], m.d), mvb, medges)

    # There is absolutely no guarantee that only two edges will intersect
    # the sphere, so use the edges with the greatest distance between them
    if (nrow(eoi.int) > 2) {
      eoi.ds <- as.matrix(stats::dist(eoi.int[, 1:3], method = "euclidean"))
      # Find position in the matrix. Since the matrix has an equal number of
      # rows and columns, we can assume it's ordered by either, and use the
      # first returned value
      eoi.ds_max <- which(eoi.ds == max(eoi.ds))[1]
      eoi.mr <- eoi.ds_max %% nrow(eoi.ds)
      if (eoi.mr == 0) {
        eoi.mr <- eoi.ds_max %/% nrow(eoi.ds)
        eoi.mc <- nrow(eoi.ds)
      } else {
        eoi.mr <- eoi.ds_max %/% nrow(eoi.ds) + 1
        eoi.mc <- eoi.ds_max %% nrow(eoi.ds)
      }
      eoi.rows <- rownames(eoi.ds)[c(eoi.mr, eoi.mc)]
      eoi.int <- eoi.int[eoi.rows, ]
    }

    b <- stats::dist(eoi.int[1:2, 1:3], method = "euclidean") / 2
    e.angle <- asin(b / m.d) * 180 / pi * 2
    d2p <- proj_pt2p(eoi.int[, 1:3], e.p$pts[[i]])[, 4]
    res[[i]] <- list(angle = e.angle, intsurf.dist = b * 2,
                     lm = e.p$pts[[i]], inters.pts = eoi.int[, 1:3],
                     dist2plane = d2p)
  }
  return(res)
}

#' @rdname edgeAngles
#' @export
edge_angles_cp <- edgeAngles
