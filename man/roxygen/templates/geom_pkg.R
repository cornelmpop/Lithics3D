#' @concept geometry
#' @concept 2D geometry
#' @concept 3D geometry
#' @concept geometric intersections
#' @concept orthogonal projection
#'
#' @section General-purpose 2D and 3D geometry:
#' \if{html}{\out{<a id="gengeom"></a>}}
#'
#' 2D outlines and cross-sections:
#'
#' * [poly_angles()]: Measure interior angles at the vertices of a closed
#'   polygon, such as a convex hull.
#' * [lineIntersect2D()]: Find where two lines intersect in a profile view.
#' * [rotatePt_2D()]: Rotate a point about the origin in the XY plane.
#'
#' Measurements relative to a reference axis or plane:
#'
#' * [dist_pt2l()]: Measure perpendicular distances from 3D points to an
#'   axis.
#' * [proj_pt2l()]: Project 3D points orthogonally onto a reference axis
#'   to compare their positions along it.
#' * [coords_onseg()]: Test whether 3D points lie on a line segment
#'   within a specified tolerance.
#' * [proj_pt2p()]: Project points orthogonally onto a reference plane
#'   and measure their signed distances from it.
#' * [split_pts()]: Identify points on either side of a plane.
#'
#' Planes, circles and spheres:
#'
#' * [planeCoefs()]: Calculate the equation of a plane defined by three
#'   non-collinear points.
#' * [pc2pt()]: Obtain three points on a plane from its equation.
#' * [p2pIntersect()]: Find the point or lines of intersection of three
#'   planes.
#' * [circleCenter()]: Find the center of a circle through three
#'   non-collinear points that define its circumference in 3D.
#' * [l2sIntersect()]: Find where a line intersects a sphere, for example
#'   to locate points at a given distance from a landmark.
#'
#' Working with individual triangles/mesh faces:
#'
#' * [mesh_translate_it()]: Extract vertex coordinates as a data frame
#'   with one row per triangle for calculations across the mesh.
#' * [mesh_triangles()]: Extract a list of triangles to inspect their
#'   vertices individually.
#' * [trace_ray()]: Find where a measurement line intersects a selected
#'   set of triangles.
