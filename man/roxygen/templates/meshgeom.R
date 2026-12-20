#' @concept mesh geometry
#' @concept mesh intersections
#'
#' @section Related ray tracing and mesh geometry functions:
#'
#' * [mesh_intersect_rays()]: Find all intersections between a mesh and
#'   each input line, in both directions from its origin.
#' * [trace_ray()]: Find where a measurement line intersects a selected
#'   set of triangles.
#' * [poi_proj()]: Find the mesh intersection closest to the ray's origin.
#' * [mapOnMesh()]: Match landmarks and other POIs to their nearest mesh
#'   vertices.
#' * [edgesOnPlane()]: Identify mesh edges cut by a cross-section plane.
#' * [e2sIntersect()]: Locate points on mesh edges at a fixed distance
#'   from a POI.
