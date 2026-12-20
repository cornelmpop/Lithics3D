#' @concept ray tracing
#' @concept mesh geometry
#' @concept mesh intersections
#'
#' @section Ray tracing and mesh geometry:
#' \if{html}{\out{<a id="meshgeom"></a>}}
#'
#' Measuring thickness and locating landmarks:
#'
#' * [mesh_intersect_rays()]: Locate points on opposite faces of an object
#'   to measure thickness at selected positions and in chosen directions.
#'
#' * [poi_proj()]: Project a selected point onto a mesh surface, e.g.,
#'   when recording landmarks interactively.
#'
#' * [mapOnMesh()] (alias [coords_to_mesh()]): Match recorded landmarks or
#'   other POIs to the nearest mesh vertices. Useful, for example, in tracing
#'   paths along an artifact's surface.
#'
#' Cross-sections and edge angles:
#'
#' * [edgesOnPlane()]: Identify the mesh edges cut by a plane when
#'   examining a cross-section through an object.
#'
#' * [e2sIntersect()]: Locate points on mesh edges at a fixed distance
#'   from an edge landmark (e.g., for measuring edge angles).
