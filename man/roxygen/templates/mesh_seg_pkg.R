#' @concept surface paths
#' @concept shortest paths
#' @concept curves
#' @concept mesh segmentation
#'
#' @section Surface paths, curves and mesh segmentation:
#' \if{html}{\out{<a id="meshseg"></a>}}
#'
#' Surface paths:
#' 
#' * [sPathConnect()]: Connect ordered landmarks along the mesh surface,
#'   optionally favouring ridges or valleys.
#'   
#' * [sPathQuery()]: Compute the shortest path between two mesh vertices.
#' 
#' * [mapOnMesh()]: Map coordinates onto their nearest mesh vertices.
#' 
#' * [mesh_to_graph()]: Convert a triangular mesh into an undirected
#'   graph for shortest-path and other graph-based queries, caching the
#'   result to significantly accelerate repeated queries.
#'   
#' Curve measurement and processing:
#' 
#' * [pathLength()]: Compute the length of a 2D or 3D path.
#' 
#' * [pathResample()]: Generate equally spaced points along a curve.
#' 
#' * [curve.pp()]: Compute planes perpendicular to a 3D curve.
#' 
#' Mesh segmentation:
#' 
#' * [mesh_segment_by_path()]: Split a mesh into separate components along a
#'   closed surface path.
