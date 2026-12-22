#' @concept pois
#' @concept landmarks
#' @concept semilandmarks
#' @concept points of interest
#'
#' @section Landmarking, point-of-interest (POI) editing and semilandmarks:
#' \if{html}{\out{<a id="landmarking"></a>}}
#'
#' Functions for recording, editing and displaying landmarks and other
#' points of interest (POIs):
#'
#' * [mesh_mark_pois()]: Record landmarks and other POIs interactively.
#' * [mesh_show_pois()]: Display previously recorded POIs.
#' * [poi_move()]: Reposition an existing POI.
#' * [poi_insert()]: Insert a POI at a specified position.
#' * [poi_drop_last()]: Remove the last POI.
#' * [poi_drop()]: Remove POIs by identifier.
#' * [poi_show_tags()]: Display POI labels.
#' 
#' Curve-based semilandmark generation
#' 
#' * [sPathConnect()] (alias [path_connect()]): Connect ordered points along
#'   the mesh surface to define a curve for semilandmark placement.
#' * [trace_outline()]: Extract a closed, clockwise 2D outline for
#'   semilandmark placement.
#' * [pathResample()]: Generate equally spaced points along a path/curve.
#' 
#' Preparation for patch-based semilandmark placement
#' 
#' * [mesh_segment_by_path()]: Segment meshes into individual surfaces for
#'   patch-based semilandmark placement.
