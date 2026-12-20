#' @concept pois
#' @concept landmarks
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
#' * [move_poi()]: Reposition an existing POI.
#' * [insert_poi()]: Insert a POI at a specified position.
#' * [poi_drop_last()]: Remove the last POI.
#' * [drop_poi_ids()]: Remove POIs by identifier.
#' * [show_poi_tags()]: Display POI labels.
#' 
#' Curve-based semilandmark generation
#' 
#' * [sPathConnect()]: Connect landmarks along the mesh surface.
#' * [trace_outline()]: Extract a closed, clockwise 2D outline for
#'   semilandmark placement.
#' * [pathResample()]: Generate equally spaced points along a path/curve.
#' 
#' Preparation for patch-based semilandmark placement
#' 
#' * [mesh_segment_by_path()]: Segment meshes into individual surfaces for
#'   patch-based semilandmark placement.
