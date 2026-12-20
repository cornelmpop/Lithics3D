#' @concept orientation
#' @concept alignment
#' @concept rotation
#' @concept translation
#' 
#' @section Orientation and alignment of 3D data:
#' \if{html}{\out{<a id="meshorient"></a>}}
#' 
#' Mesh orientation and centering:
#' 
#' * [mesh_recenter()]: Translate a mesh so that its vertex centroid is at
#'   the origin, optionally applying the same transformation to associated
#'   coordinates.
#'   
#' * [mesh_orient_by_contour_pca()]: Orient a mesh using the principal
#'   components of a user-defined closed contour. Applications range from
#'   orienting flake surfaces by their edge outlines (see the overview
#'   [vignette](../doc/Lithics3D.html)) to orienting
#'   3D scans of caves by the sediment line to estimate excavation depths.
#'   
#' Vector-based alignment:
#' 
#' * [rotate_v2v()]: Rotate 3D coordinates to align one vector with another.
#' 
#' * [orient_by_vectors()]: Orient 3D coordinates using two reference
#'   vectors to define the X axis and the orientation of the XY plane.
#'   Useful for reducing 3D measurement problems to 2D.
