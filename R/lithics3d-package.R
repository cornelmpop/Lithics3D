#' A collection of functions for working with and analyzing 3D scans.
#' Developed primarily for archaeological lithic analysis, Lithics3D
#' provides general-purpose tools for analyzing triangular meshes and
#' performing geometric operations on 2D and 3D data.
#' 
#' @name Lithics3D
#' @aliases Lithics3D-package
#' @title Lithics3D overview and function index by topic
#' @author Cornel M. Pop
#'
#' @details
#' See [Units, scale and working ranges][Lithics3D_units] for guidance on
#' measurement units, numerical precision and scale-dependent operations.
#' 
#' @section Core package functionality:
#' 
#' Lithics3D offers a range of functions that are grouped thematically
#' below. Consult each section for an overview.
#' 
#' 1. [Landmarking and semilandmarks](#landmarking): Interactive recording,
#'    editing and visualization of landmarks and other points of interest on
#'    3D meshes, and generation of equidistant semilandmarks along surface
#'    curves useful for geometric morphometrics.
#'    
#' 2. [Automatic edge angle measurements](#angles): Automated measurement of
#'    edge angles on 3D meshes using independent methods, allowing measurements
#'    obtained at the same locations to be compared.
#'    
#' 3. [Surface paths, curves and mesh segmentation](#meshseg): Compute shortest
#'    paths between points on a mesh, optionally favouring ridges or valleys,
#'    measure and resample curves, and segment meshes along closed paths.
#'    
#' 4. [Orientation and alignment of 3D data](#meshorient): Recenter and orient
#'    meshes and associated coordinates using reference vectors or principal
#'    component analysis of a contour. These functions are also helpful for
#'    reducing 3D problems to 2D.
#' 
#' 5. [Rasterization, thickness mapping and outline tracing](#meshtmap):
#'    Generate thickness maps and extract outlines from oriented meshes,
#'    providing the basis for automated measurements of artifact dimensions
#'    such as maximum length, midpoint width and thickness.
#'    
#' 6. [Surface area and volume](#meshmeasure): Compute mesh surface area and
#'    enclosed volume using double-precision arithmetic.
#'
#' 7. [Ray tracing and mesh geometry](#meshgeom): Compute ray–mesh
#'    intersections for surface sampling and point projection and identify mesh
#'    intersections with planes and spheres.
#'    
#' 8. [General-purpose 2D and 3D geometry](#gengeom): Perform general-purpose
#'    geometric calculations involving points, lines, curves, planes, polygons
#'    and spheres.
#' 
#' @template pois_pkg
#' @template edge_angles_pkg
#' @template mesh_seg_pkg
#' @template orient_pkg
#' @template rasterize_pkg
#' @template areavol_pkg
#' @template meshgeom_pkg
#' @template geom_pkg
#'
#' @section Example datasets and worked examples:
#' 
#' Vignettes:
#' 
#' - [Lithics3D feature overview](../doc/Lithics3D.html)
#' 
#' Sample data:
#' 
#' - [demoFlake1]: A sample flake scan (`demoFlake1$mesh`) and associated
#'   POIs (`demoFlake1$lms`).
#' - [demoFlake2]: Another sample flake scan with the same attributes.
#' - [demoSphere]: A simple synthetic sphere mesh.
#' - [demoSurface]: A simple open mesh surface.
#' 
NULL

## usethis namespace: start
#' @importFrom data.table := .GRP .N data.table melt rbindlist
#' @importFrom ggplot2 .data aes annotate coord_fixed element_blank element_rect
#'   element_text facet_wrap geom_path geom_point geom_tile ggplot labs
#'   scale_color_gradientn scale_fill_gradientn theme theme_bw unit xlab ylab
#' @importFrom parallel clusterEvalQ clusterExport detectCores makeCluster parLapply
#'   parRapply stopCluster
#' @importFrom rgl cur3d ids3d lines3d open3d points3d pop3d rgl.attrib
#'   rgl.dev.list rgl.select rgl.window2user set3d shade3d tagged3d text3d
#' @importFrom lifecycle deprecated
## usethis namespace: end
NULL
