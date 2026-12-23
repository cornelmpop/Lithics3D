#' Units, scale and working ranges
#'
#' @name Lithics3D_units
#' @aliases Lithics3D_scale
#' @concept units
#' @concept scale
#' @concept numerical precision
#' @concept mesh resolution
#' @concept remeshing
#'
#' @description
#' Lithics3D uses the units of the mesh coordinates. For lithic artifacts,
#' millimeters are recommended.
#'
#' @section Measurement units:
#' 
#' For a mesh in millimeters, a measurement distance of `m.d = 3` (e.g., with
#' [edge_angles_cp()]) corresponds to 3 mm, and lengths, areas and volumes
#' are reported in mm, mm^2 and mm^3, respectively. Edge angles are reported
#' in degrees.
#' When converting units, rescale the mesh, associated coordinates and distance
#' arguments together, and be mindful of the default parameter values when
#' calling functions such as [edge_angles_yw()].
#'
#' @section Numerical precision:
#' 
#' `Rvcg`, on which `Lithics3D` depends, uses single-precision
#' floating-point arithmetic for several mesh operations. Consequently, large
#' coordinate offsets (relative to mesh resolution) can result in substantial
#' loss of precision. To avoid this, center the mesh using [mesh_recenter()]
#' prior to operations such as path tracing with [path_connect()] or
#' thickness mapping with [mesh_rasterize()].
#'
#' Note that precision may already be lost when importing meshes with
#' large coordinate offsets using `Rvcg::vcgImport()` or
#' `Morpho::file2mesh()`. Recentering after import cannot recover the
#' lost precision. For georeferenced scans, shift to a local origin
#' before export.
#'
#' Large coordinate offsets can also affect [mesh_volume()], even when
#' the original coordinates retain double precision. The function sums
#' signed volumes of tetrahedra formed by each mesh face and the origin.
#' When the mesh is far from the origin, rounding errors in these large,
#' nearly cancelling volumes can substantially affect the result.
#' Center the mesh with [mesh_recenter()] before calculating its volume.
#'
#' @section Curvature estimation and path tracing:
#' 
#' The choice of units can affect the results of certain calculations, notably
#' curvature estimation, even when the mesh is centered at the origin.
#' For example, a 10 cm object represented by a mesh with an average
#' triangle edge length of 0.3 mm will have an average triangle edge
#' length of 0.0003 when expressed in meters. Although the geometry and
#' resolution of the mesh are identical in both cases, the latter can
#' result in incorrect estimates of surface curvature by `Rvcg::vcgCurve()`,
#' on which [path_connect()] and [path_between_vertices()] depend for
#' tracing ridges and valleys. For example, when [demoFlake1] is expressed in
#' meters rather than millimeters, `Rvcg::vcgCurve()` (version 0.25) returns
#' zero mean curvature for approximately 65% of its vertices, compared with
#' none when expressed in millimeters. The weighting scheme used by Lithics3D
#' to preferentially follow ridges or valleys is itself also sensitive to the
#' choice of units.
#'
#' @section Mesh resolution and uniformity:
#'
#' Several functions are sensitive to the resolution and uniformity of
#' the mesh. For instance, [path_connect()] may preferentially follow
#' more sparsely sampled regions of a non-uniformly sampled mesh. Similarly,
#' [edge_angles_cp()] will generally return less accurate results for more
#' sparsely sampled mesh regions, and the mean edge length may be a poor
#' indication of the resolution in the region of interest.
#'
#' Mesh edge lengths can be examined using [Rvcg::vcgMeshres()].
#' If necessary, consider remeshing using [Rvcg::vcgIsotropicRemeshing()].
#'
#' @section Working ranges and recommendations:
#'
#' - For ridge tracing, aim for a mean mesh edge length
#'   (`Rvcg::vcgMeshres(mesh)$res`) of approximately 0.01 to 1 mesh units.
#'   For large objects (e.g., site-scale scans), this may mean expressing meshes
#'   with mean edges of 1-5 mm in centimeters instead, or those with mean edge
#'   lengths of several centimeters in meters.
#'
#' - In tests on the two demo flakes ([demoFlake1] and [demoFlake2]), ridge
#'   tracing was more robust to changes in scale and mesh resolution than
#'   valley tracing. For lithic artifacts, trace valleys in millimeters
#'   (e.g., convert micro-CT data from micrometers to millimeters).
#'
#' - Always resample traced edges using [pathResample()] before
#'   measuring edge angles with [edge_angles_cp()]. Using every vertex
#'   along a traced edge can result in closely and unevenly spaced
#'   measurement points. When three consecutive points are closely
#'   spaced and nearly collinear, the numerical scale of their
#'   coordinates can affect whether [curve.pp()] treats them as
#'   collinear, thereby affecting the orientation of the measurement
#'   plane and the resulting angle. For lithic artifacts, work in
#'   millimeters. Expressing coordinates in meters can substantially
#'   affect measurements, particularly at sampling intervals below
#'   1 mm, even when `m.d` is rescaled accordingly.
#'
#' - When working in units other than millimeters, explicitly specify
#'   distance arguments where appropriate. For instance, the default
#'   `radius = 3` in [edge_angles_yw()] assumes measurements in
#'   millimeters. Similarly, the default label distance in [poi_show_tags()] is
#'   10 mesh units. Note also that the default Y-axis label in
#'   [mesh_tmap_plot()] assumes measurements in millimeters.
#'
#' - For thickness mapping, consider using [mesh_rasterize()] in
#'  preference to [mesh_tmap()]. Although computationally more
#'  demanding, [mesh_rasterize()] computes thickness directly from
#'  the mesh surface at a user-specified resolution. The resolution
#'  of thickness maps generated by [mesh_tmap()] depends on mesh
#'  vertex density and the choice of measurement units, as grid
#'  cell widths are increased in increments of 0.1 mesh units.
#'
#' - On meshes with multiple disconnected components, check the face
#'   orientation of each component separately. A single call to
#'   `Rvcg::checkFaceOrientation()` on the entire mesh can fail to detect
#'   an inward-facing component, on which ridges and valleys may be reversed.
#'
#' As always, inspecting results is strongly encouraged; for instance, it is
#' recommended that a path traced with [path_connect()] be visualized before
#' using it to measure an edge or segment a mesh with [mesh_segment_by_path()].
#'
#' @seealso [Lithics3D]
NULL
