# Lithics3D - Known Issues

Last updated: Dec. 22, 2026 (Version 0.6.0)

The issues listed below are known, but due to their low estimated impact and
the presence of viable workarounds, fixes have been deferred to a future
version in the 1.x (or possibly later) branch. Note that this file was first
introduced in release 0.6.0, and it does not cover known issues from previous
package releases that have been fixed. Each entry lists the releases it affects,
starting with version 0.4.1.

You should also check the
[GitHub issues page](https://github.com/cornelmpop/Lithics3D/issues) for other
issues that may not be reported here.


## Edge angle measurements — `edge_angles_cp()`/`edgeAngles()` and `curve.pp()`
**Affects**: 0.4.1 and later

**Description**: Using every mesh vertex along a traced edge can leave
measurement points very close together and unevenly spaced. When three
consecutive points are close together and nearly in a straight line,
they form a very small triangle. The test that `curve.pp()` uses to
determine whether the points are collinear depends on the area of this
triangle and uses a fixed numerical tolerance.

Changing units can therefore cause `curve.pp()` to select different
neighbors to define the measurement plane. This can change the angle
returned by `edge_angles_cp()` even if the measurement distance (`m.d`)
is converted correctly.

**Workaround**: Always resample traced edges with `pathResample()` before
measuring edge angles. Choose evenly spaced measurement points along
the path instead of using every mesh vertex. For lithic artifacts, work
in millimeters. If necessary, convert the mesh and POIs to millimeters
before resampling and specify `m.d` in millimeters.

## Concave edges — `edge_angles_yw()`
**Affects**: 0.5.2 and later

**Description**: On concave edges, the algorithm can assign vertices to
the wrong side of the edge and return a substantially incorrect estimate of
the angle without warning.

**Workaround**: Inspect the two groups of vertices as shown in the example
in `?edge_angles_yw`. If the groups do not correspond to the two surfaces
forming the edge, try `lambda = 0` and inspect them again. This setting
worked in a test on a concave edge, but its suitability for other concave
edges has not been established. Discard measurements if the surfaces are
still incorrectly identified.

## Path resampling — `pathResample()`
**Affects**: v0.4.2 and later

**Description**: If the requested number of interior points is zero, the
first point of the returned path may lie off the original path. This can
also happen when the requested spacing is too large. In addition, the
function rounds intermediate coordinates to four decimal places in mesh
units. In meters, this means rounding to the nearest 0.1 mm.

**Workaround**: With `method = "npts"`, request at least one interior
point. With `method = "dist"`, keep the requested spacing below twice
the total path length. If you need only the endpoints, use the first
and last rows of the original path. For lithic artifacts, resample in
millimeters to reduce rounding errors.

## Curves ending in a straight segment — `curve.pp()` and `edge_angles_cp()`
**Affects**: v0.4.1 and later

**Description**: If the last three or more landmarks are collinear
or nearly collinear, `curve.pp()` may stop with an error such as
`non-conformable arrays` or
`Unexpected return: are the input points collinear or coincident?`,
even if the rest of the path is curved. This can also prevent
`edge_angles_cp()` from measuring angles along the edge.

**Workaround**: If only the end of the curve is affected, try reversing
the landmark order. The results will follow the reversed order. Check the
orientation of the planes if their direction matters to your analysis.

## Mesh segmentation — `mesh_segment_by_path()`
**Affects**: v0.6.0 and later

**Description**: If the triangle index matrix (`mesh$it`) has row names,
segmentation may fail with the error `One or more values in 'id.vars' is invalid.`

**Workaround**: Remove the row names with `rownames(mesh$it) <- NULL`
before segmenting the mesh. This leaves the mesh geometry and triangle
connectivity unchanged.

## Measuring an angle at a saved POI — `edge_angles_yw()`
**Affects**: v0.5.2 and later

**Description**: Supplying a complete row of POI data to
`edge_angles_yw()` results in an uninformative error such as
`non-conformable arrays` or `non-numeric argument to binary operator`.
The function expects exactly three columns, as documented.

**Workaround**: Supply only the X, Y and Z coordinates of the point
at which the angle is to be measured (e.g., `pois[1, 1:3, drop = FALSE]`
for the first POI).

## Path length — `pathLength()` and `pathResample()`
**Affects**: v0.4.1 and later

**Description**: `pathLength()` can fail when given a two-column matrix
of XY coordinates or a matrix containing just two XYZ points. This also
affects `pathResample()` when using `method = "dist"`.

**Workaround**: For `pathLength()`, convert the coordinates to a data
frame with `as.data.frame()`. For `pathResample()`, keep the coordinates
in a matrix and specify the number of interior points with `method = "npts"`.

## Coordinate data frames — `split_pts()` and `lineIntersect2D()`
**Affects**: split_pts() v0.5.1 and later; lineIntersect2D() v0.4.1 and later

**Description**: Even when all coordinates are numeric, `split_pts()`
will fail if the points to classify are supplied as a data frame.
`lineIntersect2D()` can also fail when the lines are supplied as data frames.

**Workaround**: Use `as.matrix()` to convert the point coordinates
(`coords`) for `split_pts()` or both lines (`l1` and `l2`) for
`lineIntersect2D()` to numeric matrices.

## Edge angle plots — `edge_angles_vis2d()`
**Affects**: v0.5.1 and later

**Description**: Plotting fails with the error `invalid number of intervals`
when the measurements exactly fill one page (four measurements with the
default layout). The angle measurements themselves are unaffected.

**Workaround**: Increase `ncol` or `nrow` to leave at least one unused
plot position on the page. For four measurements, use `ncol = 3` with
the default two rows.

## Empty outline masks — `trace_outline()`
**Affects**: v0.6.0 and later

**Description**: If every cell in a logical mask is `FALSE`, there is no
object to trace. The function stops with the error `argument of length 0`.

**Workaround**: Check that at least one cell is occupied before tracing.
For a logical mask, skip tracing if `any(mask)` returns `FALSE`.


## Thickness maps — `mesh_tmap()`
**Affects**: v0.4.1 and later

**Description**: Thickness may be substantially underestimated in
grid cells containing vertices from only one side of the object.
This can occur even in cells containing considerably more than
five vertices, irrespective of the value of `ld.cutoff` (#9).

**Workaround**: Use `mesh_rasterize()` when accurate local thickness
measurements are required.

**Description**: If all X or all Y coordinates of a mesh are positive,
an error in the calculation of the grid origin can affect the position
of grid cells, the resulting thickness estimates and the outlines
extracted from the map.

**Workaround**: Use `mesh_rasterize()` instead, or center the mesh
using `mesh_recenter(mesh)$mesh` before calling `mesh_tmap()`.
In the latter case, positions in the resulting map are relative
to the centered mesh. To restore the original coordinate system,
add the mean X and Y coordinates of the original mesh vertices
to `xpos` and `ypos`, respectively.

If the grid resolution is so coarse that the entire object falls
within a single cell, the normalized coordinates (`xpos.n` and
`ypos.n`) are undefined (`NaN`).

## Volume measurements — `mesh_volume()`
**Affects**: v0.4.0 and later

**Description**: When a mesh is located far from the origin relative
to its dimensions (e.g., a georeferenced scan of a lithic artifact),
volume estimates can be substantially incorrect due to floating-point
rounding errors, even when the mesh coordinates are stored in double
precision.

**Workaround**: Center the mesh before measuring its volume using
`mesh_volume(mesh_recenter(mesh)$mesh)`. For georeferenced scans,
shift to a local origin before export to avoid additional loss of
precision during import (see `?Lithics3D_units`).

## Ray intersections at triangle boundaries
**Affects**: v0.5.0 and later

### `mesh_intersect_rays()`

**Description**: When a ray passes exactly through a shared mesh edge,
floating-point rounding can cause `trace_ray()` to miss the intersection.
Several triangles may also report the same intersection at a shared edge or
vertex.

**Workaround**: If using the intersections to measure thickness, check that the
selected points lie on the intended surface and, if not, either change the
ray (very slightly) or try changing the mesh resolution.

### `trace_ray()`

**Description**: The function tests each triangle independently, so a ray
passing exactly through a shared edge may cause both adjacent triangles to
reject the intersection due to a rounding of the barycentric coordinates. Or
both may accept it, in which case the intersection is returned twice.

**Workaround**: Same as for `mesh_intersect_rays()`

## Point membership on a line segment

### `coords_onseg()` and `ptOnSeg()`
**Affects**: coords_onseg() v0.5.1 and later; ptOnSeg() v0.4.1 and later

**Description**: The tolerance parameter (`tol`, or `d.t` in the deprecated
`ptOnSeg()`) does not reliably specify a maximum distance from the line
segment. The effective tolerance depends on the orientation of the segment
and the position of the test point relative to it, generally increasing
with distance from the first endpoint. Consequently, points outside the
specified tolerance may be accepted and points within it rejected.
Reversing the order of the endpoints can also change the result.
Testing the first endpoint itself may return `NA`.

As of version 0.6.0, this limitation affects direct calls to these functions
only. Neither function is currently used internally by other Lithics3D
algorithms.

**Workaround**: If the orthogonal projection of the point falls
within the segment, use `dist_pt2l()` to determine whether it lies
within the desired tolerance. Otherwise, calculate the Euclidean
distance to the nearest endpoint. Projections can be obtained
using `proj_pt2l()`.
