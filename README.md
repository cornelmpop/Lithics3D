
<!-- README.md is generated from README.Rmd. Please edit that file -->

# Lithics3D

<!-- badges: start -->

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.2648096.svg)](https://doi.org/10.5281/zenodo.2648096)
[![Project Status: Active – The project has reached a stable, usable
state and is being actively
developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![R-CMD-check](https://github.com/cornelmpop/Lithics3D/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/cornelmpop/Lithics3D/actions/workflows/R-CMD-check.yaml)
<!-- [![codecov](https://codecov.io/gh/cornelmpop/Lithics3D/graph/badge.svg?token=POG00CAXKO)](https://codecov.io/gh/cornelmpop/Lithics3D) -->
<!-- badges: end -->

# Overview

Lithics3D provides a toolbox for working with 3D scans of archaeological
lithics (and other objects) within the R environment. The functions
included herein are designed to work with clean triangular meshes. For
the time being at least, mesh generation and pre-processing
(e.g. cleaning) must be done with different tools
(e.g. [Meshlab](https://www.meshlab.net/)).

The included functions can be divided into three broad categories (see
[Using Lithics3D](#using-lithics3d) below for a fuller thematic
grouping):

- High-level functions for (semi-)automatic segmentation and analysis of
  meshes *qua* archaeological artifacts (e.g. utilities for
  automatically measuring edge angles, mapping artifact thickness).

- Low-level functions for working with meshes as geometric objects.
  These functions are meant to provide the building blocks required to
  implement more complex functionality.

- Interactive functions for visual mesh processing (e.g., selecting
  points and paths of interest on the object’s surface).

Lithics3D has been used in published research since 2017, in archaeology
and beyond (e.g., plant phenotyping and psychology). As of December 17,
2026 it was used or cited in at least 17 works; see the [Known uses and
citations](#known-uses-and-citations) section below.

# Getting started

## Installation

The following installation instructions apply to Windows, macOS and
Linux. Building the package vignette requires Pandoc (included with
RStudio). Interactive 3D visualization requires OpenGL support, meaning
that macOS users should ensure [XQuartz](https://www.xquartz.org/) is
installed.

Windows users are strongly encouraged to install the appropriate version
of [Rtools](https://cran.r-project.org/bin/windows/Rtools/) for their
version of R before installing Lithics3D.

If you haven’t done so already, install the `remotes` package in R:

``` r
install.packages("remotes")
```

You can then install Lithics3D from GitHub with either of the following
procedures:

1.  directly from GitHub with the following R commands:

``` r
remotes::install_github("cornelmpop/Lithics3D",
                        dependencies = TRUE,
                        build_vignettes = TRUE)
```

2.  from a downloaded .zip file, which can be obtained by clicking on
    the green “Code” button on the [Lithics3D GitHub
    repository](https://github.com/cornelmpop/Lithics3D) and selecting
    “Download Zip.” Assuming you have downloaded or copied the .zip to
    your working directory (in R, `getwd()` will show you what your
    working directory is set to), and that you have downloaded the
    master branch code, you can install the package with the following R
    commands:

``` r
remotes::install_local("Lithics3D-master.zip",
                       dependencies = TRUE,
                       build = TRUE,
                       build_vignettes = TRUE)
```

## Using Lithics3D

> [!WARNING]
> Mesh quality, coordinate precision, units and scale can substantially
> affect measurement results, in some cases without producing an error
> or warning. Before analyzing your own data, please read the
> [Warnings and Disclaimers](#warnings-and-disclaimers) section and
> review the [known issues and workarounds](KNOWN_ISSUES.md).

For basic information about the package, including a thematically
organized list of available functions and data, please load the package
and consult the manual:

``` r
library(Lithics3D)
?Lithics3D
```

Information on measurement units, numerical precision and recommended
working ranges is also available from within R:

``` r
?Lithics3D_units
```

You should also explore the available vignette (a work in progress!) or
contribute your own (contributions are very welcome!). To view the
Lithics3D vignette:

``` r
vignette("Lithics3D")
```

What follows is a general overview of some of the current capabilities:

- [Landmarking and semilandmark
  placement](#landmarking-and-semilandmark-placement)
- [Automatic edge angle
  measurements](#automatic-edge-angle-measurements)
- [Surface paths, curves and mesh
  segmentation](#surface-paths-curves-and-mesh-segmentation)
- [Orientation and alignment of 3D
  data](#orientation-and-alignment-of-3d-data)
- [Rasterization, thickness mapping and outline
  tracing](#rasterization-thickness-mapping-and-outline-tracing)
- [Surface area and volume](#surface-area-and-volume)
- [Ray tracing and mesh geometry](#ray-tracing-and-mesh-geometry)
- [General-purpose 2D and 3D
  geometry](#general-purpose-2d-and-3d-geometry)

### Landmarking and semilandmark placement

Lithics3D provides functions for interactively recording landmarks and
other points of interest (POIs) on 3D meshes (`mesh_mark_pois()`),
visualizing previously recorded points (`mesh_show_pois()`,
`poi_show_tags()`), and editing their positions and order (`poi_move()`,
`poi_insert()`, `poi_drop()` and `poi_drop_last()`).

For geometric morphometric applications, ordered POIs can be used to
trace curves along a mesh surface (`path_connect()`), optionally
favouring ridges or valleys. These curves can then be resampled to
generate equidistant curve semilandmarks (`pathResample()`) or used to
isolate individual surfaces (`mesh_segment_by_path()`) for patch-based
semilandmark placement. For example, the platform, dorsal and ventral
surfaces of a flake can be treated separately when placing surface
semilandmarks using Rvcg and Morpho.

### Automatic edge angle measurements

Lithics3D provides two independent methods for measuring edge angles on
3D scans. The first, implemented in `edge_angles_cp()`, is based on a
protocol developed by Cornel M. Pop and first applied in [Presnyakova et
al. (2018)](https://doi.org/10.1016/j.jhevol.2018.07.008) (see
supplementary information, section S.4). It measures angles along an
edge at a specified distance from it, using cross-sections perpendicular
to the edge. The resulting measurements can be examined visually in 2D
(`edge_angles_vis2d()`) and 3D (`edge_angles_vis3d()`). For other
published applications, see [Known uses and
citations](#known-uses-and-citations) below.

Alternatively, edge angles can be measured at individual points, without
first tracing the edge, using `edge_angles_yw()`, a partial
implementation of the [Virtual
Goniometer](https://doi.org/10.1007/s12520-021-01335-y) developed by
Yezzi-Woodley et al. (2021). The two methods can be applied at the same
locations to compare the resulting measurements.

### Surface paths, curves and mesh segmentation

Lithics3D can compute shortest paths between mesh vertices
(`path_between_vertices()`) or connect a series of ordered points along
a mesh surface (`path_connect()`), optionally favouring ridges or
valleys. These functions can be used, for example, to trace the margins
of a flake scar or measure the length of a sinuous cutting edge in 3D
(`pathLength()`). A cached graph representation of the mesh
(`mesh_to_graph()`) significantly accelerates repeated queries.

Closed surface paths can also be used to segment meshes
(`mesh_segment_by_path()`). For example, the ventral surface of a flake
can be isolated to examine the morphology of the bulb of percussion
independently of the relief on the dorsal surface.

### Orientation and alignment of 3D data

Lithics3D provides several tools for orienting 3D data, including
alignment relative to one or two reference vectors (`rotate_v2v()` and
`orient_by_vectors()`) and orientation based on the principal components
of a closed contour (`mesh_orient_by_contour_pca()`). Meshes and
associated coordinates can also be recentered together
(`mesh_recenter()`).

These functions are useful for standardizing artifact orientation prior
to measurement, extracting comparable profiles and outlines, and
reducing certain 3D measurement problems to 2D. For example, a flake can
be oriented relative to the plane defined by its ventral margin before
examining the prominence of the bulb of percussion.

### Rasterization, thickness mapping and outline tracing

Thickness distributions across an artifact can be computed at a
user-specified resolution (`mesh_rasterize()`) or at a resolution
adapted to mesh vertex density (`mesh_tmap()`), and visualized using
`mesh_tmap_plot()`. The `mesh_rasterize()` function can also generate
depth maps and binary masks from oriented meshes.

Clockwise-oriented, closed outlines can be extracted from rasterized
meshes, thickness maps or binary masks (`trace_outline()`). These can be
used for 2D geometric morphometrics and for automating the measurement
of artifact dimensions such as maximum length and midpoint width.

### Surface area and volume

Lithics3D provides functions for measuring the surface area of open or
closed triangular meshes (`mesh_area()`) and the volume enclosed by
closed meshes (`mesh_volume()`), using double-precision arithmetic.
Combined with mesh segmentation, these functions can be used to measure,
for example, the surface area of a flake’s striking platform or the
relative areas of its dorsal and ventral surfaces.

### Ray tracing and mesh geometry

Ray tracing (`mesh_intersect_rays()`) can be used to locate points on
opposite faces of an artifact and measure thickness at selected
positions and in arbitrary directions. Lithics3D also provides functions
for matching coordinates to their nearest mesh vertices
(`coords_to_mesh()`).

### General-purpose 2D and 3D geometry

Lithics3D includes a collection of general-purpose geometric functions
for working with points, lines, curves, planes, polygons and spheres.
These can be used independently of the mesh processing functions to
develop custom measurements.

# Warnings and Disclaimers

## Mesh quality and cleanliness

Several functions are designed to work with meshes that meet the
following criteria. Using them on meshes that do not meet these criteria
**may yield incorrect results**. In brief, the meshes should be:

1.  **Uniformly sampled**: Several functions rely on mesh vertex
    distributions, and denser sampling of the mesh surface in some
    locations will bias the results. For instance, the `path_connect()`
    function will penalize sections with more mesh edges and tend to
    follow more sparsely sampled regions. The simplest ‘fix’ is to
    ensure meshes are uniformly sampled, for which purpose you may use
    `Rvcg::vcgIsotropicRemeshing()` after examining the current edge
    lengths with `Rvcg::vcgMeshres()`.

2.  **Sampled at sufficient resolution**: Several functions, including
    `edge_angles_cp()` and `mesh_tmap()` require meshes of sufficient
    resolution. For example, the accuracy of `edge_angles_cp()`
    correlates to the ratio of the requested distance from the edge (the
    `m.d` parameter) to average mesh edge size. In practice, ratios
    above 10 or so tend to result in very minor inaccuracies related to
    mesh resolution (other sources of inaccuracies exist, as per the
    function’s documentation).

3.  **Topologically clean**: Check meshes for non-manifold edges and
    vertices, duplicate and degenerate faces, unreferenced vertices,
    self-intersections and disconnected components (functions such as
    `trace_outline()` assume a single component is present).

4.  **Consistently wound**: Mesh faces (i.e., constituting triangles)
    should be consistently oriented (i.e., vertices specified in
    clockwise or counter-clockwise direction), and ideally outward
    facing (i.e., counter-clockwise orientation on closed meshes; for
    some functions, such as `edge_angles_yw()`, this is a mandatory
    requirement). For instance, `mesh_volume()` run on a mesh with two
    equal-volume components, one wound inward and the other outward,
    would return a volume of 0. To ensure proper face orientation on
    **single-component meshes**, you can use
    `Rvcg::checkFaceOrientation()` after running
    `Rvcg::vcgClean(sel = 7)` on the mesh (this will ensure winding is
    consistent; without this, the face orientation check may give
    incorrect results).

5.  **Complete**: While many functions can be used on open meshes,
    others assume the mesh is closed (i.e., not missing faces). For
    instance, missing surface data can result in incorrect thickness
    estimates when using `mesh_tmap()` or `mesh_rasterize()`.

6.  **Appropriately scaled and positioned**: Check the units and
    coordinate origin of the scan before choosing measurement distances
    or tracing surface paths.

## Units, scale and working ranges

Lithics3D uses the units of the mesh coordinates. For lithic artifacts,
millimeters are recommended. A measurement distance of `m.d = 3` (e.g.,
with `edge_angles_cp()`) then corresponds to 3 mm, and lengths, areas
and volumes are reported in mm, mm² and mm³, respectively. Edge angles
are reported in degrees. When converting units, rescale the mesh,
associated coordinates and distance arguments together, and be mindful
of the default parameter values when calling functions such as
`edge_angles_yw()`.

Rvcg, on which Lithics3D depends, uses single-precision floating-point
arithmetic for several mesh operations. Consequently, large coordinate
offsets (relative to mesh resolution) can result in substantial loss of
precision. To avoid this, center the mesh using `mesh_recenter()` prior
to operations such as path tracing with `path_connect()`, or thickness
mapping with `mesh_rasterize()`.

Note that precision may already be lost when importing meshes with large
coordinate offsets using `Rvcg::vcgImport()` or `Morpho::file2mesh()`.
Recentering after import cannot recover the lost precision. For
georeferenced scans, shift to a local origin before export.

Large coordinate offsets can also affect `mesh_volume()`, even when the
original coordinates retain double precision. For georeferenced meshes,
center the mesh with `mesh_recenter()` before calculating its volume.

The choice of units can affect the results of certain calculations,
notably curvature estimation, even when the mesh is centered at the
origin. For example, a 10 cm object represented by a mesh with an
average triangle edge length of 0.3 mm will have an average triangle
edge length of 0.0003 when expressed in meters. Although the geometry
and resolution of the mesh are identical in both cases, the latter can
result in incorrect estimates of surface curvature by
`Rvcg::vcgCurve()`, on which `path_connect()` and
`path_between_vertices()` depend for tracing ridges and valleys. For
example, when `demoFlake1` is expressed in meters rather than
millimeters, `Rvcg::vcgCurve()` (version 0.25) returns zero mean
curvature for approximately 65% of its vertices, compared with none when
expressed in millimeters. The weighting scheme used by Lithics3D to
preferentially follow ridges or valleys is itself also sensitive to the
choice of units.

Overall the following guidelines should be kept in mind:

- For ridge tracing, aim for a mean mesh edge length
  (`Rvcg::vcgMeshres(mesh)$res`) of approximately 0.01–1 mesh units. For
  large objects (e.g., site-scale scans), this may mean expressing
  meshes with mean edges of 1-5 mm in centimeters instead, or those with
  mean edge lengths of several centimeters in meters.

- In tests on the two demo flakes, ridge tracing was more robust to
  changes in scale and mesh resolution than valley tracing. For lithic
  artifacts, trace valleys in millimeters (e.g., convert micro-CT data
  from µm to mm).

- When working in units other than millimeters, explicitly specify
  distance arguments where appropriate. For instance, the default
  `radius = 3` in `edge_angles_yw()` assumes measurements in
  millimeters. Similarly, the default label distance in
  `poi_show_tags()` is 10 mesh units. Note also that the default Y-axis
  label in `mesh_tmap_plot()` assumes measurements in millimeters.

- For thickness mapping, consider using `mesh_rasterize()` in preference
  to `mesh_tmap()`. Although computationally more demanding,
  `mesh_rasterize()` computes thickness directly from the mesh surface
  at a user-specified resolution. The resolution of thickness maps
  generated by `mesh_tmap()` depends on mesh vertex density and the
  choice of measurement units, as grid cell widths are increased in
  increments of 0.1 mesh units.

As always, inspecting results is strongly encouraged; for instance, it
is recommended that a path traced with `path_connect()` be visualized
before using it to measure an edge or segment a mesh.

## A note on current status

> [!WARNING]
> This version (0.6.0) is the last release of the 0.x branch. The next release
> will be version 1.0.0, which will remove deprecated functions. In general,
> users should only expect minor cleanup with version 1.0.0 - no new features
> will be introduced, although there may be some bug fixes. Consequently, for
> all practical purposes you can treat this version as a functional equivalent
> to version 1.0.0 (aside from deprecated functions, of course), designed to
> give you the opportunity to safely upgrade existing scripts without having
> to give up on functional improvements accrued over the last three years.

This package incorporates functions written over a period of several
years. Some of these functions are far more experimental than others,
and there are many naming inconsistencies which are slowly being
resolved.

All functions added in or since v0.4.0 will continue working as
originally documented until version 1.0.0. Names marked as deprecated in
[NEWS](NEWS) will issue a warning until their removal in version 1.0.0.

Four functions now have permanent aliases. You can use either name
without a deprecation warning.

| Original name    | Permanent alias           |
|------------------|---------------------------|
| `edgeAngles()`   | `edge_angles_cp()`        |
| `mapOnMesh()`    | `coords_to_mesh()`        |
| `sPathConnect()` | `path_connect()`          |
| `sPathQuery()`   | `path_between_vertices()` |

Given the experimental nature of some of the functions included in this
package you are strongly encouraged to double check your results and
contact me for help or clarification, or better yet, open an issue (see
[Lithics3D Issues](https://github.com/cornelmpop/Lithics3D/issues))!
More generally, be mindful of the fact that this is still a work in
progress.

# Known uses and citations

Published work that used Lithics3D, or the code that became it:

- Feldmann, M. J., & Tabb, A. (2022). Cost-effective, high-throughput
  phenotyping system for 3D reconstruction of fruit form. *The Plant
  Phenome Journal*, *5*(1), Article e20029.
  <https://doi.org/10.1002/ppj2.20029>\
  Used `mesh_area()` and `mesh_volume()` (v0.4.2).
- Limballe, A. (2023). *Impact of Gaussian blur on perceptual-motor
  behaviour in boxing: A virtual reality assessment* \[Doctoral
  dissertation, Université Rennes 2\]. theses.fr.
  <https://doi.org/10.70675/80549e47z526az4294zbcb1zf35b88563fdd>\
  Used `mesh_volume()` (v0.4.2).
- Limballe, A., Kulpa, R., Vu, A., Mavromatis, M., & Bennett, S. J.
  (2022). Virtual reality boxing: Gaze-contingent manipulation of
  stimulus properties using blur. *Frontiers in Psychology*, *13*,
  Article 902043. <https://doi.org/10.3389/fpsyg.2022.902043>\
  Used `mesh_volume()` (v0.4.2).
- Pop, C. M., Archer, W., Rezek, Z., Lin, S., Weiß, M., Dogandžić, T., &
  McPherron, S. (2017). *The bilateral platform angle (BPA) and initial
  mass estimation for retouched flake tools* \[Poster presentation\].
  Paleoanthropology Society Annual Meeting, Vancouver, BC, Canada.
  <https://doi.org/10.13140/RG.2.2.17432.39683>.\
  The origin of `orient_by_vectors()`.
- Presnyakova, D., Braun, D. R., Conard, N. J., Feibel, C.,
  Harris, J. W. K., Pop, C. M., Schlager, S., & Archer, W. (2018). Site
  fragmentation, hominin mobility and LCT variability reflected in the
  early Acheulean record of the Okote Member, at Koobi Fora, Kenya.
  *Journal of Human Evolution*, *125*, 159–180.
  <https://doi.org/10.1016/j.jhevol.2018.07.008>\
  The edge-angle protocol that became `edge_angles_cp()` (originally
  `edgeAngles()`) is described in the supplementary information, section
  S.4.
- Weiss, M. (2020). The Lichtenberg Keilmesser – It’s all about the
  angle. *PLOS ONE*, *15*(10), Article e0239718.
  <https://doi.org/10.1371/journal.pone.0239718>\
  Used `edgeAngles()`, now also available as `edge_angles_cp()`.
- Weiss, M., Lauer, T., Wimmer, R., & Pop, C. M. (2018). The variability
  of the Keilmesser-concept: A case study from Central Germany. *Journal
  of Paleolithic Archaeology*, *1*(3), 202–246.
  <https://doi.org/10.1007/s41982-018-0013-y>\
  Thickness maps of landmark-oriented tools.

## Other works citing Lithics3D

Other published work that cites Lithics3D, whether or not it ran the
package (the uses above are not repeated):

- Delpiano, D. (2021). Antiche e moderne tecnologie: L’applicazione
  delle tecniche di rilevamento tridimensionale per la rappresentazione
  e l’analisi dei manufatti litici. *Archeologia e Calcolatori*,
  *32*(1), 43–62. <https://doi.org/10.19282/ac.32.1.2021.03>
- Falcucci, A., & Peresani, M. (2022). The contribution of integrated 3D
  model analysis to Protoaurignacian stone tool design. *PLOS ONE*,
  *17*(5), Article e0268539.
  <https://doi.org/10.1371/journal.pone.0268539>
- González-Varas, M., Lourdeau, A., Gonçalves, L., Lemos de Souza, R.,
  Teixeira Mendes, D., Beltrão de Oliveira, T., Furlaneto Silva, G.,
  Forestier, H., Romero, R., & Pérez-Balarezo, A. (2025).
  Techno-structural and 3-D geometric morphometric analysis applied for
  investigating the variability of Holocene unifacial tools in tropical
  Central Brazil. *PLOS ONE*, *20*(1), Article e0315746.
  <https://doi.org/10.1371/journal.pone.0315746>
- Hageneuer, S. (2024). A valuable contribution to automated analysis of
  palaeolithic artefacts \[Recommendation of the preprint “Linking
  scars: Topology-based scar detection and graph modeling of Paleolithic
  artifacts in 3D,” by F. Linsel, J. P. Bullenkamp, & H. Mara\]. *Peer
  Community in Archaeology*, Article 100413.
  <https://doi.org/10.24072/pci.archaeo.100413>
- Hallinan, E., & Cascalheira, J. (2025). Quantifying Levallois: A 3D
  geometric morphometric approach to Nubian technology. *Archaeological
  and Anthropological Sciences*, *17*(4), Article 88.
  <https://doi.org/10.1007/s12520-025-02199-2>
- Klein, K., Muller, A., Wohde, A., Gorelik, A. V., Heyd, V., Lämmel,
  R., Diekmann, Y., & Brami, M. (2025). An AI-assisted workflow for
  object detection and data collection from archaeological catalogues.
  *Journal of Archaeological Science*, *179*, Article 106244.
  <https://doi.org/10.1016/j.jas.2025.106244>
- Muller, A., Sharon, G., & Grosman, L. (2024). Automatic analysis of
  the continuous edges of stone tools reveals fundamental handaxe
  variability. *Scientific Reports*, *14*(1), Article 7422.
  <https://doi.org/10.1038/s41598-024-57450-y>
- Schunk, L., Cramer, A., Bob, K., Calandra, I., Heinz, G., Jöris, O., &
  Marreiros, J. (2023). Enhancing lithic analysis: Introducing
  3D-EdgeAngle as a semi-automated 3D digital method to systematically
  quantify stone tool edge angle and design. *PLOS ONE*, *18*(11),
  Article e0295081. <https://doi.org/10.1371/journal.pone.0295081>
- Wyatt-Spratt, S. (2022). After the revolution: A review of 3D
  modelling as a tool for stone artefact analysis. *Journal of Computer
  Applications in Archaeology*, *5*(1), 215–237.
  <https://doi.org/10.5334/jcaa.103>
- Yezzi-Woodley, K., Calder, J., Olver, P. J., Cody, P., Huffstutler,
  T., Terwilliger, A., Melton, J. A., Tappen, M., Coil, R., &
  Tostevin, G. (2021). The virtual goniometer: Demonstrating a new
  method for measuring angles on archaeological materials using
  fragmentary bone. *Archaeological and Anthropological Sciences*,
  *13*(7), Article 106. <https://doi.org/10.1007/s12520-021-01335-y>

## Presentations and workshops

- O’Higgins, P., Bastir, M., & Pop, C. M. (2026, November 2–4).
  *Geometric morphometrics for archaeologists: Concepts and practical
  applications* \[Workshop\]. Training in Frontier Archaeology (TIFA),
  Interdisciplinary Center for Archaeology and the Evolution of Human
  Behaviour (ICArEHB), Universidade do Algarve, Faro, Portugal.
  <https://web.archive.org/web/20261007051456/https://www.icarehb.com/icarhub/tifa/geom-morph/>\
  Hands-on sessions on R used Lithics3D.
- Pop, C. (2019, April 23–27). *3D stone tool analysis in R: An
  introduction to the Lithics3D package* \[Conference presentation\].
  Computer Applications and Quantitative Methods in Archaeology (CAA)
  2019, Kraków, Poland. <https://doi.org/10.13140/RG.2.2.33509.76003>\
  Recording: TALE: The Archaeology Lecture E-library. (2020, October
  30). *3D stone tool analysis in R: An introduction to the Lithics3D
  package* \[Video\]. YouTube.
  <https://www.youtube.com/watch?v=Pce_KRbuD98>
- Pop, C. M. (2019, April 10–14). *Lithics3D: An R package for lithic
  analysis* \[Paper presentation\]. 84th Annual Meeting of the Society
  for American Archaeology, Albuquerque, NM, United States.
- Weiss, M., & Pop, C. M. (2023, February 11). *Introduction to R
  package ‘Lithics3D’* \[Workshop presentation\]. Workshop on Good
  Statistical Practice in Archaeology, Australasian Research Cluster for
  Archaeological Science (ARCAS), online.
