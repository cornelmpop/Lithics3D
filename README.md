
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

The included functions can be divided into three broad categories:

- High-level functions for (semi-)automatic segmentation and analysis of
  meshes *qua* archaeological artifacts (e.g. utilities for
  automatically measuring edge angles, mapping artifact thickness).

- Low-level functions for working with meshes as geometric objects.
  These functions are meant to provide the building blocks required to
  implement more complex functionality.

- Interactive functions for visual mesh processing (e.g., selecting
  points and paths of interest on the object’s surface).

Lithics3D has been used in published research since 2017, in archaeology
and beyond (e.g., plant phenotyping and virtual-reality psychology). As
of December 17, 2026 it was used or cited in at least 17 works; see the
[Known uses and citations](#known-uses-and-citations) section below.

#### **Warning**: A note on current status

This package incorporates functions written over a period of several
years. Some of these functions are far more experimental than others,
and there are many naming inconsistencies which are slowly being
resolved.

Four functions now have permanent aliases. You can use either name
without a deprecation warning.

| Original name    | Permanent alias           |
|------------------|---------------------------|
| `edgeAngles()`   | `edge_angles_cp()`        |
| `mapOnMesh()`    | `coords_to_mesh()`        |
| `sPathConnect()` | `path_connect()`          |
| `sPathQuery()`   | `path_between_vertices()` |

All functions added in or since v0.4.0 will continue working as
originally documented until version 1.0.0. Names marked as deprecated in
[NEWS](NEWS) will issue a warning until their removal in version 1.0.0.

Given the experimental nature of some of the functions included in this
package you are strongly encouraged to double check your results and
contact me for help or clarification, or better yet, open an issue (see
[Lithics3D Issues](https://github.com/cornelmpop/Lithics3D/issues))!
More generally, be mindful of the fact that this is still a work in
progress.

## Getting started

### Installation

If you haven’t done so already, install devtools in R:

``` r
install.packages("devtools")
```

Once devtools is available you can install Lithics3D from GitHub with
either of the following procedures:

1.  directly from GitHub with the following R commands:

``` r
require(devtools)
install_github("cornelmpop/Lithics3D", dependencies=T, build_vignettes=T)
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
require(devtools)
install_local("Lithics3D-master.zip")
```

### Using Lithics3D

For basic information about the package, including a list of available
functions and data, please load the package and consult the manual:

``` r
library(Lithics3D)
?Lithics3D
```

You should also explore the available vignette (a work in progress!) or
contribute your own (contributions are very welcome!). To view the
Lithics3D vignette:

``` r
vignette("Lithics3D")
```

## Known uses and citations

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

### Works citing Lithics3D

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

### Presentations and workshops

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
