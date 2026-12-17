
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

#### **Warning**: A note on current status

This package incorporates functions written over a period of several
years. Some of these functions are far more experimental than others,
and there are many naming inconsistencies which are slowly being
resolved. You can expect function names to change without notice, but
all functions added in or since the v0.4.0 release will continue working
as originally documented until version 1 of the package.

Given the experimental nature of some of the functions included in this
package you are strongly encouraged to double check your results and
contact me for help or clarification, or better yet, open an issue (see
[Lithics3D Issues](https://github.com/cornelmpop/Lithics3D/issues))!
More generally, be mindful of the fact that this is very much a work in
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
