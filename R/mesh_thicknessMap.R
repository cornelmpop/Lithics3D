#' @title Generate a thickness map for an oriented mesh
#' @description
#' `r lifecycle::badge("stable")`
#'
#' Generates a thickness map of an oriented triangular mesh
#' by assigning its vertices to cells on an XY grid and estimating thickness
#' along the Z axis.
#'
#' @details
#' For each occupied grid cell, thickness is estimated as the difference between
#' the maximum and minimum Z coordinates of its assigned vertices.
#'
#' Because thickness is calculated from mesh vertices rather than surface
#' intersections, the accuracy of the estimate depends on the density and
#' distribution of vertices within each cell.
#'
#' As small cells containing few vertices can yield unreliable estimates, the
#' function adjusts the grid-cell width until the proportion of occupied cells
#' containing fewer than five vertices is less than or equal to `ld.cutoff`.
#' Starting at `base.res`, the cell width is increased in increments of 0.1 mesh
#' units, and therefore the final grid resolution may be coarser than requested.
#'
#' For a computationally more demanding but exact alternative, see
#' [mesh_rasterize()]
#'
#' @param mesh.o An oriented mesh3d object; the grid will lie on XY and
#' thickness will be measured along Z.
#' @param base.res Positive numeric value specifying the initial grid-cell
#'   width, in mesh units.
#' @param ld.cutoff Numeric threshold value (0 <= ld.cutoff < 1) used to
#' determine the maximum proportion of occupied grid cells that may have fewer
#' than 5 mesh vertices assigned to them. Smaller values impose a stricter
#' minimum-density criterion and may result in larger grid cells than requested
#' through `base.res`.
#' @return A list with the following elements:
#'   \item{res}{Final grid-cell width of the thickness map, in mesh units.}
#'   \item{tmap}{Thickness map. A data frame object with the following columns:
#'   GDIM1, GDIM2, thickness, xpos, ypos, xpos.n, ypos.n. Thickness values are
#'   given in mesh units, and only occupied cells appear in the output.}
#' @note
#' - For correctly positioned grid cells, center the mesh around the origin
#'   before calling this function. A known issue in addGridInfo() affects
#'   meshes whose minimum X or Y coordinate is positive.
#' - The xpos and ypos columns give the X and Y coordinates of the grid-cell
#'    centers.
#' - The xpos.n and ypos.n columns contain the coordinates from the xpos and
#'    ypos columns centered on (x = 0, y = 0) and normalized to a maximum
#'    distance of 1 from the origin (i.e., x = 0, y = 0).
#' - If the thickness map contains only one occupied cell, the
#'   normalized coordinates `xpos.n` and `ypos.n` are undefined
#'   and will be returned as `NaN`.
#'
#' @examples
#' data(demoFlake1)
#'
#' # Align the mesh with its principal axes:
#' mesh <- Morpho::pcAlign(demoFlake1$mesh)
#'
#' # Generate a thickness map, allowing up to 5% sparse cells:
#' tm <- mesh_tmap(mesh, base.res = 0.3, ld.cutoff = 0.05)
#'
#' tm$res # Final grid-cell width
#' head(tm$tmap) # Cell locations and thickness estimates
#' @template rasterize
#' @seealso
#' * [addGridInfo()] for details on grid indexing.
#' @export
mesh_tmap <- function(mesh.o, base.res, ld.cutoff) {

  # Check input (issue #23 under Lithics3D_project)
  if (base.res <= 0) {
    stop("Error: 'base.res' must be greater than zero")
  }
  if (ld.cutoff < 0 || ld.cutoff >= 1) {
    stop("Error: 'ld.cutoff' must be between 0 and 1")
  }
  # Prevent infinite loops
  if (ncol(mesh.o$vb) < 5) {
    stop("Error: The mesh must be comprised of at least five vertices.")
  }

  m.pts <- data.table(t(mesh.o$vb)[, 1:3])
  names(m.pts) <- c("x", "y", "z")

  # Setting data.table vars to NULL to appease R CMD check:
  GDIM1 <- NULL
  GDIM2 <- NULL
  z <- NULL

  # Make sure we have enough data points (at least 5) given the mesh resolution
  low.d <- 1
  c.res <- base.res
  while (low.d > ld.cutoff) {
    gridded <- addGridInfo(as.data.frame(m.pts), c.res, c(1, 2))

    cell_counts <- data.table(gridded$coords)[, .N, by = c("GDIM1", "GDIM2")]
    low.d <- sum(cell_counts$N < 5) / nrow(cell_counts)
    if (low.d > ld.cutoff) {
      c.res <- c.res + 0.1
    }
  }

  # Make tmaps
  vertices <- data.table(gridded$coords)
  tmap <- vertices[, list(thickness = abs(max(z) - min(z))),
                   by = list(GDIM1, GDIM2)]
  tmap$xpos <- min(vertices[, 1, with = FALSE]) + (tmap$"GDIM1" * c.res) +
    (c.res / 2)
  tmap$ypos <- min(vertices[, 2, with = FALSE]) + (tmap$"GDIM2" * c.res) +
    (c.res / 2)

  # Center on zero and normalize scale on thickness maps:
  tm.offset <- c(mean(tmap$xpos), mean(tmap$ypos))
  tm.c <- sweep(tmap[, c("xpos", "ypos"), with = FALSE], 2, tm.offset)
  tm.maxd <- max(sqrt(tm.c[, 1] ^ 2 + tm.c[, 2] ^ 2))
  tm.n <- tm.c / tm.maxd # Normalize to max dist of 1.
  names(tm.n) <- c("xpos.n", "ypos.n")

  return(list(res = c.res, tmap = cbind(tmap, tm.n)))
}

#' @title Plot thickness map
#' @description Plots a given thickness map with some sensible defaults using
#' [ggplot2::ggplot]
#'
#' @details
#' `r lifecycle::badge("experimental")`
#'
#' When plotting a thickness map as output by [mesh_tmap()], data are drawn as
#' points using coordinates stored in mesh units in the `xpos` and `ypos`
#' columns. When the input is a rasterized mesh created with [mesh_rasterize()],
#' they are drawn as filled cells, with NA and NaN cells being omitted.
#'
#' Colour scales are fitted independently for each plot, so identical colours
#' can indicate different thicknesses across different plots.
#'
#' @author Cornel M. Pop
#' @param tmap A thickness map corresponding to the `$tmap` component of the
#' output of the [mesh_tmap()] function, or the output of [mesh_rasterize()]
#' when called with `thickness = TRUE`.
#' @param font_size A numeric value specifying the font size argument for the
#' [ggplot] theme.
#' @param x.label A text to be used to label the x axis
#' @param y.label A text to be used to label the y axis. Note that the default
#' specifies mesh units in mm, which need not be the case.
#' @param annot An annotation to be added to the resulting graph inside the
#' upper-right corner. Defaults to 'A'.
#' @param legend A text to be used as the plot's legend.
#' @return A ggplot object, ready to be plotted.
#' @examples
#' # Plot the data frame produced by mesh_tmap()
#' tmap <- mesh_tmap(demoSphere, base.res = 1, ld.cutoff = 0.2)
#' mesh_tmap_plot(tmap$tmap, font_size = 12, x.label = "x-axis",
#'                y.label = "y-axis", annot = paste("res:", tmap$res))
#'
#' # Plot the complete output from mesh_rasterize()
#' raster <- mesh_rasterize(demoSphere, width = 20, height = 20,
#'                          padding = 1, thickness = TRUE)
#' mesh_tmap_plot(raster, font_size = 12, x.label = "x-axis",
#'                y.label = "y-axis",
#'                annot = paste("res:", round(raster$res, 2)))
#' @template rasterize
#' @concept visualise
#' @export
mesh_tmap_plot <- function(tmap, font_size,
                           y.label = "PC2 (mm)",
                           x.label = "",
                           annot = "A",
                           legend = "Thickness") {

  # Check if the input is in fact the output of mesh_rasterize instead of
  # regular mesh_tmap output
  raster_input <- is.list(tmap) &&
    all(c("mask", "centers_x", "centers_y") %in% names(tmap))
  
  if (raster_input) {
    if (!"thickness" %in% names(tmap)) {
      stop("Rasterized mesh does not contain thickness values.")
    }
    
    cell_size <- tmap$res
    occupied <- which(!is.na(tmap$thickness), arr.ind = TRUE)
    tmap <- data.frame(xpos = tmap$centers_x[occupied[, "col"]],
                       ypos = tmap$centers_y[occupied[, "row"]],
                       thickness = tmap$thickness[occupied])
  }


  jet.colors <- grDevices::colorRampPalette(c("#00007F", "blue", "#007FFF",
                                   "cyan", "#7FFF7F", "yellow", "#FF7F00",
                                   "red", "#7F0000"))

  plot <- ggplot(data.frame(tmap), aes(x = .data$xpos,
                                       y = .data$ypos))


  if (raster_input) {
    plot <- plot + geom_tile(aes(fill = .data$thickness),
                             width = cell_size, height = cell_size) +
            scale_fill_gradientn(colours = jet.colors(7),
                                 name = paste(legend, "\n", sep = ""))
  } else {
    plot <- plot + geom_point(aes(color = .data$thickness)) +
            scale_color_gradientn(colours = jet.colors(7),
                                  name = paste(legend, "\n", sep = ""))
  }

  return(plot +
           theme(panel.background = element_rect(fill = "white",
                                                 colour = "black"),
                 panel.grid.minor = element_blank(),
                 panel.grid.major = element_blank(),
                 plot.margin = unit(c(0.7, 2, -15, 7), "mm"),
                 text = element_text(size = font_size),
                 axis.text.x = element_text(colour = "black", size = font_size),
                 axis.title.x = element_text(vjust = 2.2),
                 axis.title.y = element_text(vjust = 1.2),
                 axis.text.y = element_text(colour = "black",
                                            size = font_size)) +
           ylab(y.label) + xlab(x.label) +
           annotate("text", x = Inf, y = Inf, label = c(annot), hjust = 1.6,
                    vjust = 1.6, colour = "black") +
           coord_fixed())
}
