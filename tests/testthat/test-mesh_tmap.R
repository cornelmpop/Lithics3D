# Test that the function throws an error when base.res <= 0
test_that("mesh_tmap throws an error when base.res <= 0", {
  mesh <- demoFlake1$mesh
  expect_error(mesh_tmap(mesh, base.res = 0, ld.cutoff = 0.5),
               "Error: 'base.res' must be greater than zero")
})

# Test that the function throws an error when ld.cutoff is less than zero
test_that("mesh_tmap throws an error when ld.cutoff is not between 0 and 1", {
  mesh <- demoFlake1$mesh
  expect_error(mesh_tmap(mesh, base.res = 1, ld.cutoff = -0.5),
               "Error: 'ld.cutoff' must be between 0 and 1")
})

# Test that the function throws an error when ld.cutoff is >= 1
test_that("mesh_tmap throws an error when ld.cutoff is not between 0 and 1", {
  mesh <- demoFlake1$mesh
  expect_error(mesh_tmap(mesh, base.res = 1, ld.cutoff = 1),
               "Error: 'ld.cutoff' must be between 0 and 1")
})

# b026: Ensure that the ld.cutoff parameter works as expected/documented.
test_that("mesh_tmap uses the ld.cutoff parameter correctly", {

  ## Create a minimal mesh with known properties - note that this relies
  ## on the fact that mesh_tmap only considers vertices.
  #vb <- expand.grid(x = 0:24, y = 0:24, z = c(1, 2))
  #vb[vb$z == 2, c("x", "y")] <- vb[vb$z == 2, c("x", "y")] + 0.5
  
  ## Triangles on the bottom and top.
  #i <- as.vector(outer(1:24, (0:23) * 25, "+"))
  #it <- cbind(rbind(i, i + 1, i + 25), rbind(i + 25, i + 1, i + 26))
  #it <- cbind(it, it + 625)
  
  ## Triangles connecting the perimeter of the two surfaces.
  #a <- c(1:25, seq(50, 625, 25), 624:601, seq(576, 26, -25))
  #b <- c(a[-1], a[1])
  #it <- cbind(it, rbind(a, b, a + 625), rbind(a + 625, b, b + 625))
  #mesh <- rgl::tmesh3d(vertices = rbind(t(as.matrix(vb)), 1), indices = it)
  #saveRDS(mesh, "tests/testthat/testdata/thickness_box.rds")
  
  mesh <- readRDS(test_path("testdata", "thickness_box.rds"))
  
  # Width 1.8 is the first with fewer than 10% sparse cells.
  # Width 1.9 is needed to bring that proportion below 5%.
  expect_equal(mesh_tmap(mesh, 1.1, 0.10)$res, 1.8)
  expect_equal(mesh_tmap(mesh, 1.1, 0.05)$res, 1.9)
})

# Ensure the output matches expectations
test_that("mesh_tmap returns expected thickness values", {
  
  # Load the 1-unit thick box mesh:
  mesh <- readRDS(test_path("testdata", "thickness_box.rds"))
  
  # Ensure the output matches expectations
  tm <- mesh_tmap(mesh, 1.1, 0.05)
  expect_true(all(tm$tmap$thickness == 1))

  # The previous test was an exact test for accuracy, but the following
  # test also ensures an implementation simply returning 1 would break, for
  # example (and, of course, it provides an approximation for a curved
  # surface).
  tm <- mesh_tmap(demoSphere, base.res = 0.1, ld.cutoff = 0.05)
  center <- which.min(tm$tmap$xpos^2 + tm$tmap$ypos^2)
  
  expect_lte(abs(tm$tmap$thickness[center] - 2), 0.2)
})

test_that("mesh_tmap preserves valid resolution and positions cells correctly",
{
  mesh <- readRDS(test_path("testdata", "thickness_box.rds"))
  tm <- mesh_tmap(mesh, base.res = 1.9, ld.cutoff = 0.05)
  
  # The starting width already satisfies the cutoff.
  expect_equal(tm$res, 1.9)
  expect_equal(nrow(tm$tmap), 169L)
  
  # Sort explicitly
  cells <- as.data.frame(tm$tmap)
  cells <- cells[order(cells$GDIM1, cells$GDIM2), ]
  
  # A complete 13-by-13 grid.
  expect_equal(cells$GDIM1, rep(0:12, each = 13))
  expect_equal(cells$GDIM2, rep(0:12, times = 13))
  
  centers <- seq(0.95, 23.75, by = 1.9)
  expect_equal(cells$xpos, rep(centers, each = 13))
  expect_equal(cells$ypos, rep(centers, times = 13))
  
  # Check that xpos.n and ypos.n are correctly centered and scaled.
  # There are six steps from the center to either edge with this setup.
  # Dividing by 6*sqrt(2) puts the corners one unit from the origin.
  normalized <- (-6:6) / (6 * sqrt(2))
  expect_equal(cells$xpos.n, rep(normalized, each = 13))
  expect_equal(cells$ypos.n, rep(normalized, times = 13))
})


# Test the plotting function:
test_that("mesh_tmap_plot accepts mesh_rasterize thickness output", {
  data(demoSurface)
  raster <- mesh_rasterize(demoSurface, width = 5, height = 7, padding = 1,
                           thickness = TRUE, ref_z = 0) 
  
  expected <- data.frame(xpos = c(2.66666666666667, 2.66666666666667,
                                  2.66666666666667, 8, 8, 8, 13.3333333333333,
                                  13.3333333333333, 13.3333333333333),
                         ypos = c(2.66666666666667, 8, 13.3333333333333, 2.66666666666667, 8,
                                  13.3333333333333, 2.66666666666667, 8, 13.3333333333333),
                         thickness = c(2.14397335020042, 2.72853675191132, 2.35791001102263,
                                       2.93111001512021, 3.40000004825675, 2.57294006572424,
                                       1.85011334050064, 1.82280994202376, 1.8983000206627))

  plot <- mesh_tmap_plot(raster, font_size = 12)
  expect_s3_class(plot, "ggplot")
  expect_equal(plot$data, expected, tolerance = 1e-6)
  expect_equal(nrow(ggplot2::ggplot_build(plot)$data[[1]]), 9)
})

test_that("mesh_tmap_plot rejects raster output without thickness", {
  data(demoSurface)
  
  raster <- mesh_rasterize(demoSurface, width = 5, height = 7, padding = 1,
                           thickness = FALSE)
  
  expect_error(mesh_tmap_plot(raster, font_size = 12),
               "Rasterized mesh does not contain thickness values.",
               fixed = TRUE)
})

# This potential issue was discovered during a code audit, so to guard against
# this coming up again...
test_that("mesh_tmap_plot preserves resolution for a single raster cell", {
  
  raster <- mesh_rasterize(demoSphere, width = 3, height = 3, padding = 1)
  
  plot <- mesh_tmap_plot(raster, font_size = 12)
  cells <- ggplot2::ggplot_build(plot)$data[[1]]
  
  expect_equal(nrow(cells), 1L)
  expect_equal(cells$xmax - cells$xmin, raster$res)
  expect_equal(cells$ymax - cells$ymin, raster$res)
})