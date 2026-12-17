test_that("edgesOnPlane works as expected", {

  # Use the included demoSphere for this example:
  data(demoSphere)
  mesh <- demoSphere

  # Prepare data required by the function:
  p <- data.frame(x = c(0, 1, 1), y = c(0, 1, 0), z = c(0, 0.5, 0.5))
  mvb <- t(mesh$vb)
  medges <- Rvcg::vcgGetEdge(mesh)

  # Identify edges intersected by the plane (i.e., edges of interest, or eoi):
  eoi <- edgesOnPlane(p, mvb, medges)
  expect_equal(eoi, c(1, 5, 7, 15, 34, 35, 36 , 38, 54, 68,
                      69, 70, 79, 84, 86, 87, 92, 101, 111,
                      114, 115, 124, 125, 128, 135, 136, 151,
                      155, 163, 164))

  # No intersecting edges:
  expect_equal(length(edgesOnPlane(p, mvb, medges[2:3, ])), 0)

  # Invalid input:
  expect_error(edgesOnPlane(NA, mvb, medges))
  expect_error(edgesOnPlane(c(1, 2, 3, 4), mvb, medges))
  # You cannot have an edge defined by a single point.
  expect_equal(length(edgesOnPlane(p, mvb[1, , drop = FALSE], medges)), 0)
  expect_equal(length(edgesOnPlane(p, mvb, data.frame())), 0)
})

# When the plane passes through a vertex of the segment, the results may
# differ based on plane orientation. This is a low severity issue, but should
# be addressed.
test_that("edgesOnPlane includes endpoint hits in either plane orientation", {
  plane <- rbind(c(0, 0, 0), c(1, 0, 0), c(0, 1, 0))
  vertices <- rbind(c(0, 0, -1, 1), c(1, 0, 0, 1), c(0, 0, 1, 1))
  edges <- data.frame(vert1 = c(1, 2, 1), vert2 = c(2, 3, 3))
  
  # Edges 1 and 2 touch z = 0 at vertex 2. Edge 3 crosses it.
  expect_equal(edgesOnPlane(plane, vertices, edges), 1:3)
  expect_equal(edgesOnPlane(plane[3:1, ], vertices, edges), 1:3)
})