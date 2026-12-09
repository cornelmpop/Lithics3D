# Should be able to accept matrix-like objects, not just matrices.
test_that("edgeAngles accepts matrix-like coordinates", {

  path <- t(demoSphere$vb)[c(20, 8, 45), 1:3]

  expect_equal(edgeAngles(demoSphere, as.data.frame(path), 0.4),
               edgeAngles(demoSphere, path, 0.4))
  expect_equal(edgeAngles(demoSphere, as.data.table(path), 0.4),
               edgeAngles(demoSphere, path, 0.4))
})

# Test that the returned values match theoretical expectations:
test_that("edgeAngles returns accurate values", {

  ## Define a spheroid of known properties, and a deformation
  ## to apply:
  a <- 100 # Equatorial radius
  b <- 20 # Polar radius
  #amplitude <- a * tan(pi / 6) / 4  # Four waves, maximum inclination 30 deg.
  
  ## Create a dense sphere; normalize vertices to unit radius.
  #spheroid <- Rvcg::vcgSphere(subdivision = 6, normals = FALSE)
  #xyz <- spheroid$vb[1:3, ]
  #xyz <- sweep(xyz, 2, sqrt(colSums(xyz^2)), "/")
  
  ## Deform (i.e., 'flatten') the sphere by scaling X/Y to radius a and Z to
  ## radius b.
  #spheroid$vb[1:3, ] <- diag(c(a, a, b)) %*% xyz
  #spheroid <- Rvcg::vcgUpdateNormals(spheroid)
  
  ## Apply a smooth vertical deformation.
  ## At the equator, this equals amplitude * sin(4 * theta).
  ## Displacement tapers to zero towards the polar axis.
  #wavy <- spheroid
  #x <- wavy$vb[1, ]
  #y <- wavy$vb[2, ]
  #wavy$vb[3, ] <- wavy$vb[3, ] + 4 * amplitude * x * y * (x^2 - y^2) / a^4
  #wavy <- Rvcg::vcgUpdateNormals(wavy)
  
  ## Save in the current working directory.
  #saveRDS(spheroid, "tests/testthat/testdata/spheroid.rds")
  #saveRDS(wavy, "tests/testthat/testdata/spheroid_four_waves.rds")
  spheroid <- readRDS(test_path("testdata", "spheroid.rds"))
  wavy_spheroid <- readRDS(test_path("testdata", "spheroid_four_waves.rds"))
  
  
  # Check expectations against the simple spheroid:
  # 1. Define three equatorial points at -0.1, 0, and 0.1 radians.
  # The middle point, (100, 0, 0), is where the angle will be measured.
  theta <- c(-0.1, 0, 0.1)
  path <- cbind(100 * cos(theta), 100 * sin(theta), 0)
  
  # 2. Define a measurement distance
  d = 5
  
  # 3. Calculate expected angle - inward displacement of the two measurement
  #    points from the edge.
  u <- d^2 / (b^2 / a + sqrt((b^2 / a)^2 + (1 - b^2 / a^2) * d^2))
  expected_angle <- 2 * acos(u / d) * 180 / pi
  
  ea_test <- edgeAngles(spheroid, path, m.d = d)
  #edge_angles_vis3d(ea_test, show_mesh = spheroid, show_pois = path)
  
  angle <- as.numeric(ea_test[[1]]$angle)
  
  # Analytic angle; allow 0.2 degrees for mesh approximation.
  expect_lt(abs(angle - expected_angle), 0.2)
  
  # Check expectations against the wavy spheroid:
  slope <- tan(pi / 6)
  amplitude <- a * slope / 4
  
  # Three nearby points on the wavy equator, centred on (100, 0, 0).
  theta <- c(-0.01, 0, 0.01)
  path <- cbind(a * cos(theta), a * sin(theta), amplitude * sin(4 * theta))
  
  # The deformation used to create the mesh.
  warp <- function(x, y) {
    4 * amplitude * x * y * (x^2 - y^2) / a^4
  }
  surf_eq <- function(u) {
    x <- a - u
    z <- sqrt((d^2 - u^2) / (1 + slope^2))
    y <- -slope * z
    x^2 / a^2 + y^2 / a^2 + (z - warp(x, y))^2 / b^2 - 1
  }
  u <- uniroot(surf_eq, c(0, d), tol = 1e-12)$root
  expected_angle <- 2 * acos(u / d) * 180 / pi
  
  ea_test <- edgeAngles(wavy_spheroid, path, m.d = d)
  expect_lt(abs(ea_test[[1]]$angle - expected_angle), 0.25)
})

# Test with a pyramid
test_that("edgeAngles matches analytical angle on a pyramid", {
  
  ## Square pyramid: 50 × 50 mm base, 50 mm high.
  vertices <- rbind(c(-25, -25, 0), c(25, -25, 0),
                    c(25, 25, 0), c(-25, 25, 0), c(0, 0, 50))
  faces <- rbind(c(1, 2, 5), c(2, 3, 5), c(3, 4, 5), c(4, 1, 5),
                 c(1, 3, 2), c(1, 4, 3))
  
  ## Split each triangle into four, sharing midpoints between neighbours.
  for (level in 1:6) {
    edges <- rbind(faces[, c(1, 2)], faces[, c(2, 3)], faces[, c(3, 1)])
    key <- paste(pmin(edges[, 1], edges[, 2]), pmax(edges[, 1], edges[, 2]))
    unique_edges <- edges[!duplicated(key), ]
    mid <- matrix(match(key, unique(key)) + nrow(vertices), ncol = 3)
    
    vertices <- rbind(vertices,
           (vertices[unique_edges[, 1], ] + vertices[unique_edges[, 2], ]) / 2)
    
    faces <- rbind(cbind(faces[, 1], mid[, 1], mid[, 3]),
                   cbind(mid[, 1], faces[, 2], mid[, 2]),
                   cbind(mid[, 3], mid[, 2], faces[, 3]), mid)
  }
  
  pyramid <- rgl::tmesh3d(t(vertices), t(faces), homogeneous = FALSE)
  pyramid <- Rvcg::vcgUpdateNormals(pyramid)
  saveRDS(pyramid, "tests/testthat/testdata/pyramid.rds")
  
  # TODO: Add test code.
  
  
})


test_that("edgeAngles matches the analytic gear angles", {
  
  # Wavy spheroid defs:
  a <- 100
  b <- 20
  d <- 5
  amplitude <- a * tan(pi / 6) / 4
  warp <- function(x, y) 4 * amplitude * x * y * (x^2 - y^2) / a^4
  
  # Add 20 radial teeth to the existing wavy spheroid.
  gear <- readRDS(test_path("testdata", "spheroid_four_waves.rds"))
  theta <- atan2(gear$vb[2, ], gear$vb[1, ])
  scale <- (90 + 10 * cos(20 * theta)) / a
  gear$vb[1:2, ] <- sweep(gear$vb[1:2, ], 2, scale, "*")
  gear <- Rvcg::vcgUpdateNormals(gear)
  
  # Coordinates along the gear's equatorial edge.
  edge <- function(t) {
    r <- 90 + 10 * cos(20 * t)
    cbind(r * cos(t), r * sin(t), amplitude * sin(4 * t))
  }
  
  # Nine measurement locations, plus one supporting point at each end.
  theta <- (0:8) * pi / 160
  path <- edge((-1:9) * pi / 160)
  result <- edgeAngles(gear, path, m.d = d)
  actual <- vapply(result, function(x) as.numeric(x$angle), numeric(1))
  
  # Let's visualize:
  #edge_angles_vis3d(result, show_mesh = gear, show_pois = path)
  
  expected <- vapply(theta, function(t) {
    r <- 90 + 10 * cos(20 * t)
    dr <- -200 * sin(20 * t)
    
    # Exact tangent to the edge.
    tangent <- c(dr * cos(t) - r * sin(t),
                 dr * sin(t) + r * cos(t),
                 4 * amplitude * cos(4 * t))
    tangent <- tangent / sqrt(sum(tangent^2))
    
    # Inward and upward directions in the perpendicular cutting plane.
    inward <- c(-r * cos(t) - dr * sin(t),
                -r * sin(t) + dr * cos(t), 0) / sqrt(r^2 + dr^2)
    up <- c(0, 0, 1) - tangent[3] * tangent
    up <- up / sqrt(sum(up^2))
    
    # Evaluate the surface equation around the measurement circle.
    surface <- function(phi) {
      p <- as.numeric(edge(t)) +
        d * (cos(phi) * inward + sin(phi) * up)
      
      # Undo the radial deformation to recover spheroid coordinates.
      scale <- (90 + 10 * cos(20 * atan2(p[2], p[1]))) / a
      x <- p[1] / scale
      y <- p[2] / scale
      (x^2 + y^2) / a^2 + (p[3] - warp(x, y))^2 / b^2 - 1
    }
    
    # Surface intersections give the two rays defining the angle.
    lower <- uniroot(surface, c(-pi, 0), tol = 1e-12)$root
    upper <- uniroot(surface, c(0, pi), tol = 1e-12)$root
    acos(cos(upper - lower)) * 180 / pi
  }, numeric(1))
  
  expect_length(actual, 9)
  expect_true(all(abs(actual - expected) < 10))
})


