# Should be able to accept matrix-like objects, not just matrices.
test_that("edgeAngles accepts matrix-like coordinates", {

  path <- t(demoSphere$vb)[c(20, 8, 45), 1:3]

  expect_equal(edgeAngles(demoSphere, as.data.frame(path), 0.4),
               edgeAngles(demoSphere, path, 0.4))
  expect_equal(edgeAngles(demoSphere, data.table::as.data.table(path), 0.4),
               edgeAngles(demoSphere, path, 0.4))

  # Additional non-numeric columns must not affect the measurements.
  # This issue was discovered during code review for the v0.6.0 release.
  labelled <- data.frame(path, label = c("a", "b", "c"))
  expect_equal(edgeAngles(demoSphere, labelled, 0.4),
               edgeAngles(demoSphere, path, 0.4))
})

# Multiple measurement distances are not a documented feature, yet are
# accepted and produce the wrong results. This is to guard against
# a regression - it may be taken out later, if multiple measurement distances
# start being supported.
test_that("edgeAngles rejects multiple measurement distances", {
  path <- t(demoSphere$vb[1:3, c(20, 8, 45)])
  
  # Otherwise both angles can be computed from the first sphere's
  # intersections.
  expect_error(edgeAngles(demoSphere, path, m.d = c(0.2, 0.5)), "m\\.d")
})

# Test that the returned values match theoretical expectations:
test_that("edgeAngles returns accurate values with a spheroid", {
  spheroid_data <- readRDS(test_path("testdata", "spheroid.rds"))

  # 1. Load parameters and define a measurement distance. A setting of 10 works
  #.   well with the limited resolution (the degree of accuracy depends on the
  #.   ratio of d to average edge length)
  a <- spheroid_data$er
  b <- spheroid_data$pr
  d <- 10

  # Check expectations against the simple spheroid:
  # 1. Define three equatorial points at -0.1, 0, and 0.1 radians.
  # The middle point, (a, 0, 0), is where the angle will be measured.
  theta <- c(-0.1, 0, 0.1)
  path <- cbind(a * cos(theta), a * sin(theta), 0)

  u <- d^2 / (b^2 / a + sqrt((b^2 / a)^2 + (1 - b^2 / a^2) * d^2))
  expected_angle <- 2 * acos(u / d) * 180 / pi

  ea_test <- edgeAngles(spheroid_data$data, path, m.d = d)
  #edge_angles_vis3d(ea_test, show_mesh = spheroid, show_pois = path)

  angle <- as.numeric(ea_test[[1]]$angle)

  # Analytic angle; allow 0.2 degrees for mesh approximation.
  expect_lt(abs(angle - expected_angle), 0.2)
})

# Check expectations against the wavy spheroid:
test_that("edgeAngles returns accurate values with a spheroid", {
  wavy_data <- readRDS(test_path("testdata", "spheroid_four_waves.rds"))

  a <- wavy_data$er
  b <- wavy_data$pr
  amplitude <- wavy_data$amplitude
  slope <- 4 * amplitude / a

  # 2. Define a measurement distance. A setting of 10 works well with the
  #.   limited resolution (the degree of accuracy depends on the ratio of d to
  #.   average edge length)
  d <- 10

  # Three nearby points on the wavy equator, centered on (100, 0, 0).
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

  ea_test <- edgeAngles(wavy_data$data, path, m.d = d)
  expect_lt(abs(ea_test[[1]]$angle - expected_angle), 1)
})

# Check expectations against a deformed wavy spheroid:
test_that("edgeAngles matches the analytic gear angles", {
  wavy_data <- readRDS(test_path("testdata", "spheroid_four_waves.rds"))

  # Wavy spheroid defs:
  a <- wavy_data$er
  b <- wavy_data$pr
  amplitude <- wavy_data$amplitude

  # Define measurement distance. 10 works well at this mesh resolution.
  d <- 10

  # Gear specs:
  n_teeth <- 20
  mean_radius <- 0.9 * a
  tooth_height <- 0.1 * a
  radius <- function(theta) mean_radius + tooth_height * cos(n_teeth * theta)
  warp <- function(x, y) 4 * amplitude * x * y * (x^2 - y^2) / a^4



  # Add 20 radial teeth to the existing wavy spheroid.
  gear <- wavy_data$data
  vertex_theta <- atan2(gear$vb[2, ], gear$vb[1, ])
  gear$vb[1:2, ] <- sweep(gear$vb[1:2, ], 2, radius(vertex_theta) / a, "*")

  # Coordinates along the gear's equatorial edge.
  edge <- function(theta) {
    r <- radius(theta)
    cbind(r * cos(theta), r * sin(theta), amplitude * sin(4 * theta))
  }

  # The tooth tips are one period apart. Sample the first tip, descending
  # flank, valley, ascending flank, and next tip at equal angular intervals.
  tooth_period <- 2 * pi / n_teeth

  # Support spacing is pi / 160 radians for a 20-tooth
  # gear. The support points define a local cutting plane independently
  # of the wider spacing between the five measurement points.
  steps_per_tooth <- 16
  measurement_steps <- seq.int(0, steps_per_tooth, by = 4)
  support_step <- tooth_period / steps_per_tooth
  theta <- measurement_steps * support_step

  # Add one point beyond each tip so both tips are interior to the path.
  path <- edge(seq.int(-1, steps_per_tooth + 1) * support_step)
  result <- edgeAngles(gear, path, m.d = d)
  expect_length(result, nrow(path) - 2)
  # Let's visualize:
  #edge_angles_vis3d(result, show_mesh = gear, show_pois = path)
  measured_at <- t(vapply(result,
                          function(x) as.numeric(x$lm[3, ]), numeric(3)))
  expect_equal(measured_at, path[2:(nrow(path) - 1), , drop = FALSE])

  # Result 1 corresponds to step 0 because edgeAngles() skips the endpoints.
  actual <- vapply(result[measurement_steps + 1L], function(x) {
    as.numeric(x$angle)
  }, numeric(1))

  expected <- vapply(theta, function(t) {
    r <- radius(t)
    dr <- -n_teeth * tooth_height * sin(n_teeth * t)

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

    surface <- function(phi) {
      p <- as.numeric(edge(t)) +
        d * (cos(phi) * inward + sin(phi) * up)

      # Undo the radial deformation to recover spheroid coordinates.
      scale <- radius(atan2(p[2], p[1])) / a
      x <- p[1] / scale
      y <- p[2] / scale
      (x^2 + y^2) / a^2 + (p[3] - warp(x, y))^2 / b^2 - 1
    }

    lower <- uniroot(surface, c(-pi, 0), tol = 1e-12)$root
    upper <- uniroot(surface, c(0, pi), tol = 1e-12)$root
    acos(cos(upper - lower)) * 180 / pi
  }, numeric(1))

  expect_length(actual, 5)
  expect_true(all(abs(actual - expected) < 5))
})

# Test with a pyramid
test_that("edgeAngles matches analytical angle on a pyramid - base corner", {
  pyramid <- readRDS(test_path("testdata", "pyramid.rds"))$data
  path <- rbind(c(25, 20, 0), c(25, 25, 0), c(20, 25, 0))

  expected <- atan(sqrt(2)) * 180 / pi
  result <- edgeAngles(pyramid, path, m.d = 10)
  #edge_angles_vis3d(result, show_mesh = pyramid, show_pois = path)

  expect_length(result, 1)
  expect_lt(abs(as.numeric(result[[1]]$angle) - expected), 0.2)
})

test_that("edgeAngles matches analytical angle on a pyramid - mid-base", {
  pyramid <- readRDS(test_path("testdata", "pyramid.rds"))$data
  path <- rbind(c(20, -25, 0), c(25,   0, 0), c(20,  25, 0))

  expected <- atan(2) * 180 / pi
  result <- edgeAngles(pyramid, path, m.d = 10)
  #edge_angles_vis3d(result, show_mesh = pyramid, show_pois = path)
  expect_length(result, 1)
  expect_lt(abs(as.numeric(result[[1]]$angle) - expected), 0.2)
})

test_that("edgeAngles matches analytical angle on a pyramid - past ridge", {
  pyramid <- readRDS(test_path("testdata", "pyramid.rds"))$data
  d <- 10
  path <- rbind(c(24, 17, 0), c(25, 21, 0), c(24, 25, 0))

  expected <- asin(8 / d) * 180 / pi
  result <- edgeAngles(pyramid, path, m.d = d)
  #edge_angles_vis3d(result, show_mesh = pyramid, show_pois = path)
  expect_length(result, 1)
  expect_lt(abs(as.numeric(result[[1]]$angle) - expected), 5)
})

# Test for scale, translation, and rotation invariance. Bugs in other functions
# revealed this was a blind spot in the test suite, so this is meant to address
# that
test_that("edgeAngles is independent of position, orientation and units", {

  # This doesn't need to be checked on CRAN, as platform differences shouldn't
  # be large enough to affect the results in any meaningful way, so skip
  skip_on_cran()

  mesh <- demoFlake1$mesh
  coords <- t(mesh$vb[1:3, c(20, 8, 45)])
  baseline <- edgeAngles(mesh, coords, m.d = 5)[[1]]

  # This rotation mixes all three coordinates, so accidental dependence
  # on coordinate axes doesn't seep through.
  rotation <- rbind(c(2, -1, 2), c(2, 2, -1), c(-1, 2, 2)) / 3
  # Check at different scale to guard against accidental dependence on
  # internal thresholds
  sizes <- c(rotation = 1, translation = 1, larger = 1000, smaller = 0.1)

  for (name in names(sizes)) {
    size <- sizes[[name]]
    rot <- if (name == "rotation") rotation else diag(3)

    # Large offsets test precision when nearby points have large absolute
    # coordinates: 1e6 corresponds to 1 km in millimetre units.
    offset <- if (name == "translation") c(1e6, -1e6, 1e6) else c(0, 0, 0)

    transform_coords <- function(x) {
      sweep(size * x %*% t(rot), 2, offset, "+")
    }

    # Move the landmarks with the mesh and scale the measuring distance,
    # so every call measures the same physical location and neighbourhood.
    transformed <- mesh
    transformed$vb[1:3, ] <- t(transform_coords(t(mesh$vb[1:3, ])))
    res <- edgeAngles(transformed, transform_coords(coords),
                      m.d = 5 * size)[[1]]

    # Allow a 0.003-degree numerical error for large offsets;
    # rotation and changes of units should agree more closely.
    angle_tol <- if (name == "translation") 0.003 else 1e-6
    expect_lt(abs(as.numeric(res$angle - baseline$angle)), angle_tol,
              label = name)

  }
})
