test_that("edge_angles_yw works as expected", {

  # Check correct basic output:
  mesh <- demoFlake2$mesh
  mesh <- Rvcg::vcgUpdateNormals(mesh)
  poi <- data.frame(x = c(-18.449074),
                    y = c(25.257938),
                    z = c(409.835297))

  radius <- 2.995208
  expected_angle <- 97.905480833
  res <- edge_angles_yw(mesh, poi, radius = radius, lambda = 2)

  expect_identical(round(res$angle, 9), expected_angle)
  expect_identical(round(res$diag$theta, 9), c(expected_angle, 107.742299533),
                   tolerance = 1e-5)
  expect_identical(round(res$diag$fit, 9), 0.043205471)

  # As per documentation changes in commit 9de6b574:
  expect_identical(round(dist(res$seg_1, method = "euclidean")[1], 9), radius)
  expect_identical(round(dist(res$seg_2, method = "euclidean")[1], 9), radius)

  # Compute angle between segments and make sure it's the same as theta:
  l1 <- res$seg_1[2, ] - res$seg_1[1, ]
  l1 <- as.numeric(l1) / sqrt(sum(l1^2))
  l2 <- res$seg_2[2, ] - res$seg_2[1, ]
  l2 <- as.numeric(l2) / sqrt(sum(l2^2))
  theta <- acos((sum((l1 - l2)^2) - 2) / -2) / (pi / 180)
  expect_identical(round(theta, 9), round(expected_angle, 9))

  res <- edge_angles_yw(mesh, poi, radius = 5, lambda = 0)
  expect_identical(round(res$angle, 9), 88.388144785)
  expect_identical(round(res$diag$theta, 9), c(88.388144785, 96.222864901),
                   tolerance = 1e-5)
  expect_identical(round(res$diag$fit, 9), 0.061702761)

  res <- edge_angles_yw(mesh, poi, radius = 5, lambda = 5)
  expect_identical(round(res$angle, 9), 87.951540232)
  expect_identical(round(res$diag$theta, 9), c(87.951540232, 97.332682048),
                   tolerance = 1e-5)
  expect_identical(round(res$diag$fit, 9), 0.059044808)

  # Expect warning with POI that is too distant:
  expect_warning(edge_angles_yw(mesh, poi = data.frame(x = c(-20.5),
                                                       y = c(38.21),
                                                       z = c(413.2))))

  # Basic checks for bad input:
  suppressWarnings(expect_error(edge_angles_yw(demoFlake2,
                                               poi, radius = 3, lambda = 2)))
  expect_error(edge_angles_yw(mesh, c(1, 2, 3), radius = 3, lambda = 2))
  expect_error(edge_angles_yw(mesh, poi, radius = -3, lambda = 2))
  expect_error(edge_angles_yw(mesh, poi, radius = 0, lambda = 2))
  expect_error(edge_angles_yw(mesh, c(1, 2, 3), radius = 3, lambda = -2))

  # More checks based on Meshlab output (more or less randomly selected POIs).
  # There is no reason to run these on CRAN to slow up checks:
  skip_on_cran()
  exp_angle <- 136.296234
  exp_fit <- 0.002397
  poi <- data.frame(x = c(-15.928048), y = c(35.624908), z = c(399.122894))
  res <- edge_angles_yw(mesh, poi, radius = 2.997077, lambda = 2)
  expect_lt(abs(res$angle - exp_angle), 1)
  expect_lt(abs(res$diag$fit - exp_fit), 0.01)

  exp_angle <- 178.081329
  exp_fit <- 0.002117
  poi <- data.frame(x = c(-15.769569), y = c(34.906902), z = c(412.763702))
  res <- edge_angles_yw(mesh, poi, radius = 2.996841, lambda = 2)
  expect_lt(abs(res$angle - exp_angle), 1)
  expect_lt(abs(res$diag$fit - exp_fit), 0.01)

  # See issue #20:
  #exp_angle <- 139.232895
  #exp_fit <- 0.039266
  #poi <- data.frame(x = c(16.395319), y = c(51.524971), z = c(409.201294))
  #res <- edge_angles_yw(mesh, poi, radius = 2.994467, lambda = 2)
  #expect_lt(abs(res$angle - exp_angle), 1)
  #expect_lt(abs(res$diag$fit - exp_fit), 0.01)

  exp_angle <- 116.901123
  exp_fit <- 0.006571
  poi <- data.frame(x = c(16.303499), y = c(51.577713), z = c(406.952087))
  res <- edge_angles_yw(mesh, poi, radius = 2.997774, lambda = 2)
  expect_lt(abs(res$angle - exp_angle), 1)
  expect_lt(abs(res$diag$fit - exp_fit), 0.01)

  exp_angle <- 178.729889
  exp_fit <- 0.000264
  poi <- data.frame(x = c(-7.78462), y = c(25.559816), z = c(410.274292))
  res <- edge_angles_yw(mesh, poi, radius = 2.996308, lambda = 2)
  expect_lt(abs(res$angle - exp_angle), 1)
  expect_lt(abs(res$diag$fit - exp_fit), 0.01)

  exp_angle <- 133.62352
  exp_fit <- 0.00619
  poi <- data.frame(x = c(-4.521325), y = c(30.945217), z = c(395.979706))
  res <- edge_angles_yw(mesh, poi, radius = 2.99644, lambda = 2)
  expect_lt(abs(res$angle - exp_angle), 1)
  expect_lt(abs(res$diag$fit - exp_fit), 0.01)

})

# b0030 - Inward winding causes incorrect results. These tests check against
# new behaviour implemented to address this issue, and to also ensure normals
# are up to date (for correctness).

yw_mesh <- Rvcg::vcgUpdateNormals(demoFlake2$mesh)
yw_poi <- data.frame(x = -18.449074, y = 25.257938, z = 409.835297)

# Rotate the geometry and POI 90 degrees around Z, leaving stored normals
# unchanged. A rigid rotation must not change the measured edge angle.
yw_rotation <- rbind(c(0, -1, 0), c(1, 0, 0), c(0, 0, 1))
yw_rotated <- yw_mesh
yw_rotated$vb[1:3, ] <- yw_rotation %*% yw_mesh$vb[1:3, ]
yw_rotated_poi <- yw_poi
yw_rotated_poi[1, ] <- as.numeric(as.matrix(yw_poi) %*% t(yw_rotation))

test_that("edge_angles_yw refreshes stale normals", {
  # The stored normals describe the original orientation. Trusting them
  # previously produced approximately 102.24 degrees instead of 97.96.
  res <- edge_angles_yw(yw_rotated, yw_rotated_poi,
                        radius = 2.995208, lambda = 2)

  expect_equal(res$angle, 97.905480833, tolerance = 1e-6)
})

test_that("edge_angles_yw computes missing normals", {
  # Meshes rebuilt from vertices and faces may have no stored normals.
  # The function must compute them and return the correct measurement.
  mesh <- yw_rotated
  mesh$normals <- NULL

  res <- edge_angles_yw(mesh, yw_rotated_poi,
                        radius = 2.995208, lambda = 2)

  expect_equal(res$angle, 97.905480833, tolerance = 1e-6)
})

test_that("edge_angles_yw rejects inward winding despite stored outward normals", {
  # Reverse every face by swapping two vertex indices. Keep the original
  # outward normals: these must not conceal the now-inward face winding.
  mesh <- yw_mesh
  mesh$it <- mesh$it[c(2, 1, 3), ]

  expect_error(edge_angles_yw(mesh, yw_poi, radius = 2.995208, lambda = 2),
               "Mesh failed the face orientation check.", fixed = TRUE)
})

# Test for scale, translation, and rotation invariance. Bugs in other functions
# revealed this was a blind spot in the test suite, so this is meant to address
# that
test_that("edge_angles_yw is independent of position and units", {

  # This doesn't need to be checked on CRAN, as platform differences shouldn't
  # be large enough to affect the results in any meaningful way, so skip
  skip_on_cran()

  # Reuse a POI with an established expected angle. One measurement is enough
  # to detect whether moving or resizing the mesh changes the fitted result.
  mesh <- demoFlake2$mesh
  coords <- matrix(c(-18.449074, 25.257938, 409.835297), nrow = 1)
  sizes <- c(translation = 1, larger = 1000, smaller = 0.1)

  # Large translations
  # are excluded because Rvcg's single-precision calculations affect normals.
  for (size in c(1000, 0.1)) {
    transformed <- mesh
    transformed$vb[1:3, ] <- size * mesh$vb[1:3, ]
    poi <- as.data.frame(size * coords)

    # Scaling radius selects the same physical patch. Lambda stays unchanged
    # because its spatial contribution is divided by radius internally.
    res <- edge_angles_yw(transformed, poi,
                          radius = 2.995208 * size, lambda = 2)

    expect_lt(abs(res$angle - 97.905480833), 1e-6,
              label = paste("scale", size))

    # Correct angles alone would not catch incorrectly sized visualization
    # segments. Convert their lengths back to the original units.
    for (segment in c("seg_1", "seg_2")) {
      expect_equal(as.numeric(dist(res[[segment]])) / size,
                   2.995208, tolerance = 1e-6,
                   info = paste("scale", size, segment))
    }
  }

  # Translate by 1 m in mm units: far enough to catch dependence on position,
  # small enough that Rvcg's single-precision normals don't matter.
  offset <- c(1000, -1000, 1000)
  translated <- mesh
  translated$vb[1:3, ] <- mesh$vb[1:3, ] + offset
  res <- edge_angles_yw(translated, as.data.frame(coords + matrix(offset, 1)),
                        radius = 2.995208, lambda = 2)
  expect_lt(abs(res$angle - 97.905480833), 1e-6, label = "translation")

  # Rotate with a matrix that mixes all three axes, unlike the 90-degree
  # rotation about z in the stale/missing-normal tests. Normals are
  # recomputed internally, so stored normals don't need rotating.
  rotation <- rbind(c(2, -1, 2), c(2, 2, -1), c(-1, 2, 2)) / 3
  rotated <- mesh
  rotated$vb[1:3, ] <- rotation %*% mesh$vb[1:3, ]
  res <- edge_angles_yw(rotated, as.data.frame(coords %*% t(rotation)),
                        radius = 2.995208, lambda = 2)
  expect_lt(abs(res$angle - 97.905480833), 1e-6, label = "rotation")
})

# Ensure that the winding check is optional and, when the measurement
# performed is on an open mesh, it gives correct results.
test_that("edge_angles_yw can skip the winding check on an open pyramid", {
  pyramid <- readRDS(test_path("testdata", "pyramid.rds"))$data
  half <- Morpho::rmVertex(pyramid, which(pyramid$vb[1, ] < 0))
  poi <- data.frame(x = 25, y = 0, z = 0)
  
  # The side rises 50 units over a horizontal distance of 25.
  expected <- atan(2) * 180 / pi
  res <- edge_angles_yw(half, poi, skip_winding_check = TRUE)
  expect_equal(res$angle, expected, tolerance = 1e-6)
  
  # View the same open fold from its concave side to trigger the check.
  # With lambda = 0, clustering uses only the normals.
  inside <- Morpho::invertFaces(half)
  expect_error(edge_angles_yw(inside, poi, lambda = 0),
               "Mesh failed the face orientation check.", fixed = TRUE)
  res <- edge_angles_yw(inside, poi, lambda = 0, skip_winding_check = TRUE)
  expect_equal(res$angle, expected, tolerance = 1e-6)
})

# Observed bug (upstream)
test_that("edge_angles_yw measures the reversed half-pyramid", {
  skip("Known YW clustering issue on concave edges with lambda = 2")
  
  pyramid <- readRDS(test_path("testdata", "pyramid.rds"))$data
  half <- Morpho::rmVertex(pyramid, which(pyramid$vb[1, ] < 0))
  inside <- Morpho::invertFaces(half)
  poi <- data.frame(x = 25, y = 0, z = 0)
  
  # The cross-section rises 50 units over a horizontal run of 25.
  expected <- atan2(50, 25) * 180 / pi
  res <- edge_angles_yw(inside, poi, skip_winding_check = TRUE)
  expect_equal(res$angle, expected, tolerance = 1e-6)
})

# b0032 - regression test.
test_that("edge_angles_yw() correctly measures angle - demoFlake1 vertex 74134",
          {
            # Regression test for unintended centering of vertex normals.
            # Previously returned 166.38 degrees. MeshLab returns approximately 107.
            mesh <- demoFlake1$mesh
            poi <- as.data.frame(t(mesh$vb[1:3, 74134]))
            res <- edge_angles_yw(mesh, poi)
            
            expect_equal(round(res$angle, 2), 106.33)
          })

test_that(".PCA_smallest_eig centers the data only when requested", {
  xyz <- diag(c(1, 2, 3))
  C <- rep(1L, 3)
  
  # Without centering, the second moment matrix is diag(1, 4, 9) / 3.
  raw <- .PCA_smallest_eig(xyz, C, 1L, center = FALSE)
  expect_equal(raw$smallest_eigenvalue, 1 / 3)
  expect_equal(abs(raw$smallest_eigenvector), c(1, 0, 0))
  
  # All three points lie on 6x + 3y + 2z = 6.
  # After centering, the unit normal (6, 3, 2) / 7 spans the null space.
  centered <- .PCA_smallest_eig(xyz, C, 1L, center = TRUE)
  normal <- c(6, 3, 2) / 7
  expect_equal(centered$smallest_eigenvalue, 0, tolerance = 1e-10)
  expect_equal(abs(sum(centered$smallest_eigenvector * normal)), 1)
})

# Minor bug discovered during code review, affecting visualization
test_that("edge_angles_yw segments follow the pyramid faces and form the reported angle", {
  mesh <- readRDS(test_path("testdata", "pyramid.rds"))$data
  poi <- data.frame(x = 25, y = 0, z = 0)
  res <- edge_angles_yw(mesh, poi)
  
  # Measure from the common endpoint towards each segment's midpoint.
  origin <- as.numeric(res$ip)
  u <- colMeans(res$seg_1) - origin
  v <- colMeans(res$seg_2) - origin
  
  # Both faces extend towards smaller x at this edge.
  expect_true(u[1] < 0 && v[1] < 0)
  
  cos_angle <- sum(u * v) / sqrt(sum(u^2) * sum(v^2))
  expect_equal(cos_angle, cos(res$angle * pi / 180), tolerance = 1e-8)
})

# Another bug discovered during code review for version 0.6.0
test_that("edge_angles_yw accepts a matrix POI without column names", {
  mesh <- demoFlake2$mesh
  poi <- t(mesh$vb[1:3, 82661])
  
  ref <- edge_angles_yw(mesh, as.data.frame(poi))
  res <- edge_angles_yw(mesh, poi)
  
  expect_equal(res$angle, ref$angle)
  expect_equal(as.numeric(res$ip), as.numeric(poi))
})

# Ensure small patches that would generate unreliable results are rejected,
# like in the original Meshlab implementation
test_that("edge_angles_yw applies MeshLab's minimum patch size", {
  mesh <- demoFlake1$mesh
  poi <- as.data.frame(t(mesh$vb[1:3, 73884]))
  
  # MeshLab rejects patches with 10 or fewer vertices.
  # These radii select 10 and 11 vertices, respectively.
  expect_error(edge_angles_yw(mesh, poi, radius = 0.35),
               "at least 11 vertices", fixed = TRUE)
  expect_no_error(edge_angles_yw(mesh, poi, radius = 0.39))
})

test_that("edge_angles_yw rejects a surface with only two vertices", {
  mesh <- demoFlake1$mesh
  poi <- as.data.frame(t(mesh$vb[1:3, 33]))
  
  # The patch has 12 vertices, but one surface has only two.
  expect_error(edge_angles_yw(mesh, poi, radius = 0.5, lambda = 0),
               "at least three non-collinear vertices", fixed = TRUE)
})
