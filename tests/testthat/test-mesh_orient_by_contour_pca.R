# Define a test case
test_that("mesh_orient_by_contour_pca works as expected", {

  # Load data
  data(demoFlake2)

  # Call the function
  npts <- 100
  result <- mesh_orient_by_contour_pca(demoFlake2$lms, demoFlake2$mesh,
                                       npts)

  # Docs: Check that the output is a list with the documented names
  expect_type(result, "list")
  expect_s3_class(result, NA)

  expect_identical(names(result), c("mesh", "contour", "contour.res", "rot.mx"))

  # Check that the dimensions have not been altered and/or match expectations
  expect_equal(dim(result$mesh$vb), dim(demoFlake2$mesh$vb))
  expect_equal(dim(demoFlake2$lms), dim(result$contour))
  expect_equal(dim(result$rot.mx), c(3, 3)) # Should be a 3x3 matrix

  # Check that the mesh vertices have been rotated
  expect_identical(round(as.numeric(result$mesh$vb[, 1]), 5),
  # Note: Values are from output of a working version (Lithics3D ver. 0.4.2).
  # The discrepancy comes from the fact that the meshes have since been resized
  #                 round(c(-70.43624, -11.09517, 390.80604, 1.00000), 5))
                   round(c(-70.66059, -11.12522, 390.79251, 1.00000), 5))

  # Check that the contour and re-sampled contour have been rotated
  expect_identical(round(as.numeric(result$contour[1, ]), 5),
                   round(c(-116.87396, -19.05804, 396.59764), 5))
  expect_identical(round(as.numeric(result$contour.res[1, ]), 5),
                   round(c(-116.87396, -19.05804, 396.59764), 5))

  # Docs: Check that the re-sampled contour is what was requested:
  expect_equal(nrow(result$contour.res), npts)

  # Check that the rotation matrix is a 3x3 matrix
  expect_equal(dim(result$rot.mx), c(3, 3))

  # Some edge cases:
  # Empty coordinate object
  expect_error(mesh_orient_by_contour_pca(data.frame(x = c(), y = c(), z = c()),
                                          demoFlake2$mesh,
                                          npts))
  # Bad input:
  expect_error(mesh_orient_by_contour_pca(NA,
                                          demoFlake2$mesh,
                                          npts))
  expect_error(mesh_orient_by_contour_pca(demoFlake2$lms,
                                          demoFlake2$mesh$vb,
                                          npts))
  expect_error(mesh_orient_by_contour_pca(demoFlake2$lms,
                                          demoFlake2$mesh,
                                          c()))
  expect_error(mesh_orient_by_contour_pca(demoFlake2$lms,
                                          demoFlake2$mesh,
                                          0))
  expect_error(mesh_orient_by_contour_pca(demoFlake2$lms,
                                          demoFlake2$mesh,
                                          -2))
})

# b0028 - PCA can return a matrix that reflects mesh geometry instead of
# rotating it.
test_that("Ensure mesh_orient_by_contour_pca() doesn't reflect geometry", {
  # Four vertices and four outward-wound faces.
  # The determinant of the three edges from vertex 1 is +2.
  vertices <- rbind(c(0, 0, 0), c(2, 0, 0), c(0, 1, 0), c(0, 0, 1))
  faces <- rbind(c(1, 1, 2, 3), c(3, 2, 3, 1), c(2, 4, 4, 4))
  mesh <- rgl::tmesh3d(t(vertices), faces, homogeneous = FALSE)
  mesh <- Rvcg::vcgUpdateNormals(mesh)

  # This triangular contour reproduces the reflection with just four samples.
  contour <- vertices[c(1, 2, 4, 1), ]
  res <- mesh_orient_by_contour_pca(contour, mesh, npts = 4)
  # Check the actual mesh too: subtract vertex 1 from vertices 2, 3, and 4
  # to recover its three edge vectors. Their determinant must remain +2.
  edges <- sweep(res$mesh$vb[1:3, 2:4], 1, res$mesh$vb[1:3, 1])
  expect_equal(det(edges), 2, tolerance = 1e-8)

  # A proper rotation has determinant +1; a reflection has determinant -1.
  expect_equal(det(res$rot.mx), 1, tolerance = 1e-8)

  # The mesh, contour, and normals must all use the returned transformation.
  expect_equal(unname(res$mesh$vb[1:3, ]),
               unname(t(res$rot.mx) %*% mesh$vb[1:3, ]),
               tolerance = 1e-8)
  expect_equal(unname(res$contour), unname(contour %*% res$rot.mx),
               tolerance = 1e-8)
  expect_equal(unname(res$mesh$normals[1:3, ]),
               unname(t(res$rot.mx) %*% mesh$normals[1:3, ]),
               tolerance = 1e-6)
})

# Test for scale, translation, and rotation invariance. Bugs in other functions
# revealed this was a blind spot in the test suite, so this is meant to address
# that
test_that("mesh_orient_by_contour_pca gives the same orientation from any pose", {
  mesh <- demoFlake2$mesh
  contour <- as.matrix(demoFlake2$lms)
  baseline <- mesh_orient_by_contour_pca(contour, mesh, npts = 100)
  
  # A proper rotation mixing all three axes. Before the reflection fix
  # (b0028), this pose produced a mirrored result.
  rotation <- rbind(c(2, 2, -1), c(-1, 2, 2), c(2, -1, 2)) / 3
  sizes <- c(rotation = 1, translation = 1, larger = 1000, smaller = 0.1)
  
  # The function rotates about the origin and doesn't centre, so compare the
  # oriented meshes relative to their resampled contour centroids.
  centred <- function(res) {
    sweep(t(res$mesh$vb[1:3, ]), 2, colMeans(res$contour.res))
  }
  expected <- centred(baseline)
  
  for (name in names(sizes)) {
    size <- sizes[[name]]
    rot <- if (name == "rotation") rotation else diag(3)
    offset <- if (name == "translation") c(1e3, -1e3, 1e3) else c(0, 0, 0)
    
    moved <- mesh
    moved$vb[1:3, ] <- size * rot %*% mesh$vb[1:3, ] + offset
    res <- mesh_orient_by_contour_pca(
      sweep(size * contour %*% t(rot), 2, offset, "+"), moved, npts = 100)
    actual <- centred(res) / size
    
    # PCA fixes each axis only up to its sign, so allow flipped axes, but not
    # an odd number of them: that would be a reflection.
    signs <- sign(colSums(actual * expected))
    expect_equal(prod(signs), 1, info = name)
    
    # The resampling rounds to 4 decimals in absolute units, which limits
    # agreement to a few parts per million.
    expect_equal(sweep(actual, 2, signs, "*"), expected,
                 tolerance = 1e-5, ignore_attr = TRUE, info = name)
  }
})
