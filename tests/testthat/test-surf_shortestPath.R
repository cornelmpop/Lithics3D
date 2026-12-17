test_that("sPathConnect produces correct output", {

  ds.lms <- data.frame(x = c(7.99739170, 0.007738113, 5.06224820, 8.02303790),
                       y = c(7.941456, 9.007579, 12.983051, 14.998684),
                       z = c(3.366125, 2.426135, 1.871748, 2.438673),
                       lm = c("start", "ridge", "valley", "straight"))
  ds.ply <- demoSurface

  ## Expectations given test data:
  sp.ridge <- sPathConnect(ds.lms[c(1, 2), 1:3], ds.ply,
                           path.choice = "ridges")
  expect_identical(sp.ridge, c(145, 144, 143, 142, 141, 140, 139, 138, 154))

  sp.valley <- sPathConnect(ds.lms[c(1, 3), 1:3], ds.ply,
                            path.choice = "valleys")
  expect_identical(sp.valley, c(145, 161, 177, 194, 210, 227))

  # Shouldn't match ridges search!
  sp.valley2 <- sPathConnect(ds.lms[c(1, 2), 1:3], ds.ply,
                             path.choice = "valleys")
  expect_false(isTRUE(all.equal(sp.valley2, sp.ridge)))

  sp.any <- sPathConnect(ds.lms[c(1, 4), 1:3], ds.ply,
                         path.choice = "any")
  expect_identical(sp.any, c(145, 162, 179, 196, 213, 230, 247, 264))

  # Check input handling:
  expect_error(sPathConnect(ds.lms, ds.ply, path.choice = "bad"))

  # Check handling of closed loop - not working as of 0.4.1
  sp.loop <- sPathConnect(rbind(ds.lms[2:4, ], ds.lms[2, ])[, 1:3],
                          ds.ply, path.choice = "any")
  expect_equal(sp.loop[1], sp.loop[length(sp.loop)])

  sp.loop2 <- sPathConnect(ds.lms[2:4, 1:3], ds.ply,
                           path.choice = "any", closed = TRUE)
  expect_identical(sp.loop, sp.loop2)

  #shade3d(ds.ply, color="green")
  #points3d(ds.lms, color="red", size=10)
  #points3d(t(ds.ply$vb)[sp.valley2, 1:3], color="yellow", size=10)

})

# Tests for new behaviour in mesh_to_graph (checks for winding through
# optional parameters) and functions that use it
test_that("mesh_to_graph accepts outward winding and rejects inward winding", {
  # A convex tetrahedron with outward-facing faces has positive curvature.
  mesh <- rgl::tetrahedron3d()
  outward <- mesh_to_graph(mesh)$edge.curv
  expect_length(outward, 6)
  expect_true(all(outward > 0))

  # Reverse every face: reject inward winding before it can swap
  # ridge and valley preferences during path selection.
  mesh$it <- mesh$it[c(3, 2, 1), ]
  expect_error(mesh_to_graph(mesh), "Inverted winding detected", fixed = TRUE)
})

local({
  outward <- rgl::tetrahedron3d()
  inward <- outward
  inward$it <- inward$it[c(3, 2, 1), ]

  test_that("sPathQuery skips winding checks for unweighted paths", {
    # Vertices 1 and 2 share an edge. Winding cannot affect this path.
    expect_equal(sPathQuery(1, 2, inward), c(1, 2))
    expect_equal(sPathQuery(1, 2, inward, path.choice = "any"), c(1, 2))
  })

  test_that("sPathQuery respects winding checks for weighted paths", {
    for (choice in c("ridges", "valleys")) {
      expect_equal(sPathQuery(1, 2, outward, path.choice = choice), c(1, 2))

      # Explicitly skipping the check permits inward-wound input.
      expect_equal(sPathQuery(1, 2, inward, path.choice = choice,
                              skip_winding_check = TRUE), c(1, 2))

      # A cached unchecked graph must not bypass a subsequent check.
      expect_error(sPathQuery(1, 2, inward, path.choice = choice),
                   "Inverted winding detected", fixed = TRUE)
    }
  })

  test_that("sPathQuery reports invalid choices before checking winding", {
    for (skip in c(FALSE, TRUE)) {
      # Report the invalid option even when winding would also fail.
      expect_error(sPathQuery(1, 2, inward, path.choice = "bad",
                              skip_winding_check = skip),
                   "Unknown path.choice option", fixed = TRUE)
    }
  })

  test_that("sPathConnect passes the skip argument correctly", {
    coords <- t(inward$vb[1:3, 1:2])

    for (choice in c("ridges", "valleys")) {
      # Skipping must reach sPathQuery and allow the direct edge.
      expect_equal(sPathConnect(coords, inward, path.choice = choice,
                                skip_winding_check = TRUE), c(1, 2))

      # Default checks must still reject the same inward-wound mesh.
      expect_error(sPathConnect(coords, inward, path.choice = choice),
                   "Inverted winding detected", fixed = TRUE)
    }
  })
})

# Test for rotation and translation invariance. Bugs in other functions
# revealed this was a blind spot in the test suite, so this is meant to address
# that
test_that("sPathConnect preserves weighted paths under rigid transforms", {

  # These endpoints produce different ridge and valley paths. Checking both
  # prevents an accidentally unweighted search from satisfying the whole test.
  mesh <- demoSurface
  mesh <- Rvcg::vcgUpdateNormals(mesh)
  coords <- t(mesh$vb[1:3, c(145, 154)])
  rotation <- rbind(c(2, -1, 2), c(2, 2, -1), c(-1, 2, 2)) / 3
  
  expected <- list(
    ridges = c(145, 144, 143, 142, 141, 140, 139, 138, 154),
    valleys = c(145, 161, 160, 159, 158, 157, 156, 155, 154))
  
  
  # Rotate mesh, endpoints, and stored normals together. Connectivity and
  # curvature should remain unchanged, preserving the selected vertex paths.
  rotated <- mesh
  rotated$vb[1:3, ] <- rotation %*% mesh$vb[1:3, ]
  if (!is.null(mesh$normals)) {
    rotated$normals[1:3, ] <- rotation %*% mesh$normals[1:3, ]
  }
  rotated_coords <- coords %*% t(rotation)
  
  # Large translations are excluded because Rvcg's single-precision
  # calculations can change curvature and therefore the selected paths.
  for (choice in names(expected)) {
    # demoSurface is open, so skip the outward-winding check.
    res <- sPathConnect(rotated_coords, rotated, path.choice = choice,
                        skip_winding_check = TRUE)
    expect_equal(res, expected[[choice]], info = choice)
  }
  
  # Translate by 1 m in mm units: far enough to catch dependence on position,
  # small enough that Rvcg's single-precision curvature doesn't matter.
  offset <- c(1000, -1000, 1000)
  translated <- mesh
  translated$vb[1:3, ] <- mesh$vb[1:3, ] + offset
  for (choice in names(expected)) {
    res <- sPathConnect(sweep(coords, 2, offset, "+"), translated,
                        path.choice = choice, skip_winding_check = TRUE)
    expect_equal(res, expected[[choice]], info = paste("translation", choice))
  }
})
