# Length 6, with a right-angle turn after 2 units.
path_2d <- rbind(c(0, 0), c(2, 0), c(2, 4))

# Length 12: 7 units along Z, then a 3-4-5 triangle in the XY plane.
path_3d <- rbind(c(0, 0, 0), c(0, 0, 7), c(3, 4, 7))

# Expected coordinates at intervals of 3 units.
spaced_3 <- rbind(c(0, 0, 0), c(0, 0, 3), c(0, 0, 6),
                  c(1.2, 1.6, 7), c(3, 4, 7))


test_that("pathResample spaces points along a 2D path", {
  # The midpoint is one unit past the bend.
  expect_equal(pathResample(path_2d, 1),
               rbind(c(0, 0), c(2, 1), c(2, 4)))
  
  # With two interior points, the first falls exactly on the bend.
  expect_equal(pathResample(path_2d, 2),
               rbind(c(0, 0), c(2, 0), c(2, 2), c(2, 4)))
})

test_that("pathResample spaces points along a 3D path", {
  expect_equal(pathResample(path_3d, 3, method = "npts"), spaced_3)
})

test_that("pathResample rounds the estimated number of interior points", {
  # 12 / 4.5 rounds up to 3, giving four intervals of length 3.
  expect_equal(pathResample(path_3d, 4.5, method = "dist"), spaced_3)
  
  # 12 / 5 rounds down to 2, giving three intervals of length 4.
  expect_equal(pathResample(path_3d, 5, method = "dist"),
               rbind(c(0, 0, 0), c(0, 0, 4), c(0.6, 0.8, 7), c(3, 4, 7)))
})

test_that("pathResample respects path geometry and direction", {
  # Additional and duplicate vertices leave the geometry unchanged.
  dense <- rbind(c(0, 0, 0), c(0, 0, 2), c(0, 0, 2),
                 c(0, 0, 7), c(3, 4, 7))
  expect_equal(pathResample(dense, 3), spaced_3)
  
  # Reversing the path should reverse the resampled coordinates.
  expect_equal(pathResample(path_3d[3:1, ], 3), spaced_3[5:1, ])
})

test_that("pathResample preserves endpoint precision", {
  path <- rbind(c(-1.00001, 0), c(1.00001, 0))
  expect_equal(pathResample(path, 1)[c(1, 3), ], path)
})

test_that("pathResample follows a path with coincident endpoints", {
  square <- rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0))
  expect_equal(pathResample(square, 3), square)
})
