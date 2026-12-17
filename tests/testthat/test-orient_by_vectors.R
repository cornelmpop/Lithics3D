test_that("orient_by_vectors produces correct output", {
  data(demoSurface)

  # Perpendicular vectors:
  v1 <- data.frame(x = c(0, 0), y = c(0, 1), z = c(0, 0))
  v2 <- data.frame(x = c(0, 0), y = c(0, 0), z = c(0, 1))

  # Output/spec conformance:
  res <- orient_by_vectors(v1, v2, t(demoSurface$vb)[, 1:3])
  expect_equal(res$e_coords, NULL)
  expect_equal(nrow(res$coords), ncol(demoSurface$vb))

  # 1. If input vectors already aligned, there should be no change except shift
  v1 <- data.frame(x = c(0, 1), y = c(0, 0), z = c(0, 0))
  v2 <- data.frame(x = c(2, 2), y = c(0, 1), z = c(1, 1))

  res <- orient_by_vectors(v1, v2, t(demoSurface$vb)[, 1:3], rbind(v1, v2))
  expect_equal(as.numeric(unlist(res$coords[, 1:3])),
               as.numeric(unlist(t(demoSurface$vb)[, 1:3])))
  expect_equal(as.numeric(unlist(v1)),
               as.numeric(unlist(res$e_coords[1:2, ])))
  expect_equal(as.numeric(unlist(v2)),
               as.numeric(unlist(res$e_coords[3:4, ])))

  # 2. point input:
  v1 <- data.frame(x = c(1, 0), y = c(0, 0), z = c(0, 0))
  v2 <- data.frame(x = c(0, 0), y = c(0, 0), z = c(0, 0))
  expect_error(orient_by_vectors(v1, v2, t(demoSurface$vb)[, 1:3]))

  # Check output:
  v1 <- data.frame(x = c(0, 0), y = c(0, 1), z = c(0, 0))
  v2 <- data.frame(x = c(0, 0), y = c(0, 0), z = c(0, 1))
  res <- orient_by_vectors(v1, v2, t(demoSurface$vb)[, 1:3], rbind(v1, v2))
  expect_equal(res$e_coords[1, ], c(0, 0, 0))
  expect_gt(res$e_coords[2, 1], 0)
  expect_equal(round(res$e_coords[2, 2:3], 10), c(0, 0))

  expect_equal(res$e_coords[3, 3], res$e_coords[4, 3])
  expect_lt(res$e_coords[3, 2], res$e_coords[4, 2])

})

# b0029 - A second vector along -Y needs a half-turn around X. The signed-angle
# calculation previously selected a zero rotation axis and returned NaN.
test_that("orient_by_vectors handles a second vector along negative Y", {
  points <- rbind(c(0, 0, 0), diag(3))
  first_axis <- points[1:2, ]
  second_axis <- -points[c(1, 3), ]

  res <- orient_by_vectors(first_axis, second_axis, points)

  # A half-turn around X leaves X unchanged and reverses Y and Z,
  # bringing the second vector into the required positive-Y direction.
  expected <- rbind(c(0, 0, 0), c(1, 0, 0), c(0, -1, 0), c(0, 0, -1))
  expect_equal(unname(res$coords), expected, tolerance = 1e-8)
})

# The above tests failed to catch an error because all tested perpendicular
# cases, so this to guard against such issues in the future
test_that("orient_by_vectors puts a non-perpendicular second vector in XY", {
  l1 <- rbind(c(1, 2, 3), c(4, 1, 2))
  l2 <- rbind(c(0, 1, 0), c(2, 0, 5))
  res <- orient_by_vectors(l1, l2, rbind(c(0, 0, 0), diag(3)), rbind(l1, l2))
  e <- res$e_coords
  expect_equal(unname(e[2, 2:3]), c(0, 0), tolerance = 1e-8)  # l1 on +X
  expect_equal(e[3, 3], e[4, 3], tolerance = 1e-8) # l2 parallel to XY
  expect_lt(e[3, 2], e[4, 2]) # l2 points to +Y

  # Axis alignment alone can pass after a reflection. Subtract the transformed
  # origin to remove translation and recover the three transformed basis vectors.
  basis <- sweep(res$coords[2:4, ], 2, res$coords[1, ], "-")
  expect_equal(det(basis), 1, tolerance = 1e-8)
})

test_that("orient_by_vectors returns single-point input as a 1x3 matrix", {
  l1 <- rbind(c(0, 0, 0), c(1, 0, 0))
  l2 <- rbind(c(0, 0, 0), c(0, 1, 0))
  pt <- matrix(c(1, 2, 3), nrow = 1)

  # Both vectors are already on +X and +Y, so the point must come back
  # unchanged, and still as a matrix rather than a plain vector.
  res <- orient_by_vectors(l1, l2, pt, pt)
  expect_equal(unname(res$coords), pt)
  expect_equal(unname(res$e_coords), pt)
})
