# Expected points are derived by hand. Rows are expected in order along the
# line from l[1, ] towards l[2, ], which e2sIntersect() relies on.

test_that("l2sIntersect finds both intersections of a line through the center", {
  # Sphere centered at (1, 2, 3) with radius 2; the line runs along X through
  # the center, so it meets the sphere at x = -1 and x = 3. The second point
  # lies beyond l[2, ]: the line is not limited to the segment.
  l <- rbind(c(-5, 2, 3), c(0, 2, 3))
  expect_equal(l2sIntersect(l, c(1, 2, 3, 2)),
               rbind(c(-1, 2, 3), c(3, 2, 3)), ignore_attr = TRUE)
})

test_that("l2sIntersect finds the intersections of an oblique chord", {
  # (1, 2, 2) and (2, 1, -2) both lie 3 units from the origin. Shifted to a
  # sphere centered at (10, 20, 30), the chord between them runs along
  # (1, -1, -4); l extends one step beyond each end.
  l <- rbind(c(10, 23, 36), c(13, 20, 24))
  expect_equal(l2sIntersect(l, c(10, 20, 30, 3)),
               rbind(c(11, 22, 32), c(12, 21, 28)), ignore_attr = TRUE)
})

test_that("l2sIntersect orders the points along the line", {
  # Reversing the line reverses the order of the intersections.
  l <- rbind(c(10, 23, 36), c(13, 20, 24))
  expect_equal(l2sIntersect(l[2:1, ], c(10, 20, 30, 3)),
               rbind(c(12, 21, 28), c(11, 22, 32)), ignore_attr = TRUE)
})

test_that("l2sIntersect returns the tangent point twice", {
  # The line z = 5 touches the sphere of radius 2 centered at (1, 2, 3)
  # at its top, (1, 2, 5).
  l <- rbind(c(-1, 2, 5), c(3, 2, 5))
  expect_equal(l2sIntersect(l, c(1, 2, 3, 2)),
               rbind(c(1, 2, 5), c(1, 2, 5)), ignore_attr = TRUE)
})

test_that("l2sIntersect returns NA when the line misses the sphere", {
  # The line z = 6 passes 1 unit above the same sphere.
  l <- rbind(c(-1, 2, 6), c(3, 2, 6))
  expect_identical(l2sIntersect(l, c(1, 2, 3, 2)), NA)
})
