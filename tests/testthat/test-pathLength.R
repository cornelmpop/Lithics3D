test_that("pathLength measures a single 3D segment", {
  # sqrt(1^2 + 2^2 + 2^2) = 3
  segment <- data.frame(x = c(0, 1), y = c(0, 2), z = c(0, 2))
  expect_equal(pathLength(segment), 3)
})

test_that("pathLength sums consecutive segments of a 2D path", {
  # Two sides of a 3-4-5 triangle, then the full perimeter.
  path <- data.frame(x = c(0, 3, 3), y = c(0, 0, 4))
  expect_equal(pathLength(path), 7)
  expect_equal(pathLength(path[c(1, 2, 3, 1), ]), 12)
})

test_that("pathLength is independent of direction and sampling density", {
  # Seven units along Z followed by a diagonal of length five.
  path <- rbind(c(0, 0, 0), c(0, 0, 7), c(3, 4, 7))
  expect_equal(pathLength(path), 12)
  expect_equal(pathLength(path[3:1, ]), 12)
  
  # Subdivide the first segment and repeat the new vertex.
  dense <- rbind(c(0, 0, 0), c(0, 0, 2), c(0, 0, 2),
                 c(0, 0, 7), c(3, 4, 7))
  expect_equal(pathLength(dense), 12)
})
