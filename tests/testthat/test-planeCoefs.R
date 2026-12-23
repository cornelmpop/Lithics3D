# Expected values are derived by hand from the plane through each set of
# points. They rely on the documented behaviour: (A, B, C) is a unit normal,
# oriented along (p2 - p1) x (p3 - p1) for points p1, p2, p3 in input order.

# Value of Ax + By + Cz + D at each row of pts:
plane_eq <- function(coefs, pts) as.vector(pts %*% coefs[1:3] + coefs[4])

test_that("planeCoefs returns a plane through all three input points", {
  pts <- list(rbind(c(1, 0, 0), c(0, 1, 0), c(0, 0, 1)),
              rbind(c(0, 0, 5), c(2, 0, 5), c(0, 3, 5)),
              rbind(c(1, 2, 3), c(4, 0, -1), c(-2, 5, 1)))
  for (p in pts) {
    expect_equal(plane_eq(planeCoefs(p), p), c(0, 0, 0))
  }
})

test_that("planeCoefs matches analytically derived planes", {
  # x + y + z = 1: (p2 - p1) x (p3 - p1) = (-1, 1, 0) x (-1, 0, 1) = (1, 1, 1)
  expect_equal(planeCoefs(rbind(c(1, 0, 0), c(0, 1, 0), c(0, 0, 1))),
               c(1, 1, 1, -1) / sqrt(3))
  
  # z = 5: (2, 0, 0) x (0, 3, 0) = (0, 0, 6), i.e. +Z after normalization
  expect_equal(planeCoefs(rbind(c(0, 0, 5), c(2, 0, 5), c(0, 3, 5))),
               c(0, 0, 1, -5))
  
  # z = 0, through the origin, so D = 0
  expect_equal(planeCoefs(rbind(c(0, 0, 0), c(2, 0, 0), c(0, 3, 0))),
               c(0, 0, 1, 0))
  
  # 16x + 18y + 3z = 61: (3, -2, -4) x (-3, 3, -2) = (16, 18, 3),
  # with length sqrt(589)
  expect_equal(planeCoefs(rbind(c(1, 2, 3), c(4, 0, -1), c(-2, 5, 1))),
               c(16, 18, 3, -61) / sqrt(589))
})

test_that("planeCoefs gives signed distances to the plane", {
  # z = 5, normal along +Z: (2, 3, 9) lies 4 units above the plane and
  # (2, 3, 1) 4 units below it.
  coefs <- planeCoefs(rbind(c(0, 0, 5), c(2, 0, 5), c(0, 3, 5)))
  expect_equal(plane_eq(coefs, rbind(c(2, 3, 9), c(2, 3, 1))), c(4, -4))
})

test_that("planeCoefs orients the normal by the order of the points", {
  p <- rbind(c(1, 2, 3), c(4, 0, -1), c(-2, 5, 1))
  
  # Swapping any two points reverses the normal; a cyclic shift keeps it.
  expect_equal(planeCoefs(p[c(2, 1, 3), ]), -planeCoefs(p))
  expect_equal(planeCoefs(p[c(1, 3, 2), ]), -planeCoefs(p))
  expect_equal(planeCoefs(p[c(3, 2, 1), ]), -planeCoefs(p))
  expect_equal(planeCoefs(p[c(2, 3, 1), ]), planeCoefs(p))
  expect_equal(planeCoefs(p[c(3, 1, 2), ]), planeCoefs(p))
})

test_that("planeCoefs rejects colinear points", {
  p <- data.frame(x = c(1, 2, 3),
                  y = c(1, 2, 3),
                  z = c(1, 2, 3))
  expect_error(planeCoefs(p),
            "Unexpected return: are the input points collinear or coincident?")
})

test_that("planeCoefs rejects coincident points", {
  p <- data.frame(x = c(1, 1, 3),
                  y = c(1, 1, 3),
                  z = c(1, 1, 3))
  expect_error(planeCoefs(p),
            "Unexpected return: are the input points collinear or coincident?")
})
