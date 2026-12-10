test_that("dist_pt2l returns the distance to an infinite 3D line", {
  line <- rbind(c(1, 2, 3), c(4, 6, 3))
  points <- rbind(
    c(4, 2, 3),  # Triangle area is 6, so the altitude is 2 * 6 / 5.
    c(4, 6, 8),  # Five units perpendicular to the line in Z.
    c(7, 10, 3)  # On the line beyond the second endpoint.
  )
  
  expect_equal(dist_pt2l(points, line), c(12 / 5, 5, 0))
})

test_that("dist_pt2l accepts a single point and either endpoint order", {
  point <- data.frame(x = 4, y = 2, z = 3)
  line <- data.frame(x = c(1, 4), y = c(2, 6), z = c(3, 3))
  
  # Reversing the endpoints leaves the triangle's altitude unchanged.
  expect_equal(dist_pt2l(point, line), 12 / 5)
  expect_equal(dist_pt2l(point, line[2:1, ]), 12 / 5)
})


test_that("coords_onseg handles the documented example", {
  coords <- data.frame(
    x = c(14.830469, 12.812613),
    y = c(-84.840050, -79.966871),
    z = c(2.938235, 2.302472)
  )
  seg <- data.frame(
    x = c(12.84073, 12.49499),
    y = c(-80.03477, -79.19981),
    z = c(2.311330, 2.202399)
  )
  
  # Neither point qualifies at the default tolerance of zero.
  expect_equal(coords_onseg(coords, seg), c(FALSE, FALSE))
  
  # With tolerance, only the second point qualifies.
  expect_equal(coords_onseg(coords, seg, tol = 0.001), c(FALSE, TRUE))
})

test_that("proj_pt2l projects the documented example onto the line", {
  coords <- data.frame(x = 13.70658, y = -92.22888, z = 7.983234)
  line <- data.frame(
    x = c(14.19899, -13.26872),
    y = c(-81.14718, -75.11636),
    z = c(10.4734, -27.9210)
  )
  
  # The perpendicular projection lies 0.01867661 of the way from
  # the first endpoint to the second.
  expected <- rbind(c(13.6859863382, -81.0345447369, 9.7563228286))
  expect_equal(proj_pt2l(coords, line), expected)
})

test_that("proj_pt2l projects onto the infinite line", {
  line <- rbind(c(1, 2, 3), c(3, 6, 7))
  points <- rbind(c(4, 3, 5), c(0, 1, 0), c(2, 8, 10), c(3, 6, 7))
  
  # The projections land between, before, and after the endpoints.
  # The last point is already on the line.
  expected <- rbind(c(2, 4, 5), c(0, 0, 1), c(4, 8, 9), c(3, 6, 7))
  
  expect_equal(proj_pt2l(points, line), expected)
  expect_equal(proj_pt2l(points, line[2:1, ]), expected)
})

test_that("proj_pt2l handles an axis-aligned line", {
  line <- rbind(c(2, 0, 3), c(2, 5, 3))
  point <- data.frame(x = 7, y = 4, z = -2)
  
  # The line is parallel to Y, so the projection keeps Y and fixes X and Z.
  expect_equal(proj_pt2l(point, line), rbind(c(2, 4, 3)))
})

test_that("pc2pt returns noncollinear points for an equal-component normal", {
  points <- pc2pt(c(1, 1, 1, -3))
  
  # Each point must satisfy x + y + z = 3.
  expect_equal(unname(rowSums(points)), rep(3, 3))
  
  # With a column of ones, three noncollinear points give rank 3.
  expect_equal(qr(cbind(1, points))$rank, 3)
})