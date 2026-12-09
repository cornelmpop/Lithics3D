test_that(".p3.collin detects straight and bent triplets", {
  points <- rbind(c(0, 0, 0), c(1, 1, 1), c(2, 2, 2))
  expect_true(.p3.collin(points))
  
  points[3, 3] <- 3
  expect_false(.p3.collin(points))
})

test_that(".p3.collin treats repeated points as collinear", {
  points <- rbind(c(0, 0, 0), c(0, 0, 0), c(1, 1, 1))
  expect_true(.p3.collin(points))
})

test_that(".collin.check compares perpendicular distance with thresh", {
  points <- rbind(c(0, 0, 0), c(1, 0, 0), c(4, 0, 0))
  
  # Uneven spacing along a straight line still gives a distance of zero.
  # This is what was failing with the original implementation.
  expect_true(.collin.check(points, 1:3, thresh = 0.125))
  
  points[2, 2] <- 0.125
  
  # A distance exactly equal to the threshold fails the strict comparison.
  expect_false(.collin.check(points, 1:3, thresh = 0.125))
  
  # The same distance passes when the threshold is larger.
  expect_true(.collin.check(points, 1:3, thresh = 0.25))
  
  # Coincident outer points leave only two distinct points and give zero.
  points[3, ] <- points[1, ]
  expect_true(.collin.check(points, 1:3, thresh = 0.125))
})