test_that("rotatePt_2D (rotate_v2v helper) works as expected", {
  expect_equal(round(rotatePt_2D(1.5, 0, 0.2), 4), c(1.4701, 0.2980))
  expect_equal(round(rotatePt_2D(1.5, 0, -0.2), 4), c(1.4701, -0.2980))
})

test_that("rotate_v2v (Rotate vector onto vector) works as expected", {
  # X axis:
  x <- data.frame(x = c(0, 1), y = c(0, 0), z = c(0, 0))

  # Test point to rotate:
  pt1 <- data.frame(x = c(2, -1), y = c(2, -1), z = c(2, -1))

  test_v <- list()
  test_v[["0"]] <- list(v = data.frame(x = c(1, 4), y = c(1, 1), z = c(1, 1)),
                     out = data.frame(x = c(1, -2), y = c(1, -2), z = c(1, -2)))
  test_v[["90"]] <- list(v = data.frame(x = c(1, 1), y = c(1, 2), z = c(1, 1)),
                     out = data.frame(x = c(1, -2), y = c(-1, 2), z = c(1, -2)))
  test_v[["270"]] <- list(v = data.frame(x = c(1, 1), y = c(1, -1), z = c(1, 1)),
                     out = data.frame(x = c(-1, 2), y = c(1, -2), z = c(1, -2)))
  test_v[["90z"]] <- list(v = data.frame(x = c(1, 1), y = c(1, 1), z = c(1, 4)),
                     out = data.frame(x = c(1, -2), y = c(1, -2), z = c(-1, 2)))

  for (i in names(test_v)){
    res <- rotate_v2v(test_v[[i]]$v, x, pt1)
    expect_equal(res$coords, matrix(unlist(test_v[[i]]$out),
                                           nrow = nrow(test_v[[i]]$out)))

    expect_equal(names(res), c("coords", "l"))
    expect_equal(as.vector(res$l[1, ]), c(0, 0, 0))
    expect_equal(round(as.vector(res$l[2, 2:3]), 10), c(0, 0))
    expect_equal(dist(res$l)[1], dist(test_v[[i]]$v)[1])
    }

  # Test bad input:
  t.df <- data.frame(x = c(1, 2, 3, 3, 7),
                     y = c(0.5, 1, 1.5, 2, 2.5),
                     z = c(0.5, 1, 1.5, 2, 2.5))
  extra_col <-  c(1, 1, 1, 1, 1)

  # Input handling:
  expect_error(rotate_v2v(t.df[1, ], x, t.df))
  expect_error(rotate_v2v(t.df[1:2, 1:2], x, t.df))
  expect_error(rotate_v2v(cbind(t.df[1:2, ], extra_col[1:2]), x, t.df))

  # Input data is at least 3D (>3D OK as documented):
  expect_error(rotate_v2v(t.df[1:2, ], x, t.df[, 1:2]))

  # Special condition (point l1 input):
  expect_error(rotate_v2v(t.df[c(1, 1), ], x, t.df))
  # A zero-length target also has no direction to align with.
  expect_error(rotate_v2v(x, x[c(1, 1), ], pt1))

  aa <- rotate_v2v(t.df[c(1, 5), ], x, t.df)
  expect_equal(names(aa), c("coords", "l"))
  expect_equal(as.vector(aa$l[1, ]), c(0, 0, 0))
  expect_equal(round(as.vector(aa$l[2, ]), 5), c(6.63325, 0, 0))
})

# Small issue identified during code review:
test_that("rotate_v2v returns a coordinate matrix for a single point", {
  axis <- rbind(c(0, 0, 0), c(1, 0, 0))
  point <- matrix(c(1, 2, 3), nrow = 1)

  # No rotation is needed. A single point should retain the documented
  # matrix format so callers can use the same indexing as for many points.
  res <- rotate_v2v(axis, axis, point)
  expect_equal(res$coords, point)
})

# b0027 - 180 degree rotations should reverse the requested axis without
#.        mirroring the geometry. Use all three axes to ensure full coverage.
test_that("rotate_v2v preserves handedness for a 180-degree rotation", {
  basis <- diag(3)

  for (i in seq_len(3)) {
    axis <- rbind(c(0, 0, 0), basis[i, ])

    res <- rotate_v2v(axis, -axis, basis)

    # The returned axis must point in the opposite direction
    expect_equal(res$l, -axis)
    # A proper rotation gives determinant +1; a reflection gives -1.
    expect_equal(det(res$coords), 1)
  }
})

# b0027 - aligning an axis with itself should be a harmless no-op; diagonals
#.        require square root ops that can introduce rounding errors.
test_that("rotate_v2v leaves an identical oblique axis unchanged", {
  # For this direction, floating-point rounding can push the dot product
  # slightly above 1, causing acos() to produce NaN and the function to fail.
  axis <- rbind(c(0, 0, 0), c(1, 1, 1))

  # Align the axis with itself: no rotation or translation is needed.
  # diag(3) supplies three points: (1,0,0), (0,1,0), and (0,0,1).
  # This valid operation must produce neither warnings nor errors.
  expect_no_error(expect_no_warning(
    res <- rotate_v2v(axis, axis, diag(3))
  ))

  # All three points must remain unchanged, allowing for numerical rounding.
  # Ignore row and column names because only coordinates matter here.
  expect_equal(unname(res$coords), diag(3), tolerance = 1e-8)
})

# b0027 - For identical or opposite diagonal vectors,
# the cross product is zero, producing an invalid rotation axis.
test_that("rotate_v2v handles parallel diagonal vectors without NaN", {
  # This direction reproduces the failure for both identical and opposite axes.
  axis <- rbind(c(0, 0, 0), c(1, 1, 0))
  basis <- diag(3)

  for (direction in c(1, -1)) {
    res <- rotate_v2v(axis, direction * axis, basis)

    # Both operations must return usable coordinates and the requested axis.
    expect_true(all(is.finite(res$coords)))
    expect_equal(res$l, direction * axis, tolerance = 1e-8)

    if (direction == 1) {
      # Already aligned: the points must remain unchanged.
      expect_equal(res$coords, basis, tolerance = 1e-8)
    } else {
      # A half-turn must rotate the geometry rather than reflect it.
      # Its perpendicular rotation axis is not uniquely determined.
      expect_equal(det(res$coords), 1, tolerance = 1e-8)
    }
  }
})
