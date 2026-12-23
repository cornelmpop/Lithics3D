# A mesh written out by hand: four vertices whose 12 coordinates all differ,
# so any mix-up of vertices or axes changes the result. Each face lists its
# vertices in a different order.
hand_mesh <- function(faces) {
  structure(list(vb = rbind(c(1, 4, 8, 11),   # x
                            c(2, 5, 10, 9),   # y
                            c(3, 7, 6, 12),   # z
                            c(1, 1, 1, 1)),   # homogeneous coordinate
                 it = faces),
            class = "mesh3d")
}

test_that("mesh_translate_it returns the vertex coordinates of each triangle", {
  mesh <- hand_mesh(cbind(c(1, 2, 3), c(2, 4, 3), c(4, 1, 2)))
  
  # One row per face, its vertices in face order: v1 = (1, 2, 3),
  # v2 = (4, 5, 7), v3 = (8, 10, 6), v4 = (11, 9, 12).
  expected <- rbind(c(1, 2, 3,    4, 5, 7,    8, 10, 6),
                    c(4, 5, 7,    11, 9, 12,  8, 10, 6),
                    c(11, 9, 12,  1, 2, 3,    4, 5, 7))
  
  res <- mesh_translate_it(mesh)
  expect_s3_class(res, "data.frame")
  expect_equal(unname(as.matrix(res)), expected)
})
