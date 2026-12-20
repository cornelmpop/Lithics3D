test_that("permanent aliases share the original functions", {
  expect_identical(edge_angles_cp, edgeAngles)
  expect_identical(coords_to_mesh, mapOnMesh)
  expect_identical(path_connect, sPathConnect)
  expect_identical(path_between_vertices, sPathQuery)
})
