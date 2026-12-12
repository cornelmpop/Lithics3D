test_that("mesh_segment_by_path works as expected", {

  # Valid input:
  mesh <- demoSphere
  pois <- t(demoSphere$vb)[c(1, 20, 30, 45), 1:3]
  mesh_path <- sPathConnect(pois, mesh, closed = TRUE)
  res <- mesh_segment_by_path(mesh, mesh.path = mesh_path)

  expect_equal(ncol(res[[1]]$vb), 52)
  expect_equal(ncol(res[[1]]$it), 91)
  expect_equal(ncol(res[[2]]$vb), 17)
  expect_equal(ncol(res[[2]]$it), 21)

  # Resulting mesh was not watertight prior to the changes in v0.5.3.
  pois <- t(demoSphere$vb)[c(1, 20, 40, 50), 1:3]
  mesh_path <- sPathConnect(pois, mesh, closed = TRUE)
  res <- mesh_segment_by_path(mesh, mesh.path = mesh_path)

  expect_equal(length(res), 2)
  expect_equal(ncol(res[[1]]$vb), 50)
  expect_equal(ncol(res[[1]]$it), 86)
  expect_equal(ncol(res[[2]]$vb), 20)
  expect_equal(ncol(res[[2]]$it), 26)

  skip_on_cran()
  mesh_path <- sPathConnect(demoFlake2$lms, demoFlake2$mesh,
                            path.choice = "ridges", closed = TRUE)
  mesh_segs <- mesh_segment_by_path(demoFlake2$mesh, mesh.path = mesh_path)

  expect_equal(length(mesh_segs), 2)
  expect_equal(ncol(mesh_segs[[1]]$it), 100694)
  expect_equal(ncol(mesh_segs[[1]]$vb), 50734)
  expect_equal(ncol(mesh_segs[[2]]$it), 72120)
  expect_equal(ncol(mesh_segs[[2]]$vb), 36447)
})

vertex_keys <- function(mesh) {
  apply(round(mesh$vb[1:3, ], 6), 2, paste, collapse = ",")
  }
face_keys <- function(mesh) {
  vertices <- vertex_keys(mesh)
  apply(mesh$it, 2, function(i) paste(sort(vertices[i]), collapse = "|"))
}

test_that("a split preserves the seam and every input face", {
  mesh <- readRDS(test_path("testdata", "mesh_split_ring.rds"))
  path <- c(8, 14, 20, 26, 21, 15, 9:13, 8)
  parts <- mesh_segment_by_path(mesh, mesh.path = path)
  seam <- vertex_keys(mesh)[path]
  
  expect_length(parts, 2)
  for (part in parts) expect_true(all(seam %in% vertex_keys(part)))
  
  # A matching face count can hide a missing face and a duplicate.
  expect_identical(sort(unlist(lapply(parts, face_keys))),
                   sort(face_keys(mesh)))
})

test_that("mesh_segment_by_path does not keep one- and two-face components", {
  mesh <- readRDS(test_path("testdata", "mesh_split_ring.rds"))
  path <- c(1, 2, 3, 1, 4, 5, 6, 1)
  parts <- mesh_segment_by_path(mesh, mesh.path = path)
  expect_equal(length(parts), 1)
  expect_equal(ncol(parts[[1]]$it), 69)
})
