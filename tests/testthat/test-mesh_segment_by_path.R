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

# Test for scale, translation, and rotation invariance. Bugs in other functions
# revealed this was a blind spot in the test suite, so this is meant to address
# that
test_that("segmented flake areas follow rigid transforms and squared scaling", {
  # This doesn't need to be checked on CRAN, as platform differences shouldn't
  # be large enough to affect the results in any meaningful way, so skip
  skip_on_cran()

  mesh <- demoFlake1$mesh

  # Follow the example's approach: connect the supplied perimeter landmarks
  # along ridges and close the path to separate the flake into two surfaces.
  seam <- sPathConnect(demoFlake1$lms, mesh,
                       path.choice = "ridges", closed = TRUE)

  baseline <- mesh_segment_by_path(mesh, mesh.path = seam)
  expect_length(baseline, 2)
  baseline_areas <- sort(vapply(baseline, mesh_area, numeric(1)))

  # Mix all three coordinates with a fixed proper rotation.
  rotation <- rbind(c(2, -1, 2),
                    c(2,  2, -1),
                    c(-1, 2, 2)) / 3
  sizes <- c(rotation = 1, translation = 1, larger = 1000, smaller = 0.1)

  for (name in names(sizes)) {
    size <- sizes[[name]]
    rot <- if (name == "rotation") rotation else diag(3)

    # Translate by 1 m in mm units: far enough to catch dependence on
    # position, small enough that vcgIsolated()'s single-precision output
    # doesn't matter.
    offset <- if (name == "translation") c(1e3, -1e3, 1e3) else c(0, 0, 0)

    transformed <- mesh
    transformed$vb[1:3, ] <- sweep(size * rot %*% mesh$vb[1:3, ],
                                   1, offset, "+")

    # Reuse the original vertex path to isolate segmentation from routing.
    # Recomputing ridge paths after scaling could legitimately change the cut.
    parts <- mesh_segment_by_path(transformed, mesh.path = seam)
    expect_length(parts, 2)

    # Rotation and translation preserve area; scaling lengths by s scales
    # area by s^2. Sorting avoids depending on the returned component order.
    areas <- sort(vapply(parts, mesh_area, numeric(1))) / size^2
    expect_equal(areas, baseline_areas, tolerance = 1e-6, info = name)
  }
})
