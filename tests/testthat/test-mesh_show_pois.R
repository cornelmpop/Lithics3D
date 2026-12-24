# Ensure saving to e.g., .csv and then restoring works.
test_that("saved POIs open a new scene and return its ID invisibly", {
  local_poi_devices()
  other <- rgl::open3d()
  devices <- rgl::rgl.dev.list()
  p <- data.frame(x = c(1, 0), y = c(0, 1), z = 0, Tag = 1:2,
                  Uid = 11:12, label = c("A", "B"), score = c(0.5, 1))
  file <- withr::local_tempfile(fileext = ".csv")
  write.csv(p, file, row.names = FALSE)
  
  out <- withVisible(mesh_show_pois(demoSphere, read.csv(file)))
  expect_false(out$visible)
  expect_equal(setdiff(rgl::rgl.dev.list(), devices), as.integer(out$value))
  expect_equal(rgl::cur3d(), unclass(other))
  expect_equal(nrow(rgl::ids3d()), 0)
  rgl::set3d(out$value)
  shapes <- rgl::ids3d()
  ids <- shapes$id[shapes$type == "points"]
  xyz <- do.call(rbind, lapply(ids, rgl::rgl.attrib, attrib = "vertices"))
  expect_equal(unname(xyz[order(-xyz[, 1]), , drop = FALSE]),
               unname(as.matrix(p[, 1:3])))
})

test_that("empty POIs draw only the mesh", {
  local_poi_devices()
  id <- mesh_show_pois(demoSphere, data.frame())
  rgl::set3d(id)
  expect_equal(rgl::ids3d()$type, "triangles")
})

test_that("invalid display inputs leave the editing scene intact", {
  local_poi_devices()
  withr::local_envvar(TESTTHAT = "true")
  live <- mesh_mark_pois(demoSphere, data.frame(x = 1, y = 0, z = 0))
  devices <- rgl::rgl.dev.list()
  shapes <- rgl::ids3d()
  
  for (bad in list(NA, c(TRUE, FALSE), "bad", NULL)) {
    expect_error(mesh_show_pois(demoSphere, live, show_tags = bad),
                 "'show_tags' must be set to TRUE or FALSE")
    expect_identical(rgl::rgl.dev.list(), devices)
    expect_identical(rgl::ids3d(), shapes)
  }
  
  live$x <- NA_real_
  expect_error(mesh_show_pois(demoSphere, live), "finite")
  expect_identical(rgl::rgl.dev.list(), devices)
  expect_identical(rgl::ids3d(), shapes)
})

test_that("missing normals prevent labels before a new scene is opened", {
  local_poi_devices()
  p <- data.frame(x = 1, y = 0, z = 0)
  devices <- rgl::rgl.dev.list()
  
  expect_error(mesh_show_pois(demoSphere, p, show_tags = TRUE),
               "vertex normals")
  expect_identical(rgl::rgl.dev.list(), devices)
})

test_that("only requested labels require vertex normals", {
  local_poi_devices()
  withr::local_envvar(TESTTHAT = "true")
  p <- data.frame(x = 1, y = 0, z = 0)
  mesh <- Rvcg::vcgUpdateNormals(demoSphere)
  live <- mesh_mark_pois(mesh, p, show_tags = TRUE)
  
  # The new view must not inherit the editing scene's labels.
  expect_no_error(mesh_show_pois(demoSphere, live))
  expect_no_error(mesh_show_pois(demoSphere, live, show_tags = FALSE))
  
  shapes <- rgl::ids3d()
  devices <- rgl::rgl.dev.list()
  expect_error(mesh_show_pois(demoSphere, live, show_tags = TRUE),
               "vertex normals")
  expect_identical(rgl::ids3d(), shapes)
  expect_identical(rgl::rgl.dev.list(), devices)
})

# Show POIs should show POIs in independent scenes
test_that("mesh_show_pois() leaves the editing scene intact", {
  local_poi_devices()
  withr::local_envvar(TESTTHAT = "true")
  v <- rbind(c(0, 0, 0), c(3, 0, 0), c(0, 3, 0))
  mesh <- Rvcg::vcgUpdateNormals(rgl::tmesh3d(t(v), 1:3, homogeneous = FALSE))
  p <- mesh_mark_pois(mesh, data.frame(x = 1, y = 0, z = 0), show_tags = TRUE)
  edit <- rgl::cur3d()
  layer <- rgl::ids3d(tags = TRUE)
  devices <- rgl::rgl.dev.list()
  r <- mesh_recenter(mesh, p)

  # Preserve the live POI set's metadata when changing coordinates.
  shifted <- p
  shifted[, 1:3] <- r$coords[, 1:3]
  before <- serialize(list(mesh, p, r$mesh, shifted), NULL)

  ids <- c(mesh_show_pois(mesh, p), mesh_show_pois(r$mesh, shifted))

  expect_identical(serialize(list(mesh, p, r$mesh, shifted), NULL), before)

  rgl::set3d(edit)
  expect_identical(rgl::ids3d(tags = TRUE), layer)
  xyz <- function(id) unname(rgl::rgl.attrib(id, "vertices"))
  expect_equal(xyz(layer$id[layer$type == "points"]), matrix(c(1, 0, 0), 1))

  # Both views must still exist, without the editing layer's labels.
  opened <- setdiff(rgl::rgl.dev.list(), devices)
  expect_length(opened, 2L)
  expect_setequal(unname(ids), opened)
  if (length(opened) != 2L) return(invisible(NULL))

  sort_xyz <- function(x) {
    x[order(x[, 1], x[, 2], x[, 3]), , drop = FALSE]
  }
  for (i in 1:2) {
    rgl::set3d(ids[i])
    s <- rgl::ids3d()
    expect_equal(sort(s$type), c("points", "triangles"))
    # The original centroid is (1, 1, 0).
    offset <- (i - 1) * c(1, 1, 0)
    expect_equal(sort_xyz(xyz(s$id[s$type == "triangles"])),
                 sort_xyz(sweep(v, 2, offset)))
    expect_equal(as.numeric(xyz(s$id[s$type == "points"])), c(1, 0, 0) - offset)
  }
})

# Discovered this bug testing for the 0.6.0 release:
test_that("eleven saved POIs are all displayed", {
  local_poi_devices()
  pois <- as.data.frame(t(demoSphere$vb[1:3, seq_len(11), drop = FALSE]))

  device <- mesh_show_pois(demoSphere, pois)
  rgl::set3d(device)
  shapes <- rgl::ids3d(type = "shapes")
  expect_equal(sum(shapes$type == "points"), 11)
})
