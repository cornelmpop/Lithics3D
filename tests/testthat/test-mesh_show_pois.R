# Use NULL devices and close only those opened by the current test,
# so that failed expectations don't leave devices open or close the wrong
# ones
local_poi_devices <- function() {
  env <- parent.frame()
  withr::local_options(rgl.useNULL = TRUE, .local_envir = env)
  before <- rgl::rgl.dev.list()
  active <- rgl::cur3d()
  withr::defer({
    for (id in setdiff(rgl::rgl.dev.list(), before)) {
      rgl::close3d(id)
    }
    if (active %in% rgl::rgl.dev.list()) {
      rgl::set3d(active)
      }
  }, envir = env)
}

# Ensure saving to e.g., .csv and then restoring works.
test_that("saved POIs open a new scene and retain user columns", {
  local_poi_devices()
  other <- rgl::open3d()
  devices <- rgl::rgl.dev.list()
  p <- data.frame(x = c(1, 0), y = c(0, 1), z = 0, Tag = 1:2,
                  Uid = 11:12, label = c("A", "B"), score = c(0.5, 1))
  file <- withr::local_tempfile(fileext = ".csv")
  write.csv(p, file, row.names = FALSE)
  
  out <- mesh_show_pois(demoSphere, read.csv(file))
  expect_equal(lapply(out, identity), lapply(p, identity))
  expect_equal(setdiff(rgl::rgl.dev.list(), devices),
               as.integer(attr(out, "rgl_device")))
  rgl::set3d(attr(out, "rgl_device"))
  expect_equal(sort(rgl::ids3d()$type), c("points", "points", "triangles"))
  rgl::set3d(other)
  expect_equal(nrow(rgl::ids3d()), 0L)
})

test_that("live POIs reuse their device/layer when another device is current", {
  local_poi_devices()
  p <- mesh_show_pois(demoSphere, data.frame(x = 1, y = 0, z = 0))
  other <- rgl::open3d()
  devices <- rgl::rgl.dev.list()
  
  # A redraw must update the displayed point, even on an inactive device.
  # Changing the coord here ensures that simply returning the original POI set
  # without refreshing its graphical representation would fail the test.
  p$x <- -1
  out <- mesh_show_pois(demoSphere, p)
  expect_identical(rgl::rgl.dev.list(), devices)
  expect_identical(attr(out, "rgl_device"), attr(p, "rgl_device"))
  expect_identical(attr(out, "scene_id"), attr(p, "scene_id"))
  rgl::set3d(attr(p, "rgl_device"))
  shapes <- rgl::ids3d()
  expect_equal(sort(shapes$type), c("points", "triangles"))
  point <- shapes$id[shapes$type == "points"]
  expect_equal(as.numeric(rgl::rgl.attrib(point, "vertices")), c(-1, 0, 0))
  rgl::set3d(other)
  expect_equal(nrow(rgl::ids3d()), 0L)
})

test_that("empty POIs draw only the mesh", {
  local_poi_devices()
  out <- mesh_show_pois(demoSphere, data.frame())
  expect_equal(nrow(out), 0L)
  rgl::set3d(attr(out, "rgl_device"))
  expect_equal(rgl::ids3d()$type, "triangles")
})

test_that("mesh_show_pois() validates show_tag argument before scene mods", {
  local_poi_devices()
  
  # We need to make sure scenes have not been touched prior to validation. The
  # remaining tests can reuse this info., though if one fails some precision
  # will be lost when debugging.
  rgl_devs <- rgl::rgl.dev.list()
  shapes <- rgl::ids3d()
  expect_error(mesh_show_pois(demoSphere, data.frame(x = 1, y = 0, z = 0),
                              show_tags = NA),
               "'show_tags' must be set to TRUE or FALSE")
  expect_equal(shapes, rgl::ids3d())
  expect_equal(rgl_devs, rgl::rgl.dev.list())
  
  expect_error(mesh_show_pois(demoSphere, data.frame(x = 1, y = 0, z = 0),
                              show_tags = c(TRUE, FALSE)),
               "'show_tags' must be set to TRUE or FALSE")
  expect_equal(shapes, rgl::ids3d())
  expect_equal(rgl_devs, rgl::rgl.dev.list())
  
  expect_error(mesh_show_pois(demoSphere, data.frame(x = 1, y = 0, z = 0),
                              show_tags = "bad"),
               "'show_tags' must be set to TRUE or FALSE")
  expect_equal(shapes, rgl::ids3d())
  expect_equal(rgl_devs, rgl::rgl.dev.list())
})

test_that("mesh_show_pois() validates show_tags before redrawing a live set", {
  local_poi_devices()
  live <- mesh_show_pois(demoSphere, data.frame(x = 1, y = 0, z = 0))
  rgl_devs <- rgl::rgl.dev.list()
  shapes <- rgl::ids3d()
  # A redraw replaces the POI layer's objects, so their ids would change.
  expect_error(mesh_show_pois(demoSphere, live, show_tags = NA),
               "'show_tags' must be set to TRUE or FALSE")
  expect_equal(rgl::ids3d(), shapes)
  expect_equal(rgl::rgl.dev.list(), rgl_devs)
})

test_that("missing normals prevent labels before a new scene is opened", {
  local_poi_devices()
  p <- data.frame(x = 1, y = 0, z = 0)
  devices <- rgl::rgl.dev.list()
  
  expect_error(mesh_show_pois(demoSphere, p, show_tags = TRUE),
               "vertex normals")
  expect_identical(rgl::rgl.dev.list(), devices)
})

test_that("the effective label setting determines whether normals are needed", {
  local_poi_devices()
  p <- data.frame(x = 1, y = 0, z = 0)
  mesh <- Rvcg::vcgUpdateNormals(demoSphere)
  live <- mesh_show_pois(mesh, p, show_tags = TRUE)
  shapes <- rgl::ids3d()
  
  # NULL inherits TRUE. A failed redraw must preserve the labelled layer.
  expect_error(mesh_show_pois(demoSphere, live), "vertex normals")
  expect_identical(rgl::ids3d(), shapes)
  
  # Explicitly hiding the labels requires no normals.
  mesh_show_pois(demoSphere, live, show_tags = FALSE)
  expect_equal(sort(rgl::ids3d()$type), c("points", "triangles"))
})

