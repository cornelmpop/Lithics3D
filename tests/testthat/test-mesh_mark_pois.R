test_that("poi_drop_last works as expected", {

  # Valid input (on recentered demoFlake2):
  pois_valid <- data.frame(x = c(-13.64775, -15.49624, -16.65366),
                           y = c(-19.9631397, -11.5839346, -0.5714761),
                           z = c(1.998031, 5.475765, 7.261711),
                           Tag = c(1, 2, 3))
  res_valid  <- data.frame(x = c(-13.64775, -15.49624),
                           y = c(-19.9631397, -11.5839346),
                           z = c(1.998031, 5.475765),
                           Tag = c(1, 2), Uid = NA)
  
  expect_error(poi_drop_last(list(x = 1, y = 2, z = 3, Tag = 1)),
          "'pois' needs to be a data.frame-like object with at least 3 columns")
  expect_error(poi_drop_last(data.frame()),
               "Invalid input. 'pois' must be a non-empty data frame.")
  
  pois_invalid <- data.frame(x = c(1), y = c(1), z = c(1), tag = c("A"))
  expect_error(poi_drop_last(pois_invalid),
               "'Tag' must contain consecutive values starting at 1.")

  # Should pass all checks except for an active 3D scene
  expect_error(poi_drop_last(pois_valid),
               "3D scene closed, modified, or out of sync with POI list.")
  # Bypass the scene check to check the returned data.
  expect_equal(structure(.poi_drop_last(pois_valid, tt_override = TRUE),
                         scene_id = NULL, rgl_device = NULL,
                         scene_style = NULL),
               res_valid)
})

# Tests to accompany new behaviour introduced with the switch to casting
# with as_pois()
test_that("poi_drop_last removes the last POI from the data and the scene", {
  withr::local_options(rgl.useNULL = TRUE)
  withr::local_envvar(TESTTHAT = "true")
  start <- data.frame(x = 0, y = 0, z = c(1, -1), Tag = 1:2)
  pois <- mesh_mark_pois(demoSphere, start)
  device_id <- attr(pois, "rgl_device")
  on.exit(rgl::close3d(device_id))
  
  shape_count <- nrow(ids3d(type = "shapes"))
  remaining_pois <- poi_drop_last(pois)
  expect_equal(remaining_pois$Tag, 1)
  expect_identical(nrow(ids3d(type = "shapes")), shape_count - 1L)
})

test_that("poi_drop_last also removes the last POI's label", {
  withr::local_options(rgl.useNULL = TRUE)
  withr::local_envvar(TESTTHAT = "true")
  start <- data.frame(x = 0, y = 0, z = c(1, -1), Tag = 1:2)
  mesh <- Rvcg::vcgUpdateNormals(demoSphere)
  pois <- mesh_mark_pois(mesh, start, show_tags = TRUE)
  device_id <- attr(pois, "rgl_device")
  on.exit(rgl::close3d(device_id))
  
  shape_count <- nrow(ids3d(type = "shapes"))
  poi_drop_last(pois)
  # Remove the point, connector and label.
  expect_identical(nrow(ids3d(type = "shapes")), shape_count - 3L)
})
# END tests to accompany new behaviour introduced with the switch to casting
# with as_pois()

# b0025 - regression test agains Issue #25.
test_that("poi_drop_last removes the label of a POI just marked", {
  on.exit(rgl::close3d(rgl.dev.list()))
  withr::local_envvar(TESTTHAT = "false") # let the marking loop run
  clicks <- list(c(0.5, 0.5, 0.5, 0.5)) # one click, then ESC
  local_mocked_bindings(
    rgl.select = function(...) {
      if (length(clicks) == 0) return(NULL)
      k <- clicks[[1]]; clicks <<- clicks[-1]; k
    },
    poi_proj = function(...) c(0, 0, -1), # the click lands at the bottom
    .package = "Lithics3D"# needed once TESTTHAT is "false"
  )

  mesh <- Rvcg::vcgUpdateNormals(demoSphere) # labels need vertex normals
  p <- mesh_mark_pois(mesh, data.frame(x = 0, y = 0, z = 1,
                                       Tag = 1L), show_tags = TRUE)
  expect_identical(nrow(p), 2L) # the click added a POI
  n <- nrow(ids3d(type = "shapes"))
  poi_drop_last(p)
  expect_identical(nrow(ids3d(type = "shapes")), n - 3L) # point, stalk, label
})

# Deprecation test - to remove in version 1.0.0
test_that("drop_poi() warns and still drops the last POI", {
  withr::local_options(rgl.useNULL = TRUE)
  withr::local_envvar(TESTTHAT = "true")
  start <- data.frame(x = 0, y = 0, z = c(1, -1), Tag = 1:2)
  pois <- mesh_mark_pois(demoSphere, start)
  device_id <- attr(pois, "rgl_device")
  on.exit(rgl::close3d(device_id))
  
  shape_count <- nrow(ids3d(type = "shapes"))
  expect_warning(remaining_pois <- drop_poi(pois), "poi_drop_last",
                 fixed = TRUE)
  expect_equal(remaining_pois$Tag, 1)
  expect_identical(nrow(ids3d(type = "shapes")), shape_count - 1L)
})

test_that("mesh_mark_pois works as expected", {

  # b0022
  expect_scene_types <- function(expected) {
    on.exit(rgl::close3d())
    expect_equal(sort(ids3d(type = "shapes")$type), sort(expected))
  }
  
  # Compliance with documentation - input:
  # Invalid - Input not a mesh:
  expect_error(mesh_mark_pois(mesh = data.frame()),
               "Invalid input. 'mesh' must be a mesh3d object.")
  
  # Invalid - Wrong columns in pois input:
  n_windows <- length(rgl.dev.list())
  expect_error(mesh_mark_pois(mesh = demoSphere,
                              pois = data.frame(x=c(1), y=c(1))),
               "at least 3 columns")
  
  # Valid - since running in a test environment, it should skip the loop
  # and return an empty data frame, leaving the scene open with nothing but
  # the demoSphere.
  res <- mesh_mark_pois(mesh = demoSphere)
  # b0022
  #expect_known_scene("mesh_mark_pois_demosphere", close = TRUE, update = FALSE)
  expect_scene_types("triangles")
  expect_s3_class(res, "data.frame")
  expect_equal(nrow(res), 0)

  # Valid - with input POIs, which should be returned unchanged (apart from the
  # empty Uid column) since we
  # are skipping the loop. Note that this also implicitly checks the documented
  # column names for the output
  # The following are valid POIs on the demoSphere object:
  pois_valid <- data.frame(x = c(0.04614327, -0.31095190),
                           y = c(-0.9566508, -0.7389968),
                           z = c(0.2691861, 0.5440870),
                           Tag = c(1, 2))
  res <- mesh_mark_pois(mesh = demoSphere, pois = pois_valid)
  # b0022
  # expect_known_scene("mesh_mark_pois_demosphere_vp", close = TRUE,
  #                    update = FALSE)
  expect_scene_types(c("triangles", "points", "points"))
  # Remove the attributes for testing, since they are temporary
  expect_identical(structure(res, scene_id = NULL,
                             rgl_device = NULL, scene_style = NULL),
                   cbind(pois_valid, Uid = NA))
  
  # b0035_p Ensure we can run with 1 POI without generating error:
  res <- mesh_mark_pois(mesh = demoSphere, pois = pois_valid[1, ])
  # Note: to save scene:
  # saveRDS(scene3d(),
  #         file = "tests/testthat/testdata/mesh_mark_pois_demosphere_vp1.rds")
  # b0022
  #expect_known_scene("mesh_mark_pois_demosphere_vp1", close = TRUE,
  #                   update = FALSE)
  expect_scene_types(c("triangles", "points"))
  # Remove the attributes for testing, since they are temporary
  expect_identical(structure(res, scene_id = NULL,
                             rgl_device = NULL, scene_style = NULL),
                   cbind(pois_valid[1, ], Uid = NA))
})

test_that("poi_proj works as expected", {
  
  # Check for conformity with documentation:
  # Bad ray input (should be 2x3)
  expect_error(poi_proj(data.frame(), demoSphere))
  expect_error(poi_proj(data.frame(x = c(1), y = c(1), z = c(1)),
                        demoSphere))
  expect_error(poi_proj(data.frame(x = c(1), y = c(1), z = c(1), z1 = c(1)),
                        demoSphere))
  
  # Valid ray:
  ray <- data.frame(x = c(0, 0), y = c(0, 0), z = c(100, 99))
  
  # Multiple intersections:
  res <- poi_proj(as.matrix(ray), demoSphere)
  expect_true(is.numeric(res))
  expect_identical(round(as.numeric(res), 10), round(c(0, 0, 0.9690877984), 10))
  
  # Single intersection:
  res <- poi_proj(as.matrix(ray), demoSurface)
  expect_identical(round(as.numeric(res), 10), round(c(0, 0, 1.64354), 10))
  
  # No intersection:
  ray <- data.frame(x = c(0, 1), y = c(0, 0), z = c(100, 100))
  expect_equal(nrow(poi_proj(as.matrix(ray), demoSurface)), 0)

})

# Deprecation test - to be removed in version 1.0.0
test_that("proj_poi() warns users to switch to poi_proj()", {
  ray <- rbind(c(0, 0, 2), c(0, 0, 1))
  w <- expect_warning(result <- proj_poi(ray, demoSphere),
                      class = "deprecatedWarning")
  expect_identical(w$new, "poi_proj")
  expect_identical(result, poi_proj(ray, demoSphere))
})

# Tests to accompany new behaviour introduced with the switch to casting with
# as_pois()
test_that("mesh_mark_pois() casts its input", {
  on.exit(rgl::close3d(rgl.dev.list()))
  p <- mesh_mark_pois(demoSphere, matrix(c(0, 0, 1), ncol = 3))
  expect_identical(names(p), c("x", "y", "z", "Tag", "Uid"))
  q <- mesh_mark_pois(demoSphere, data.frame(x = 0, y = 0, z = 1, Tag = 1L,
                                             Uid = NA, note = "tip"))
  expect_identical(q$note, "tip")
  expect_identical(names(mesh_mark_pois(demoSphere)), names(p))  # empty start
})

test_that("a set that isn't live gets its own window", {
  on.exit(rgl::close3d(rgl.dev.list()))
  other <- open3d()
  p <- mesh_mark_pois(demoSphere, data.frame(x = 0, y = 0, z = 1, Tag = 1L))
  expect_false(attr(p, "rgl_device") == other)
  expect_true("triangles" %in% ids3d(type = "shapes")$type)  # mesh drawn
  # A saved set whose device number now belongs to another window:
  attr(p, "rgl_device") <- other
  q <- mesh_mark_pois(demoSphere, p)
  expect_false(attr(q, "rgl_device") == other)
})

test_that("a live set keeps its window and isn't drawn twice", {
  on.exit(rgl::close3d(rgl.dev.list()))
  p <- mesh_mark_pois(demoSphere, data.frame(x = 0, y = 0, z = 1, Tag = 1L))
  n <- nrow(ids3d(type = "shapes"))
  q <- mesh_mark_pois(demoSphere, p)
  expect_identical(attr(q, "rgl_device"), attr(p, "rgl_device"))
  expect_identical(nrow(ids3d(type = "shapes")), n)
})

test_that("an empty start marks in the window that's already open", {
  on.exit(rgl::close3d(rgl.dev.list()))
  w <- open3d()
  p <- mesh_mark_pois(demoSphere)
  expect_equal(unname(attr(p, "rgl_device")), unname(unclass(w)))
})

test_that("a new POI gets NA in Uid and the user's columns", {
  on.exit(rgl::close3d(rgl.dev.list()))
  withr::local_envvar(TESTTHAT = "false")  # let the marking loop run
  clicks <- list(c(0.5, 0.5, 0.5, 0.5))    # one click at the window centre
  local_mocked_bindings(rgl.select = function(...) {
    if (length(clicks) == 0) return(NULL)  # then ESC
    k <- clicks[[1]]; clicks <<- clicks[-1]; k
  }, .package = "Lithics3D")

  p <- mesh_mark_pois(demoSphere, data.frame(x = 0, y = 0, z = 1, Tag = 1L,
                                             Uid = NA, note = "tip"))
  expect_equal(p$Tag, 1:2)
  expect_true(is.na(p$Uid[2]))
  expect_identical(p$note, c("tip", NA))
})
# END tests to accompany new behaviour introduced with the switch to casting
# with as_pois()

# Basic tests for the other POI editors:
test_that("poi_move casts plain coordinates before selection", {
  local_mocked_bindings(mesh_mark_pois = function(mesh, pois, ...) pois)
  res <- poi_move(matrix(c(1, 2, 3), nrow = 1), id = 1, mesh = NULL)
  expect_equal(lapply(res, identity),
               list(x = 1, y = 2, z = 3, Tag = 1, Uid = NA))
})

test_that("poi_insert casts plain coordinates before selection", {
  local_mocked_bindings(mesh_mark_pois = function(mesh, pois, ...) pois)
  res <- poi_insert(matrix(c(1, 2, 3), nrow = 1), id = 1, mesh = NULL)
  expect_equal(lapply(res, identity),
               list(x = 1, y = 2, z = 3, Tag = 1, Uid = NA))
})

test_that("poi_drop casts plain coordinates before deletion", {
  res <- poi_drop(matrix(1:6, nrow = 2, byrow = TRUE), ids = 1)
  expect_equal(lapply(res, identity),
               list(x = 4, y = 5, z = 6, Tag = 1, Uid = NA))
})

# Deprecation test - to be removed in version 1.0.0
test_that("drop_poi_ids() warns users to switch to poi_drop()", {
  p <- data.frame(x = 0, y = 0, z = 0)
  w <- expect_warning(drop_poi_ids(p, ids = 1),
                      class = "deprecatedWarning")
  expect_identical(w$new, "poi_drop")
})

# Deprecation tests - to be removed in version 1.0.0
test_that("insert_poi() and move_poi() warn and forward arguments", {
  local_mocked_bindings(
    poi_insert = function(..., show_tags) show_tags,
    poi_move = function(..., size) size
  )
  p <- matrix(1:3, nrow = 1)
  
  w <- expect_warning(inserted <- insert_poi(p, 1, NULL, show_tags = TRUE),
                      class = "deprecatedWarning")
  expect_identical(w$new, "poi_insert")
  expect_true(inserted)
  
  w <- expect_warning(moved <- move_poi(p, 1, NULL, size = 2),
                      class = "deprecatedWarning")
  expect_identical(w$new, "poi_move")
  expect_identical(moved, 2)
})


# Mock point selection/projection, but run the real marking and editing code
test_that("moves and insertions preserve user columns", {
  on.exit(rgl::close3d(rgl.dev.list()))
  withr::local_envvar(TESTTHAT = "false")
  local_mocked_bindings(
    rgl.select = function(...) c(.5, .5, .5, .5),
    poi_proj = function(...) c(0, 0, -1), .package = "Lithics3D")

  p <- data.frame(x = 0, y = 0, z = 1, Tag = 1L, Uid = NA, note = "tip")
  
  # Moving changes coordinates but keeps the existing row's metadata.
  moved <- poi_move(p, 1, demoSphere)
  expect_equal(as.numeric(moved[1, 1:3]), c(0, 0, -1))
  expect_identical(moved$note, "tip")
  
  # Inserting before that row gives only the new row missing metadata.
  inserted <- poi_insert(p, 1, demoSphere)
  expect_equal(inserted$z, c(-1, 1))
  expect_equal(inserted$Tag, 1:2)
  expect_identical(inserted$note, c(NA_character_, "tip"))
})

test_that("deletions preserve user columns", {
  p <- data.frame(x = 0, y = 0, z = c(1, -1), Tag = 1:2,
                  Uid = NA, note = c("tip", "base"))
  expect_identical(.poi_drop_last(p, tt_override = TRUE)$note, "tip")
  expect_identical(poi_drop(p, 1)$note, "base")
})

test_that("marking and editing rebuild closed scenes in their own window", {
  withr::local_envvar(TESTTHAT = "true")
  on.exit(rgl::close3d(rgl.dev.list()))
  p <- mesh_mark_pois(demoSphere, data.frame(x = 0, y = 0, z = 1))
  rgl::close3d(attr(p, "rgl_device"))
  other <- open3d()

  for (edit in list(
    function(p) mesh_mark_pois(demoSphere, p),
    function(p) poi_move(p, 1, demoSphere),
    function(p) poi_insert(p, 1, demoSphere))) {
    set3d(other)
    q <- edit(p)
    # Recreate the mesh in a new window, leaving the unrelated one alone.
    expect_true(attr(q, "rgl_device") %in% rgl.dev.list())
    expect_false(attr(q, "rgl_device") == other)
    expect_true("triangles" %in% ids3d(type = "shapes")$type)
    rgl::close3d(attr(q, "rgl_device"))
  }
})

# Test POI rendering, scene refresh and independent removal.
test_that("POI labels and connectors survive redraw and drop independently", {
  local_poi_devices()
  withr::local_envvar(TESTTHAT = "true")

  # A flat triangle with normals pointing along +Z.
  mesh <- rgl::tmesh3d(rbind(c(0, 2, 4), c(0, 0, 2), 0),
                       1:3, homogeneous = FALSE)
  mesh <- Rvcg::vcgUpdateNormals(mesh)
  start <- data.frame(x = c(0.25, 1.75, 3.75),
                      y = c(0, 0, 1.75), z = 0)
  pois <- mesh_mark_pois(mesh, start, show_tags = TRUE)

  check_scene <- function(keep) {
    n <- length(keep)
    shapes <- rgl::ids3d(type = "shapes")
    read_shapes <- function(type, attr = "vertices") {
      ids <- shapes$id[shapes$type == type]
      unname(do.call(rbind, lapply(ids, rgl::rgl.attrib, attrib = attr)))
    }

    # Compare from left to right, keeping each connector's endpoints paired.
    points <- read_shapes("points")
    lines <- read_shapes("lines")
    labels <- read_shapes("text")
    text <- read_shapes("text", "texts")
    expect_equal(nrow(points), n)
    expect_equal(nrow(lines), 2 * n)
    expect_equal(nrow(labels), n)

    x <- c(0, 2, 4)[keep]
    y <- c(0, 0, 2)[keep]

    expect_equal(points[order(points[, 1]), , drop = FALSE],
                 unname(as.matrix(start[keep, ])))
    connectors <- matrix(t(lines), ncol = 6, byrow = TRUE)
    expect_equal(connectors[order(connectors[, 1]), , drop = FALSE],
                 unname(cbind(x, y, 0, x, y, 10)))
    idx <- order(labels[, 1])
    expect_equal(labels[idx, , drop = FALSE], unname(cbind(x, y, 10)))
    expect_identical(text[idx], as.character(seq_len(n)))
  }

  check_scene(1:3)
  # Missing normals must leave the original POI layer intact.
  no_normals <- mesh
  no_normals$normals <- NULL
  expect_error(poi_drop(pois, ids = 2, mesh = no_normals, refresh_scene = TRUE))

  check_scene(1:3)
  pois <- poi_drop(pois, ids = 2, mesh = mesh, refresh_scene = TRUE)
  check_scene(c(1, 3))
  pois <- poi_drop_last(pois)
  check_scene(1)
})

# Same as for mesh_show_pois - these came up during review for the release
# of 0.6.0
test_that("mesh_mark_pois() validates show_tags argument before scene mods", {
  local_poi_devices()
  
  # We need to make sure scenes have not been touched prior to validation. The
  # remaining tests can reuse this info., though if one fails some precision
  # will be lost when debugging.
  rgl_devs <- rgl::rgl.dev.list()
  shapes <- rgl::ids3d()
  expect_error(mesh_mark_pois(demoSphere, data.frame(x = 1, y = 0, z = 0),
                              show_tags = NA),
               "'show_tags' must be set to TRUE or FALSE")
  expect_equal(shapes, rgl::ids3d())
  expect_equal(rgl_devs, rgl::rgl.dev.list())
  
  expect_error(mesh_mark_pois(demoSphere, data.frame(x = 1, y = 0, z = 0),
                              show_tags = c(TRUE, FALSE)),
               "'show_tags' must be set to TRUE or FALSE")
  expect_equal(shapes, rgl::ids3d())
  expect_equal(rgl_devs, rgl::rgl.dev.list())
  
  expect_error(mesh_mark_pois(demoSphere, data.frame(x = 1, y = 0, z = 0),
                              show_tags = "bad"),
               "'show_tags' must be set to TRUE or FALSE")
  expect_equal(shapes, rgl::ids3d())
  expect_equal(rgl_devs, rgl::rgl.dev.list())
})

test_that("mesh_mark_pois() validates show_tags before reusing a live scene", {
  local_poi_devices()
  live <- mesh_mark_pois(demoSphere, data.frame(x = 1, y = 0, z = 0))
  rgl_devs <- rgl::rgl.dev.list()
  shapes <- rgl::ids3d()
  # A redraw replaces the POI layer's objects, so their ids would change.
  expect_error(mesh_mark_pois(demoSphere, live, show_tags = NA),
               "'show_tags' must be set to TRUE or FALSE")
  expect_equal(rgl::ids3d(), shapes)
  expect_equal(rgl::rgl.dev.list(), rgl_devs)
})

test_that("missing normals prevent labels before a new scene is opened", {
  local_poi_devices()
  p <- data.frame(x = 1, y = 0, z = 0)
  devices <- rgl::rgl.dev.list()
  
  expect_error(mesh_mark_pois(demoSphere, p, show_tags = TRUE),
               "vertex normals")
  expect_identical(rgl::rgl.dev.list(), devices)
})

test_that("mesh_mark_pois validates labels before marking the first POI", {
  local_poi_devices()
  withr::local_envvar(TESTTHAT = "true")
  devices <- rgl::rgl.dev.list()
  
  expect_error(mesh_mark_pois(demoSphere, show_tags = NULL), "show_tags")
  expect_error(mesh_mark_pois(demoSphere, show_tags = TRUE), "vertex normals")
  expect_identical(rgl::rgl.dev.list(), devices)
})

test_that("resuming from CSV preserves user columns", {
  local_poi_devices()
  withr::local_envvar(TESTTHAT = "true")
  p <- data.frame(x = c(1, 0), y = c(0, 1), z = 0, Tag = 1:2,
                  Uid = 11:12, label = c("A", "B"), score = c(0.5, 1))
  file <- withr::local_tempfile(fileext = ".csv")
  write.csv(p, file, row.names = FALSE)
  out <- mesh_mark_pois(demoSphere, read.csv(file))
  expect_equal(lapply(out, identity), lapply(p, identity))
})

# Tests for the new optional parameter, new_scene
test_that("new_scene opens a fresh window even without POIs", {
  local_poi_devices()
  withr::local_envvar(TESTTHAT = "true")
  old <- rgl::open3d()
  before <- rgl::rgl.dev.list()
  
  p <- mesh_mark_pois(demoSphere, new_scene = TRUE)
  expect_equal(nrow(p), 0)
  expect_equal(setdiff(rgl::rgl.dev.list(), before),
               as.integer(attr(p, "rgl_device")))
  expect_equal(rgl::ids3d()$type, "triangles")
  rgl::set3d(old)
  expect_equal(nrow(rgl::ids3d()), 0)
})

test_that("invalid new_scene leaves the scene untouched", {
  local_poi_devices()
  withr::local_envvar(TESTTHAT = "true")
  p <- mesh_mark_pois(demoSphere, data.frame(x = 1, y = 0, z = 0))
  devices <- rgl::rgl.dev.list()
  shapes <- rgl::ids3d()
  
  for (bad in list(NA, "bad", NULL, 1, c(TRUE, FALSE))) {
    expect_error(mesh_mark_pois(demoSphere, p, new_scene = bad),
                 "new_scene.*(TRUE|logical)")
    expect_identical(rgl::rgl.dev.list(), devices)
    expect_identical(rgl::ids3d(), shapes)
  }
})

# This came up in a code review prior to 0.6.0 release, and is what
# triggered the implementation of the new_scene parameter.
test_that("recentered POIs can be edited independently", {
  local_poi_devices()
  withr::local_envvar(TESTTHAT = "true")
  v <- rbind(c(0, 0, 0), c(3, 0, 0), c(0, 3, 0))
  mesh <- rgl::tmesh3d(t(v), 1:3, homogeneous = FALSE)
  p <- mesh_mark_pois(mesh, data.frame(x = 1, y = 0, z = 0))
  old <- rgl::cur3d()
  layer <- rgl::ids3d()
  before <- rgl::rgl.dev.list()
  
  # Recenter while retaining the original scene association.
  r <- mesh_recenter(mesh, p)
  p[, 1:3] <- r$coords[, 1:3]
  q <- mesh_mark_pois(r$mesh, p, new_scene = TRUE)
  fresh <- rgl::cur3d()
  expect_equal(setdiff(rgl::rgl.dev.list(), before), as.integer(fresh))
  
  # Check the displayed geometry.
  s <- rgl::ids3d()
  xyz <- function(type) unname(rgl::rgl.attrib(s$id[s$type == type],
                                               "vertices"))
  expected <- rbind(c(-1, -1, 0), c(2, -1, 0), c(-1, 2, 0))
  expect_setequal(asplit(xyz("triangles"), 1), asplit(expected, 1))
  expect_equal(xyz("points"), matrix(c(0, -1, 0), 1))
  
  # Editing the new set must leave the original scene intact.
  rgl::set3d(old)
  poi_drop_last(q)
  rgl::set3d(fresh)
  expect_equal(rgl::ids3d()$type, "triangles")
  rgl::set3d(old)
  expect_identical(rgl::ids3d(), layer)
})
