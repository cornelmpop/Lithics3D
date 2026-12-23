test_that("plain coordinates become a POI set", {
  p <- .as_pois(matrix(c(1, 2, 3, 4, 5, 6), ncol = 3))  # 2 points, no names
  expect_identical(class(p), "data.frame")
  expect_identical(names(p), c("x", "y", "z", "Tag", "Uid"))
  expect_equal(p$Tag, 1:2)
  expect_true(all(is.na(p$Uid)))
})

test_that("a four-column set gains an empty Uid", {
  p <- .as_pois(data.frame(x = 1, y = 2, z = 3, Tag = 1L))
  expect_identical(names(p), c("x", "y", "z", "Tag", "Uid"))
  expect_true(is.na(p$Uid))
})

test_that("reserved columns are renamed, user columns kept", {
  d <- data.frame(a = 1:2, b = 3:4, c = 5:6, Tag = 1:2, Uid = NA,
                  note = c("tip", "base"))
  p <- .as_pois(d)
  expect_identical(names(p), c("x", "y", "z", "Tag", "Uid", "note"))
  expect_identical(p$note, c("tip", "base"))
  expect_identical(names(.as_pois(p)), names(p))  # casting again adds nothing
})

test_that("invalid input stops", {
  ok <- data.frame(x = 1:2, y = 1, z = 1, Tag = 1:2)
  expect_no_error(.as_pois(ok))
  bad <- ok; bad$y <- c("1", "2"); expect_error(.as_pois(bad))  # text
  bad <- ok; bad$z[2] <- NA;       expect_error(.as_pois(bad))  # missing
  bad <- ok; bad$Tag <- c(1L, 3L); expect_error(.as_pois(bad))  # gap
  expect_error(.as_pois(cbind(X = 1:2, ok)))  # write.csv() row names first
  expect_error(.as_pois(ok[, 1:2]))           # too few columns
})

test_that("plain data gets attributes; stale ones are rebuilt", {
  p <- .as_pois(data.frame(x = 1, y = 1, z = 1, Tag = 1L))
  expect_true(startsWith(attr(p, "scene_id"), "Lithics3D-pois-"))
  expect_true(is.na(attr(p, "rgl_device")))
  expect_named(attr(p, "scene_style"), c("prev_color", "size", "show_tags"))
  # A saved set whose device number now belongs to another window:
  attr(p, "rgl_device") <- rgl::open3d(); on.exit(rgl::close3d())
  q <- .as_pois(p)
  expect_true(is.na(attr(q, "rgl_device")))
  expect_false(identical(attr(q, "scene_id"), attr(p, "scene_id")))
})

test_that("a live set keeps its attributes", {
  p <- mesh_mark_pois(demoSphere, data.frame(x = 0, y = 0, z = 1, Tag = 1L))
  on.exit(rgl::close3d())
  q <- .as_pois(p)
  expect_identical(attr(q, "scene_id"), attr(p, "scene_id"))
  expect_identical(attr(q, "rgl_device"), attr(p, "rgl_device"))
})

test_that("the empty default becomes an empty POI set", {
  p <- .as_pois(data.frame())
  expect_identical(nrow(p), 0L)
  expect_identical(names(p), c("x", "y", "z", "Tag", "Uid"))
})

# Ensure compliance with contract regarding the Tag column
test_that("Tag must be numeric and run from 1 to n in row order", {
  p <- data.frame(x = 1:2, y = 0, z = 0, Tag = 1:2)
  
  # Both of these pass a value-only comparison through type coercion.
  expect_error(.as_pois(transform(p, Tag = c("1", "2"))), "Tag")
  expect_error(.as_pois(transform(p[1, ], Tag = TRUE)), "Tag")
  expect_error(.as_pois(p[2:1, ]), "Tag")
  expect_error(.as_pois(transform(p, Tag = c(1, 1.5))), "Tag")
  
  expect_equal(.as_pois(p)$Tag, 1:2)
  expect_equal(.as_pois(transform(p, Tag = c(1, 2)))$Tag, 1:2)
  
  file <- tempfile(fileext = ".csv")
  on.exit(unlink(file))
  write.csv(p, file, row.names = FALSE)
  expect_equal(.as_pois(read.csv(file))$Tag, 1:2)
})