# Deprecation tests - to be removed in version 1.0.0
test_that("show_poi_tags() warns and forwards label settings", {
  local_mocked_bindings(
    poi_show_tags = function(..., distance, scene_tag) list(distance, scene_tag)
  )
  p <- data.frame(x = 0, y = 0, z = 0, Tag = 1)
  
  w <- expect_warning(
    result <- show_poi_tags(p, NULL, distance = 5, scene_tag = "test"),
    class = "deprecatedWarning"
  )
  expect_identical(w$new, "poi_show_tags")
  expect_identical(result, list(5, "test"))
})
