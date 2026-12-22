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
