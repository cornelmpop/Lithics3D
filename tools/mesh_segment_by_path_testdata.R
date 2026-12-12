# Description: Creates a mesh for testing the mesh_segment_by_path function.
# The code for this mesh should be preserved for replicability, and storing
# it here seems a better option than leaving it commented out within
# the respective tests.

# 1. Basic config:
save_dir <- file.path("tests", "testthat", "testdata")
# Make sure we are in the right place when called:
if (!file.exists("DESCRIPTION") || !dir.exists(save_dir)) {
  stop("Run this script from the Lithics3D package root.")
}

# Bugs with the function were exposed during real work, and the following
# allows for simplified replication of the underlying issue. Basically, a
# test path can follow the second ring in this elongated object, but
# detour down to the fifth ring
# between two neighboring vertices.
angle <- 2 * pi * (0:5) / 6
radius <- sin(seq(0.25, pi - 0.25, length.out = 6)) + 0.2
vb <- rbind(c(0, outer(cos(angle), radius), 0),
            c(0, outer(sin(angle), radius), 0),
            c(5, rep(seq(4, -3, length.out = 6), each = 6), -4), 1)

# Join consecutive rings with two triangles per side, then add the caps.
rings <- matrix(2:37, 6)
next_vertex <- c(2:6, 1)
upper <- rings[, 1:5]
lower <- rings[, 2:6]
u_next <- upper[next_vertex, ]
l_next <- lower[next_vertex, ]
sides <- matrix(rbind(c(upper), c(lower), c(u_next),
                      c(u_next), c(lower), c(l_next)), 3)
it <- cbind(rbind(1, rings[, 1], rings[next_vertex, 1]), sides,
            rbind(rings[next_vertex, 6], rings[, 6], 38))

mesh <- structure(list(vb = vb, it = matrix(as.integer(it), 3)),
                  class = "mesh3d")
saveRDS(mesh, file.path(save_dir, "mesh_split_ring.rds"))

