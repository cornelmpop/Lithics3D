# Description: Creates meshes for testing the edgeAngles function. The code for
# this meshes should be preserved for replicability, and storing
# it here seems a better option than leaving it commented out within
# the respective tests.

# 1. Basic config:
save_dir <- file.path("tests", "testthat", "testdata")
# Make sure we are in the right place when called:
if (!file.exists("DESCRIPTION") || !dir.exists(save_dir)) {
  stop("Run this script from the Lithics3D package root.")
}

# 2. Deformed spheres with known properties from which angles can be derived
#.   analytically. The wavy spheroid is meant to simulate the more complex
#.   geometry seen with stone tools, which may have notches and/or sinusoidal
#.   edges (note that the wavy spheroid is deformed in the 'gears' test).
er <- 100 # Equatorial radius
pr <- 20 # Polar radius
amplitude <- er * tan(pi / 6) / 4  # Four waves, maximum inclination 30 deg.

# a. Create a dense sphere; normalize vertices to unit radius.
spheroid <- Rvcg::vcgSphere(subdivision = 6, normals = FALSE)
xyz <- spheroid$vb[1:3, ]
xyz <- sweep(xyz, 2, sqrt(colSums(xyz^2)), "/")

# b. Deform (i.e., 'flatten') the sphere by scaling X/Y to radius er and Z to
# radius pr.
spheroid$vb[1:3, ] <- diag(c(er, er, pr)) %*% xyz

# c. Apply a smooth vertical deformation.
# At the equator, this equals amplitude * sin(4 * theta).
# Displacement tapers to zero towards the polar axis.
wavy <- spheroid
x <- wavy$vb[1, ]
y <- wavy$vb[2, ]
wavy$vb[3, ] <- wavy$vb[3, ] + 4 * amplitude * x * y * (x^2 - y^2) / er^4

# Save with parameters
saveRDS(list(data = spheroid, er = er, pr = pr),
        file.path(save_dir, "spheroid.rds"), compress = "xz")
saveRDS(list(data = wavy, er = er, pr = pr, amplitude = amplitude),
        file.path(save_dir, "spheroid_four_waves.rds"), compress = "xz")


# 3. Pyramid with known properties from which angles can be derived analytically
#.   Using a pyramid is helpful because it can a) test actual angles formed by
#.   the geometrical object and b) test effects of ridges.

# a. Define a square pyramid: 50 × 50 mm base, 50 mm high.
vertices <- rbind(c(-25, -25, 0), c(25, -25, 0),
                  c(25, 25, 0), c(-25, 25, 0), c(0, 0, 50))
faces <- rbind(c(1, 2, 5), c(2, 3, 5), c(3, 4, 5), c(4, 1, 5),
               c(1, 3, 2), c(1, 4, 3))

# b. Split each triangle into four on each pass (to increase resolution and
#.   therefore decrease edge lengths), sharing midpoints between neighbours.
for (level in 1:6) {
  edges <- rbind(faces[, c(1, 2)], faces[, c(2, 3)], faces[, c(3, 1)])
  key <- paste(pmin(edges[, 1], edges[, 2]), pmax(edges[, 1], edges[, 2]))
  unique_edges <- edges[!duplicated(key), ]
  mid <- matrix(match(key, unique(key)) + nrow(vertices), ncol = 3)

  vertices <- rbind(vertices,
         (vertices[unique_edges[, 1], ] + vertices[unique_edges[, 2], ]) / 2)

  faces <- rbind(cbind(faces[, 1], mid[, 1], mid[, 3]),
                 cbind(mid[, 1], faces[, 2], mid[, 2]),
                 cbind(mid[, 3], mid[, 2], faces[, 3]), mid)
}

pyramid <- rgl::tmesh3d(t(vertices), t(faces), homogeneous = FALSE)

saveRDS(list(data = pyramid), file.path(save_dir, "pyramid.rds"),
        compress = "xz")
