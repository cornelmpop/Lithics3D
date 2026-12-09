#' @import pracma

#' @title Test for the colinearity of 3 3D points.
#' @description A simple function to test for colinearity of points in 3D space
#' @author Cornel M. Pop
#' @param coords A 3-by-3 numeric matrix with one point per row and
#'   columns for X, Y, and Z.
#' @return A logical value: TRUE if collinear (within the `all.equal` default
#' tolerance), FALSE if not.
#' @keywords internal
.p3.collin <- function(coords){
  coords <- matrix(coords, nrow = 3)
  v1 <- coords[1, ] - coords[3, ]
  v2 <- coords[1, ] - coords[2, ]

  return(isTRUE(all.equal(pracma::cross(v1, v2),
                          c(0, 0, 0))))
}

#' @title Compute the distance from the middle landmark to the outer line
#' @description Measures the perpendicular distance from the second selected
#'   landmark to the line through the first and third selected landmarks.
#' @author Cornel M. Pop
#' @param c.res A NxK matrix-like object containing xyz point coordinates,
#' one per row.
#' @param lms Three row indices in path order.
#' @return Perpendicular distance between the midpoint of the path and the
#' midpoint of the given coordinates, in mesh units.
#' @keywords internal
.check.mp.d <- function(c.res, lms){
  ends <- c.res[lms[c(1, 3)], ]
  if (all(ends[1, ] == ends[2, ])) {
    return(0)
  }

  d <- dist_pt2l(c.res[lms[2], , drop = FALSE], ends)[1]

  return(d)
}

#' @title Silly collinearity check function
#' @description A silly collinearity check auxiliary function.
#' @author Cornel M. Pop
#' @param c An NxK matrix-like object containing xyz point coordinates,
#' one per row.
#' @param lms A vector of length 3 containing the ids (row numbers) of the
#' coordinates to use for the test.
#' @param thresh A numeric threshold, given in mesh units, specifying the
#' threshold distance below which points will be considered colinear. If NA
#' (default), only strict colinearity will be tested.
#' @return Boolean indicating whether the points are collinear (True) or not
#' False).
#' @keywords internal
.collin.check <- function(c, lms, thresh=NA){
  if (is.na(thresh)){
    lm.col <- .p3.collin(c[lms, ])
  } else {
    mp.d <- .check.mp.d(c, lms)
    lm.col <- mp.d < thresh
  }
  return(lm.col)
}
