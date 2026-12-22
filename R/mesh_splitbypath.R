#' @title Section mesh using a path
#' @description Cuts a mesh along a closed path defined on the basis of an
#' ordered set of coordinates (ideally landmarks), and splits the mesh into
#' multiple components. Note that you must provide a clean mesh, so please use
#' [Rvcg::vcgClean()] on the input.
#' 
#' `r lifecycle::badge("stable")`
#'
#' @details
#' The function works by first identifying a subset of mesh triangles that
#' share a vertex with the supplied path. The edges of the path are then
#' temporarily removed to create a barrier between the two 'sides' of the path,
#' and triangles are grouped by their shared path vertices and edges. These
#' links are then used to create a simple undirected `igraph` object, and
#' connected components are identified with [igraph::components()]. This then
#' enables creating copies of the path vertices (and corresponding triangle
#' edges) for each of the connected groups. These vertices have identical
#' coordinates, but are not connected to triangles on the other 'side' of the
#' path, so, after adding the new vertex copies to the mesh and replacing the
#' relevant triangle/vertex links in the original mesh, [Rvcg::vcgIsolated()]
#' recognizes them as belonging to different mesh components (provided the path
#' is closed).
#'
#' @author Cornel M. Pop
#' @param mesh A (clean) `mesh3d` object
#' @param lms (*Deprecated*) An ordered set of coordinates. Since this parameter
#' is being deprecated, please use the output of [sPathConnect()] to the
#' `mesh.path` argument)
#' @param path.choice (*Deprecated*) Described in [sPathConnect()].
#' @param mesh.path A vector containing a list of connected vertices forming a
#' closed path on the surface of the input mesh. This parameter should
#' correspond to the output of [sPathConnect()]
#' @param facenum An optional positive integer, or NULL, passed as-is to
#' [Rvcg::vcgIsolated()]. It specifies the minimum number of faces per
#' segmented component, and is provided mainly to enable compatibility with
#' earlier versions (0.5.2 and earlier) of this function.
#' @return A list of meshes corresponding to split components. If the `facenum`
#' parameter was set to null, the total number of faces will correspond to that
#' of the original mesh.
#' @examples
#' library(rgl)
#' mesh_path <- sPathConnect(demoFlake2$lms, demoFlake2$mesh,
#'                           path.choice = "ridges", closed = TRUE)
#' mesh_segs <- mesh_segment_by_path(demoFlake2$mesh, mesh.path = mesh_path)
#' @examplesIf interactive()
#' open3d()
#' shade3d(mesh_segs[[1]], color = "green")
#' shade3d(mesh_segs[[2]], color = "blue")
#' close3d()
#' 
#' @note
#' - Deprecated parameters will stop working in version 1 of
#' this package at the latest.
#'
#' - Note: the output meshes produced by this function will differ somewhat
#' from those produced by earlier versions (0.5.2 and earlier) due to the
#' changes in the underlying algorithm. The differences, which should be minor,
#' will be limited to which triangles are included in which mesh.
#' @template mesh_seg
#' @concept split
#' @concept cut
#' @concept semilandmark
#' @seealso [Units, scale and working ranges][Lithics3D_units]
#' @export
mesh_segment_by_path <- function(mesh, lms = NULL, path.choice = "ridges",
                                 mesh.path = NULL, facenum = 3) {
  mesh_it <- t(mesh$it)

  # For compatibility purposes:
  if (!is.null(nrow(lms))) {
    mesh.path <- sPathConnect(lms, mesh, path.choice, closed = TRUE)
    warning("Coordinate input with the lms parameter is deprecated. ",
            "Please provide a vertex list.", call. = TRUE)
  }

  # Re-express mesh.path as ordered pairs:
  edge_path <- data.table(V1 = mesh.path[1:(length(mesh.path) - 1)],
                          V2 = mesh.path[2:length(mesh.path)])

  # Identify all triangles with vertices along the path
  it_hits <- c(which(mesh_it[, 1] %in% mesh.path),
               which(mesh_it[, 2] %in% mesh.path),
               which(mesh_it[, 3] %in% mesh.path))
  it_hits <- unique(it_hits)

  # Store info in a separate data.table object
  cand_its <- data.table(mesh_it[it_hits, ])

  # Create a data table with individual edges, retaining the
  # original triangle id associations. We will then be able to
  # merge this against the edge_path data table once we've ordered
  # the endpoints internally.
  cand_edges <- list(a = cand_its[, c(1, 2)],
                     b = cand_its[, c(2, 3)],
                     c = cand_its[, c(1, 3)])
  cand_edges <- rbindlist(cand_edges, use.names = FALSE)
  cand_edges$faceid <- rep(it_hits, 3)

  # Order both tables so we can merge by common edges (ordered endpoints)
  V1 <- NULL # To prevent lintr from squawking
  V2 <- NULL# To prevent lintr from squawking
  cand_edges[, `:=`(vert1 = pmin(V1, V2), vert2 = pmax(V1, V2))]
  edge_path[, `:=`(vert1 = pmin(V1, V2), vert2 = pmax(V1, V2))]

  # Now we can get the triangles ($faceid) that share edges with the path.
  res <- merge(edge_path, cand_edges, by = c("vert1", "vert2"),
               all.y = TRUE, sort = FALSE)

  # First, find which edges belong to the same group. For this, melt()
  # creates a row for each edge endpoint, which can then be grouped and
  # filtered.
  all_path_vbs <- melt(data = res,
                       # Carry over faceid and V1.x, even though the latter
                       # has NA vals for triangles sharing only a single
                       # vertex with the path - V1.x is in path order.
                       id.vars = c("faceid", "V1.x"),
                       measure.vars = list(grouping_vb = c("vert1", "vert2"),
                                           other_vb = c("vert2", "vert1")))

  # Filter out entries where grouping_vb is not on the path;
  # Keep path vertices:
  on_path <- all_path_vbs[all_path_vbs$grouping_vb %in% mesh.path]

  # Assign initial groups for faces connected to a path vertex:
  on_path <- on_path[, "face_group" := .GRP, by = c("grouping_vb", "faceid")]
  # Now every face has a group. Remove path edges so that they can act as
  # barriers for group membership going forward (different edges of a
  # of a triangle that has an edge on the path are still kept)
  rem_path <- on_path[is.na(on_path$V1.x)]

  # Group triangles with shared edges:
  rem_path[, "edge_group" := .GRP, by = c("grouping_vb", "other_vb")]

  # OK, now use igraph to derive connected components. Much faster
  # than trying to do this through union-find in pure R, I think.
  n_faces <- max(on_path$face_group)
  n_edges <- max(0, rem_path$edge_group)

  # Note: the n_faces offset is simply so that edge_groups cannot be
  # confused with face_groups.
  links <- rbind(rem_path$face_group,
                 n_faces + rem_path$edge_group)

  g <- igraph::make_empty_graph(n_faces + n_edges, directed = FALSE)
  g <- igraph::add_edges(g, c(links))

  membership <- igraph::components(g)$membership
  on_path[, "final_grp" := membership[on_path$face_group]]

  # OK, so now we have final groups for each of the path vertices
  # - a simple loop path will have two groups at each vertex, roughly
  # corresponding to 'left' and 'right' of the path, while an intersection
  # in, say, an 8, can have four groups.

  # OK, now assign vertex copies to all but one of the affected groups
  vertex_map <- unique(on_path[, c("grouping_vb", "final_grp")])

  # In vertex_map, vertices with several groups appear several times, once
  # per group. data.table::duplicated identifies rows that are duplicates
  # of a previous row, so we can use that to identify where new vertices
  # should be inserted (i.e., in all groups but the first)
  new_id <- vertex_map$grouping_vb
  copies <- duplicated(new_id)
  new_id[copies] <- ncol(mesh$vb) + seq_len(sum(copies))

  # Get a copy of faceid with info
  faces <- unique(on_path[, c("faceid", "grouping_vb", "final_grp")])

  # Look for the grouping vertex in any of a triangle's edges for the
  # given faceids
  vb_locs <- mesh_it[faces$faceid, ] == faces$grouping_vb
  # TRUE is 1, so look for column with max value (i.e., 1) in each
  # row, to know where to insert the new vertex
  slot <- max.col(vb_locs)

  # Look up each face's corresponding row index in vertex_map, by final group.
  # Recall that we've made copies per group connected to each path vertex
  matches <- match(faces$final_grp, vertex_map$final_grp)

  # For each face row, insert in the proper slot column the new assigned
  # vertex id
  mesh_it[cbind(faces$faceid, slot)] <- new_id[matches]

  # Now we're ready to reproduce the mesh:
  vb <- cbind(mesh$vb,
              mesh$vb[, vertex_map$grouping_vb[copies]])
  proc_mesh <- list(vb = vb, it = t(mesh_it))
  class(proc_mesh) <- "mesh3d"
  mesh_segs <- Rvcg::vcgIsolated(proc_mesh, split = TRUE, silent = TRUE,
                                 facenum = facenum)

  return(mesh_segs)
}
