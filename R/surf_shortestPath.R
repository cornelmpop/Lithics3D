#' @import memoise
#' @import Rvcg
#' @importFrom igraph graph_from_data_frame shortest_paths V
#' @import nabor

#' @title Transform mesh into an undirected igraph object
#' @description Transforms a given mesh into an undirected igraph object for
#' shortest paths and other queries.
#'
#' `r lifecycle::badge("stable")`
#'
#' @author Cornel M. Pop
#' @param mesh a mesh3d object
#' @param check_winding An optional logical parameter defaulting to TRUE and
#' specifying whether an outward mesh winding check should be performed. Useful
#' for skipping the test on open meshes, so functions such as
#' [path_connect()]
#' can still run.
#' @return A list containing a) "graph", an igraph object; b) "gVertices", a
#' numeric vector of graph vertices; and c) "edge.curv", a numeric vector
#' of edge curvature values, computed by adding values for the defining vertices
#' @note 
#' This is a very simple function which creates an igraph object from a mesh
#' and computes edge weights on the basis of vertex curvature values. The only
#' reason this has been implemented as a separate function is that it is cached,
#' meaning that repeated calls on the same object (e.g. from
#' [path_between_vertices()]) are fast. 
#' 
#' Note also: RMS curvature is computed but not returned. A future version
#' could attempt to combine both, or at least export both, as RMS may have
#' some advantages over the mean curvature in some cases.
#' @examples
#' data(demoSphere)
#' graphObj <- mesh_to_graph(demoSphere)
#'
#' @template mesh_seg
#' @seealso [Units, scale and working ranges][Lithics3D_units]
#' 
#' @export
mesh_to_graph <- memoise::memoise(function(mesh, check_winding = TRUE) {
  all_edges <- Rvcg::vcgGetEdge(mesh, unique = TRUE)[, 1:2]
  mesh_graph <- igraph::graph_from_data_frame(all_edges, directed = FALSE)
  g_vert <- igraph::V(mesh_graph)$name

  ew <- Rvcg::vcgCurve(mesh)
  
  # Ensure outward face orientation on closed meshes, unless skip
  # explicitly requested.
  if (check_winding && !Rvcg::checkFaceOrientation(mesh)) {
    stop("Inverted winding detected. ",
         "On a closed mesh, please ensure coherent face orientation ",
         "(see Rvcg::vcgClean()) and outward winding ",
         "(see Rvcg::checkFaceOrientation() and Morpho::invertFaces())")
  }
  
  ew_rw <- ew$RMSvb[all_edges[, 1]] + ew$RMSvb[all_edges[, 2]]
  ew_mw <- ew$meanvb[all_edges[, 1]] + ew$meanvb[all_edges[, 2]]
  
  return(list("graph" = mesh_graph, "gVertices" = g_vert,
              "edge.curv" = ew_mw))
})

#' Computes shortest geodesic path between two mesh vertices
#' @description Computes the shortest path between two mesh vertices following
#' triangle edges (i.e. connected vertices) on a target mesh using either
#' a weighted or unweighted algorithm.
#' @param sv_id numeric ID of the "from" vertex, corresponding to the row number 
#' in the transposed mesh$vb (i.e. t(mesh$vb))
#' @param ev_id numeric ID of the "to" vertex, corresponding to the row number in
#' the transposed mesh$vb
#' @param mesh a mesh3d object. Please ensure it is uniformly sampled.
#' @param path.choice path choice specification. Options are: a) "ridges", to
#' give preference to positive curvature zones (i.e. ridges), b) "valleys", to
#' give preference to negative curvature zones, or c) "any" for unweighted
#' path search (note: this will skip the winding check (see
#' `skip_winding_check`) on its own).
#' @param skip_winding_check an optional logical parameter specifying whether
#' face winding tests should be skipped. Default is FALSE; set to TRUE if you
#' intend to run this function on an open mesh such as the supplied
#' `demoSurface`, and make sure the faces point the way you wish them to
#' (otherwise ridges and valleys may be reversed).
#' @return A numeric, ordered list of all vertex IDs in the path (includes
#' start and end vertices)
#' @note 
#' 1. The first query will be quite a bit slower than subsequent queries
#' because the helper mesh_to_graph function is cached. Still, with demoFlake
#' the performance of this function is pretty slow at the moment (~5calls per
#' second).
#' 2. The algorithm used for finding the shortest path is chosen by the 
#' underlying igraph package. As per the igraph documentation, with unweighted
#' edges, a default unweighted algorithm is chosen even if
#' another algorithm is explicitly requested.
#' 3. The performance of this function is highly dependent on the degree to which
#' the mesh is uniformly sampled. Please consider remeshing before running it.
#' The following example assumes your mesh is called `ply` and
#' increases its resolution while improving sampling uniformity:
#'
#' ```
#' target <- median(Rvcg::vcgMeshres(ply)$edgelength) / 2
#' ply <- Rvcg::vcgIsotropicRemeshing(ply, TargetLen = target)
#' ```
#'
#' Note that remeshing changes vertex IDs. Identify the start and
#' end vertices after remeshing.
#' @examples
#' library(Morpho)
#' data(demoFlake1)
#' alignedMesh<-pcAlign(demoFlake1$mesh)
#' meshVertices<-data.frame(t(alignedMesh$vb))
#' 
#' # Map some arbitrary coordinates onto the mesh surface
#' coords_df<-data.frame(x=c(0,10,-3), y=c(0,10,3), z=c(5,10,10))
#' targets<-coords_to_mesh(coords_df, alignedMesh)
#' 
#' # Get the vertex IDs of the mapped coordinates
#' targetIDs <- targets$vertex
#' 
#' # Get vertices that form the path between the first two mapped coordinates
#' pathVertices<-path_between_vertices(targetIDs[1], targetIDs[2], alignedMesh)
#'
#' @examplesIf interactive()
#' library(rgl)
#' shade3d(alignedMesh, col="green")
#' points3d(targets[1:2,], col="red")
#' points3d(meshVertices[pathVertices,], col="blue")
#'
#' @template mesh_seg
#' @concept ridge
#' @concept valley
#' @seealso [Units, scale and working ranges][Lithics3D_units]
#' @export
sPathQuery <- function(sv_id, ev_id, mesh, path.choice="any",
                       skip_winding_check = FALSE){

  # Do basic check here, otherwise a typo may trigger the wrong error now
  # that a stop() condition exists in mesh_to_graph
  if (!path.choice %in% c("ridges", "valleys", "any")) {
    stop("Unknown path.choice option. Use 'ridges', 'valleys', or 'any'")
  }
  # Skip the winding checks now built into mesh_to_graph if called with
  # the right arguments
  if (path.choice == "any" || skip_winding_check == TRUE) {
    g_res <- mesh_to_graph(mesh, check_winding = FALSE)
  } else {
    g_res <- mesh_to_graph(mesh, check_winding = TRUE)
  }

  # To follow ridges
  w_p2 <- g_res$edge.curv
  w_p2[w_p2 <= 0] <- 0
  w_p2 <- 1 / (w_p2 + 1)

  # To follow valleys
  w.n <- g_res$edge.curv * -1
  w.n[w.n <= 0] <- 0
  w.n <- 1 / (w.n + 1)

  if (path.choice == "ridges") {
    s_path <- igraph::shortest_paths(g_res$graph, from = paste(sv_id),
                                to = paste(ev_id), weights = w_p2)$vpath[[1]]

  } else if (path.choice == "valleys") {
    s_path <- igraph::shortest_paths(g_res$graph, from = paste(sv_id),
                                to = paste(ev_id), weights = w.n)$vpath[[1]]
  } else if (path.choice == "any") {
    s_path <- igraph::shortest_paths(g_res$graph, from = paste(sv_id),
                                to = paste(ev_id))$vpath[[1]]
  } else {
    stop("Internal error. If you see this, please report it as a bug.")
  }

  return(as.numeric(g_res$gVertices[s_path]))
}

#' @rdname sPathQuery
#' @export
path_between_vertices <- sPathQuery

#' Connect landmarks by the shortest geodesic path
#' @description Projects the given set of ordered coordinates onto the mesh and
#' connects them following the shortest path (weighted or unweighted) along
#' triangle edges (i.e. connected vertices) on a target mesh. The curve
#' described by the coordinates may be open or closed.
#' @param coords data.frame-like object of ordered 3D coordinates (one per row).
#' Only first three columns will be evaluated.
#' @param mesh a mesh3d object. Please ensure it is uniformly sampled.
#' @param closed boolean describing whether the path forms a closed loop or is
#' open. This option is ignored if the starting coordinate is the same as the
#' end coordinate (i.e. the path is already closed).
#' @inheritParams sPathQuery
#' @return A numeric, ordered list of all vertex IDs in the path (includes
#' start and end vertices)
#' @note
#' The performance of this function is highly dependent on the degree to which
#' the mesh is uniformly sampled. Please consider remeshing before running this
#' function. The following example assumes your mesh is called ply:
#' 
#' ply <- vcgUniformRemesh(ply, voxelSize=median(vcgMeshres(ply)$edgelength))
#' 
#' Note also that, internally, this function uses [path_between_vertices()] and
#' [coords_to_mesh()], so
#' note that the input coordinates are not mapped onto the closest surface
#' point, but to the nearest mesh vertex. This may lead to small
#' discrepancies with input landmarks that are already mapped onto the mesh
#' surface. See [coords_to_mesh()] documentation for more information.
#' 
#' Finally, note that this function can return duplicated vertex ID sequences
#' (i.e. path tracks back on itself near input coordinates), which may cause
#' problems with, for example, geomorph::digit.curves
#' @template mesh_seg
#' @concept semilandmark
#' @concept ridge
#' @concept valley
#' @examples
#' data(demoFlake1)
#' mesh <- demoFlake1$mesh
#' lms <- demoFlake1$lms[1:3, ]
#'
#' # Trace the edge of the flake through the first three landmarks,
#' # preferentially following ridges.
#' vertex_ids <- sPathConnect(lms, mesh, path.choice = "ridges")
#'
#' # Extract the coordinates of the path vertices and measure the edge length.
#' edge_path <- t(mesh$vb[1:3, vertex_ids])
#' pathLength(edge_path)
#'
#' @examplesIf interactive()
#' # Check that the path follows the intended edge.
#' rgl::shade3d(mesh, color = "green")
#' rgl::lines3d(edge_path, color = "blue", lwd = 3)
#' rgl::points3d(lms, color = "red", size = 10)
#' @seealso [Units, scale and working ranges][Lithics3D_units]
#' @export
sPathConnect <- function(coords, mesh, path.choice = "any", closed = FALSE,
                         skip_winding_check = FALSE){
  lms <- mapOnMesh(coords, mesh) # Map input to nearest vertices
  lms.ids <- lms$vertex
  # We may be handed a closed loop and the closed option set to TRUE, so check:
  if (closed && !lms.ids[1] == lms.ids[length(lms.ids)]) {
    lms.ids <- c(lms.ids, lms.ids[1])
  }

  # TODO: Try parApply?
  m.path <- c()
  for (i in 1:(length(lms.ids) - 1)){
    p <- sPathQuery(lms.ids[i], lms.ids[i + 1], mesh,
                    path.choice = path.choice,
                    skip_winding_check = skip_winding_check)
    m.path <- c(m.path, p)
  }
  return(m.path)
}

#' @rdname sPathConnect
#' @export
path_connect <- sPathConnect
