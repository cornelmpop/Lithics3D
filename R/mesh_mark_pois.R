#' Determine Point of Interest (POI) on a mesh surface using ray tracing
#'
#' `r lifecycle::badge("experimental")`
#'
#' Determines the location of a POI on the mesh surface using ray tracing. This
#' function is used internally by the [mesh_mark_pois()] function to convert a
#' point selected in the viewing window into 3D coordinates on
#' the visible surface of the mesh; it may not be very useful in other contexts.
#'
#' @param ray A 2x3 matrix containing the x, y, and z coordinates of
#' two points defining a ray. Intersections are sought in both
#' directions from the first point.
#'
#' @param mesh A triangular mesh object (`mesh3d`).
#' 
#' @return A numeric vector containing the x, y, and z coordinates of
#' the intersection closest to the first point in `ray`, or a numeric
#' matrix with zero rows and three columns if no intersection is found.
#'
#' @examples
#' # Locate a point on the upper surface of the sphere:
#' ray <- rbind(c(0, 0, 2), c(0, 0, -2))
#' poi_proj(ray, demoSphere)
#'
#' # Reverse the ray to locate the corresponding point on the
#' # opposite surface:
#' poi_proj(ray[2:1, ], demoSphere)
#'
#' @details The function uses ray tracing to project the given ray onto the
#' mesh surface and finds the closest intersection point. If the ray does not
#' intersect with the mesh, an empty object is returned.
#'
#' @concept ray tracing
#' @concept points of interest
#' @seealso [mesh_intersect_rays()] for the ray tracing implementation.
#' @export
poi_proj <- function(ray, mesh) {

  # Basic input checking to make sure we don't do something silly
  stopifnot(identical(dim(ray), as.integer(c(2, 3))))

  res <- mesh_intersect_rays(matrix(c(ray[1, ], ray[2, ]), nrow = 1), mesh)

  if (nrow(res[[1]]) == 0) {
    return(res[[1]]) # Return empty object
  }

  # Find closest mesh intersect to original poi selection:
  res_d <- as.matrix(stats::dist(rbind(ray[1, ], res[[1]]),
                                 method = "euclidean"))
  res_i <- which.min(res_d[2:nrow(res_d), 1])

  return(res[[1]][res_i, ])
}
#' Project a point of interest onto a mesh (deprecated)
#'
#' `r lifecycle::badge("deprecated")`
#'
#' Use [poi_proj()] instead. The arguments and behaviour are unchanged.
#'
#' @inherit poi_proj params return
#' @export
proj_poi <- function(ray, mesh) {
  .Deprecated("poi_proj")
  poi_proj(ray, mesh)
}


#' Drop the last point of interest (POI) (deprecated).
#'
#' `r lifecycle::badge("deprecated")`
#'
#' Use [poi_drop_last()] instead. With the default arguments, both
#' functions update the associated RGL scene in the same way.
#'
#' @inherit poi_drop_last return
#' @note
#' - The input is not modified in place
#' - The function only performs minimal checks of whether the scene has been
#' changed since the [mesh_mark_pois()] function was called to generate the
#' `pois` object.
#'
#' @param pois A data frame output by the [mesh_mark_pois()]
#' function, containing information about points of interest (POIs).
#'
#' @param tt_override A boolean parameter used for internal testing. It should
#' never be set to TRUE.
#'
#' @examplesIf interactive()
#' # Example usage:
#' # Create a dataset with marked POIs
#' mesh <- mesh_recenter(demoFlake2$mesh)$mesh
#' pois <- mesh_mark_pois(mesh)
#'
#' # Drop the last POI and update the 3D scene
#' pois <- poi_drop_last(pois)
#'
#' @export
drop_poi <- function(pois, tt_override = FALSE) {
  .Deprecated("poi_drop_last")
  .poi_drop_last(pois, tt_override = tt_override)
}

#' Drop the last point of interest (POI)
#'
#' `r lifecycle::badge("experimental")`
#'
#' Removes the last POI and any associated label and connector from
#' the RGL scene. Assign the result back to `pois` to keep the data
#' in sync with the scene.
#'
#' @param pois A non-empty POI data frame associated with an open RGL
#'   scene, e.g., one returned by [mesh_mark_pois()].
#'   The point representing the last POI must still be present in the
#'   associated scene, with matching coordinates and identifier, so make
#'   sure you don't edit the data manually.
#'
#' @return The POI data frame without its last row. The remaining POIs
#'   retain their coordinates, identifiers and any user-defined values.
#'
#' @note
#' The input data frame is not modified in place. The function checks
#' that the last POI matches its representation in the scene, but does
#' not verify that the remaining POIs are in sync with the scene.
#'
#' Alternatively, [poi_drop()] can be used to remove the last POI
#' and redraw the entire POI layer by supplying the mesh and setting
#' `refresh_scene = TRUE`. Unlike [poi_drop_last()], this function
#' can also be used when the associated scene is no longer available.
#' 
#' @examplesIf interactive()
#' mesh <- mesh_recenter(demoFlake2$mesh)$mesh
#' pois <- mesh_mark_pois(mesh)
#' if (nrow(pois) > 0) {
#'   pois <- poi_drop_last(pois)
#'
#'   # Alternatively, remove the last POI and refresh the POI layer:
#'   # pois <- poi_drop(pois, ids = nrow(pois), mesh = mesh,
#'   #                  refresh_scene = TRUE)
#' }
#'
#' @keywords 3D landmark interactive
#' @template pois
#' @export
poi_drop_last <- function(pois) {
  .poi_drop_last(pois)
}

#' @keywords internal
.poi_drop_last <- function(pois, tt_override = FALSE) {

  # Cast to ensure compliance with current POI specs.
  pois <- .as_pois(pois)

  if (nrow(pois) == 0) {
    stop("Invalid input. 'pois' must be a non-empty data frame.")
  }

  poi_tag <- pois[nrow(pois), "Tag"] # Get the tag of the last POI
  #if (is.null(poi_tag)) {
  #  stop("Invalid input: Could not find a tag for the last POI.")
  #}

  #if (cur3d() == 0 || !(length(tagged3d(tags = poi_tag)) == 1)) {
  #  if (tt_override == FALSE) {
  if (tt_override == FALSE) {
    #if (cur3d() == 0) {
    rgl_device <- attr(pois, "rgl_device")
    scene_id <- attr(pois, "scene_id")
    if(length(rgl_device) != 1 || !rgl_device %in% rgl::rgl.dev.list() || length(scene_id) != 1) {
      stop("Error: 3D scene closed, modified, or out of sync with POI list.")
    }

    rgl::set3d(rgl_device)
    scene_tag <- paste0(scene_id, "/poi/", poi_tag)
    # Find the last POI within its own layer and device:
    scene_ids <- ids3d(type = "shapes")
    point_ids <- scene_ids$id[scene_ids$type == "points"]
    point_ids <- intersect(tagged3d(tags = scene_tag), point_ids)
    
    # Verify that the scene point still matches the supplied POI.
    poi_xyz <- as.numeric(pois[nrow(pois), c("x", "y", "z")])
    coord_matches <- logical(length(point_ids))
    for (i in seq_along(point_ids)) {
      point_xyz <- rgl.attrib(point_ids[i], "vertices")[1, 1:3]
      coord_matches[i] <- isTRUE(all.equal(unname(point_xyz), poi_xyz,
                                           tolerance = 1e-7))
    }
    point_ids <- point_ids[coord_matches]

    if (length(point_ids) != 1) {
      stop("Error: 3D scene closed, modified, or out of sync with POI list.")
    }
  }

  pois <- pois[-nrow(pois), ] # Drop last POI.

  # If not in a test environment, and we got this far, drop the tag and any
  # associated label and connector objs.
  if (tt_override == FALSE) {
    pop3d(id = tagged3d(tags = scene_tag)) # Remove POI from current 3D scene
  }

  return(pois) # Return modified input
}


#' Interactively record points of interest (POIs) on the surface of a 3D mesh.
#'
#' `r lifecycle::badge("experimental")`
#'
#' This function enables interactive recording of POIs on a 3D mesh. It displays
#' the mesh along with any previously marked POIs and allows users to select
#' new POIs using a mouse-driven interface. POIs are marked by clicking on the
#' mesh surface. The function returns a data frame containing the marked POIs.
#'
#' @param mesh A triangular mesh object (`mesh3d`). Displaying POI labels
#' requires vertex normals in `mesh$normals`. Use [Rvcg::vcgUpdateNormals()]
#' to compute them. Ensure that mesh faces are consistently wound and
#' outward facing (i.e., counter-clockwise when viewed from outside), as the
#' direction of the normals determines the placement of labels.
#'
#' @param pois (Optional) A data.frame-like object containing previously
#' marked POIs, with finite numeric X, Y and Z coordinates in the first
#' three columns, in mesh units. If supplied, the fourth column must
#' contain consecutive numeric identifiers starting at 1, in row order.
#' The fifth column is reserved for internal use. Additional user-defined
#' columns are preserved (see Details).
#'
#' @param button The mouse button used for marking POIs. Defaults to "right".
#' See [rgl::rgl.select()] for details.
#'
#' @param prev_color The color used to display previously marked POIs.
#' Defaults to NA, which results in automatically generated colors along a
#' reversed "Blue-Red 2" palette (see [grDevices::hcl.colors()] for details), so
#' that the order in which the POIs were marked can be visualized.
#'
#' @param color The color for newly marked POIs. Defaults to "red".
#'
#' @param size The size of the POI markers. Defaults to 12. Adjust as needed
#' for visibility.
#' 
#' @param window_size The parameters of the window to open, specified as an integer
#' vector of length 4 specifying the interactive window location in
#' pixels: `c(left, top, right, bottom)`.
#'
#' @param show_tags Logical. If `TRUE`, display each POI's `Tag` using
#' [poi_show_tags()]. Defaults to `FALSE`.
#' 
#' @param max_new_pois Maximum number of new POIs to record before returning.
#' Defaults to `Inf`.
#'
#' @param new_scene Logical. If `TRUE`, open a new RGL window displaying
#' the supplied mesh and any starting POIs. The returned POIs are associated
#' with the new window. Existing scenes remain unchanged. Defaults to `FALSE`.
#'
#' @return A data frame with columns `x`, `y`, `z`, `Tag` and `Uid`, followed
#' by any user-defined columns in `pois`. New POIs have `NA` in `Uid` and
#' any user-defined columns.
#'
#' @details
#' This function uses the 'rgl' package to provide an interactive 3D
#' environment for marking POIs. By default, if the supplied POIs are associated
#' with an existing RGL scene in which they are still displayed, that
#' scene is reused. Otherwise, if previously marked POIs are supplied
#' (e.g., from a CSV file), a new window is opened and the mesh and
#' POIs are displayed.
#'
#' By default, when starting a new POI set, the current RGL window is used if
#' one is open. In this case, the mesh must already be displayed. Otherwise,
#' a new window is opened and the mesh is displayed automatically.
#'
#' When reusing a window, ensure that the displayed mesh matches `mesh`.
#' Clicks are projected onto the supplied mesh. If you have recentered or
#' rotated the mesh, transform the POIs with it and set `new_scene = TRUE`.
#'
#' Users can mark new POIs by clicking on the mesh surface and hitting the ESC
#' button on the keyboard when done (note: the RGL window should not be closed
#' while the function is running). The marked POIs are displayed as colored
#' markers, and their coordinates are stored in the returned data frame.
#'
#' @section POI data:
#' 
#' Points of Interest (POIs), which may be homologous landmarks,
#' semi-landmarks, or other surface points that are of analytical interest, are
#' stored as NxM data.frame objects, with the first five (5) columns reserved
#' and the rest (arbitrary number) available for general use.
#' This data.frame object also has a set of extended attributes, which are
#' set by an internal caster. These attributes, described below, allow the
#' edit functions to work across multiple scenes.
#'
#' The reserved data.frame columns (first 5), which should not be reordered
#' by users and whose names are re-set by the internal caster, are:
#' 
#' - `x`, `y`, `z` (cols 1 - 3): The coordinates of the POI, in mesh units.
#'
#' - `Tag` (col 4): The current order of the POIs, 1 to N. The `id` argument of
#'   the editing function refers to the value stored in this column. Note that
#'   operations that modify POI order, such as the `poi_insert()` and
#'   `poi_drop()` change the values in this column.
#'
#' - `Uid` (col 5): Reserved for internal permanent POI IDs. Do not modify.
#'  
#' The extended attributes should never be modified directly by users. As these
#' are internal, they may change between releases, so the following list
#' pertains only to the current version of this function:
#' 
#' - scene_id: A unique name for this POI set, with the name prefixed by
#'   "Lithics3D-pois-". Needed to distinguish this POI set within an `rgl`
#'   scene.
#'   
#' - rgl_device: An integer identifying the (`rgl`) window the set is currently
#'   drawn in. This number only has meaning within a given R session.
#'   
#' - scene_style: A list of scene style attributes used for redrawing the
#'   scenes with consistent properties. The values are:
#'   
#'   + prev_color: the colour of the previously marked POIs, or NA (default).
#'     NA means a blue-to-red gradient by order, which is useful for
#'     increasing the salience of ordering errors even when labels shown (i.e.,
#'     when `show_tags` is set to TRUE).
#'     
#'   + size: the size of the drawn spheres that mark the POI position.
#'   
#'   + show_tags: logical value indicating whether tags should be displayed.
#' 
#' @examplesIf interactive()
#' # Example usage:
#' # Create a dataset with marked POIs
#' mesh <- mesh_recenter(demoFlake2$mesh)$mesh # Ensure the mesh is centered
#' pois <- mesh_mark_pois(mesh)
#'
#' # Drop the last POI and update the 3D scene
#' pois <- poi_drop_last(pois)
#'
#' # Close the 3D scene
#' rgl::close3d()
#'
#' # Plot the mesh again, showing previously marked POIs
#' pois <- mesh_mark_pois(mesh, pois)
#'
#' # Close the 3D scene
#' rgl::close3d()
#'
#' # Resume marking on a recentered mesh in a separate window
#' original <- mesh_mark_pois(demoFlake2$mesh, demoFlake2$lms)
#' first <- rgl::cur3d()
#' r <- mesh_recenter(demoFlake2$mesh, original)
#' centered <- mesh_mark_pois(r$mesh, r$coords, new_scene = TRUE)
#' rgl::close3d()
#' rgl::close3d(first)
#'
#' @template pois
#'
#' @keywords 'landmark' 'digitization' '3D scanning' 'points of interest' 'interactive' 'rgl' 'mesh marking' 'POI tagging' 'mesh digitization' 'landmark capture' 'interactive 3D' 'mesh annotation' 'surface digitization'
#' @seealso
#' * [rgl::material3d()] for details on the prev_color, color, and size
#'   parameters.
#' @export
mesh_mark_pois <- function(mesh, pois = data.frame(), button = "right",
                           prev_color = NA, color = "red", size = 12,
                           window_size = NULL, show_tags = FALSE,
                           max_new_pois = Inf, new_scene = FALSE) {

  #poi_vnames <- c("x", "y", "z", "Tag")

  # Validate max_new_pois:
  if (max_new_pois <= 0 ||
      (is.finite(max_new_pois) && max_new_pois %% 1 != 0)) {
    stop("'max_new_pois' must be a positive whole number or Inf.")
  }


  ## Check input pois:
  #if (nrow(pois) > 0 && !identical(names(pois), poi_vnames)) {
  #  stop("Input POIs should be a previous output of this function")
  #}
  # Check that the mesh is... a mesh.
  if (!inherits(mesh, "mesh3d")) {
    stop("Invalid input. 'mesh' must be a mesh3d object.")
  }
  if (!is.logical(new_scene) || length(new_scene) != 1L || is.na(new_scene)) {
    stop("'new_scene' must be set to TRUE or FALSE")
  }
  if (!is.logical(show_tags) || length(show_tags) != 1L || is.na(show_tags)) {
    stop("'show_tags' must be set to TRUE or FALSE")
  }
  if (show_tags && is.null(mesh$normals)) {
    stop("POI labels need vertex normals. Use Rvcg::vcgUpdateNormals() first.")
  }

  if (new_scene) attr(pois, "rgl_device") <- NULL

  # Moved here because the checks must happen before the scene is
  # touched.
  # Cast with as_pois to validate and set required attributes
  pois <- .as_pois(pois)

  # Check the rgl device associated with the poi data:
  rgl_device <- attr(pois, "rgl_device")
  rebuild_scene <- new_scene
  if (!is.null(rgl_device) && nrow(pois) > 0) {
    if (rgl_device %in% rgl.dev.list()) {
        set3d(rgl_device)
      } else {
        rebuild_scene <- TRUE
    }
  }
  
  # Keep track of previous POIs, if supplied, and identify all scene objects
  # belonging to this POI set:
  initial_n <- nrow(pois)
  scene_id <- attr(pois, "scene_id")
  #if (is.null(scene_id)) {
  #  scene_id <- basename(tempfile("Lithics3D-pois-"))
  #}

  # Set display size for previous POIs at 80% of POIs to be marked.
  ppoi_size <- round(size * 0.8)
  # Ensure the resulting size is reasonable or default to what user requested:
  if (ppoi_size < 2) {
    ppoi_size <- size
  }

  # If there is no open RGL window, open a new window and
  # plot the mesh and previous POIs:
  if (rebuild_scene || cur3d() == 0) {
    if (is.null(window_size)) {
        open3d()
      } else {
      open3d(windowRect = window_size)
    }
    shade3d(mesh, color = "green")
    if (nrow(pois) > 0) {
      if (is.na(prev_color)) {
        if (nrow(pois) == 1) {
          # If only one input, show the last color that would normally be
          # displayed with more POIs. NOTE: As of R 4.2.3, there is a bug in
          # the hcl.colors function - can't run the following with an n of 1,
          # contrary to what their docs say.
          poi_col <- grDevices::hcl.colors(2, "Blue-Red 2", rev = TRUE)[2]
        } else {
          poi_col <- grDevices::colorRampPalette(
            grDevices::hcl.colors(3, "Blue-Red 2", rev = TRUE))(nrow(pois))
        }
      } else {
        poi_col <- rep(prev_color, nrow(pois))
      }

      scene_tags <- paste0(scene_id, "/poi/", pois$Tag)
      for (i in seq_len(nrow(pois))) {
        points3d(pois[i, 1:3], tag = scene_tags[i],
                 color = poi_col[i], size = ppoi_size)
      }
      if (show_tags) {
        poi_show_tags(pois, mesh, scene_tag = scene_tags)
      }
    }
  }
  rgl_device <- cur3d()
  
  message("Ready to mark POIs. Press ESC when done...")
  while (TRUE) {

    # Exit the loop if running in a testing environment:
    if (identical(Sys.getenv("TESTTHAT"), "true")) {
      break
    }

    # Grab mouse location in user coordinates.
    poi_coord <- rgl.select(button = button, dev = rgl_device)
    if (!exists("poi_coord") || is.null(poi_coord)) {
      break
    }
    # Ensure we're still in the same window:
    set3d(rgl_device)
    
    
    # Translate coordinates to a ray defined by two points (note: we are
    # discarding here the second set of coordinates, which corresponds to the
    # other corner of the selection rectangle), in scene coordinates (from
    # window coordinates):
    ray <- rgl.window2user(x = c(poi_coord[1], poi_coord[1]),
                           y = c(poi_coord[2], poi_coord[2]),
                           z = c(0, 0.1))

    # Find matching point on mesh surface (note: the function here could be
    # replaced with something better/faster):
    poi_coord <- poi_proj(ray, mesh)

    if (length(poi_coord) > 0) {
      tag <- nrow(pois) + 1L # Keep as integer
      #points3d(rbind(poi_coord, poi_coord), tag = tag,
      poi_scene_tag <- paste0(scene_id, "/poi/", tag)
      points3d(matrix(poi_coord, nrow = 1), tag = poi_scene_tag,
               col = color, size = size)
      ##pois <- rbind(pois, c(poi_coord, tag))
      # as.list to keep poi_coord as double AND tag as int
      pois[nrow(pois) + 1, 1:4] <- c(as.list(poi_coord), tag)
       
      # No longer needed because pois are now cast 
      #names(pois) <- poi_vnames
      
      # Enable support for show_tags
      if (show_tags) {
        #scene_tag <- paste0("Lithics3D-poi-", point_id)
        poi_show_tags(pois[nrow(pois), ], mesh, scene_tag = poi_scene_tag)
      }
      
      if (nrow(pois) - initial_n >= max_new_pois) {
        break
      }
      
    } else {
      message("Selected point not on the mesh surface. Try again.")
    }

    rm(poi_coord)
  }

  # No longer needed, since .as_pois ensures correctness above.
  #if (nrow(pois) > 0) {
  #  names(pois) <- poi_vnames
  #}

  # Attach scene-specific attributes:
  attr(pois, "scene_id") <- scene_id
  attr(pois, "rgl_device") <- rgl_device
  attr(pois, "scene_style") <- list(prev_color = prev_color,
                                    size = size,
                                    show_tags = show_tags)
  
  return(pois)
}
