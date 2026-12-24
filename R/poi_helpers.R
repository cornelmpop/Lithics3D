# Helpers for editing mesh_mark_pois() output

#' Cast and validate POI data
#'
#' Checks that an object has the structure and scene information expected from
#' POI editors such as [mesh_mark_pois()] and [poi_drop()].
#'
#' @param pois A data.frame-like object to cast as POI data.
#'
#' @return The input cast as a data.frame with the expected dimensions and
#' attributes. An error is raised if `pois` is invalid.
#'
#' @keywords internal
.as_pois <- function(pois) {
  
  # This function turns now into a caster, so non-data.frame input should
  # be cast as such and checked for compliance (i.e., 3+ columns).
  pois_obj <- as.data.frame(pois)
  if (!identical(dim(pois_obj), dim(pois)) || length(dim(pois_obj)) != 2 || (dim(pois_obj)[2] < 3 && dim(pois_obj)[2] != 0)) {
    stop("'pois' needs to be a data.frame-like object with at least 3 columns")
  }

  # Data integrity checks:
  if (nrow(pois_obj) > 0) {

    if (ncol(pois_obj) >= 4) {
      tag <- pois_obj[, 4]
      if (!is.numeric(tag) || !isTRUE(all(tag == seq_len(nrow(pois_obj))))) {
        stop("'Tag' must contain consecutive values starting at 1.")
      }
    }

    if (!all(is.numeric(pois_obj[, 1]),
             is.numeric(pois_obj[, 2]),
             is.numeric(pois_obj[, 3])) ||
        !all(is.finite(as.matrix(pois_obj[, 1:3])))) {
      stop("The first three columns must contain finite numeric coordinates.")
    }
  }

  # If this set is live, we need to return it untouched:
  scene_device <- attr(pois_obj, "rgl_device")
  if (isTRUE(scene_device %in% rgl::rgl.dev.list()))
  {
    # OK, we have a valid device. We don't want to change the user's active
    # window though, so keep track and reset on exit:
    current_dev <- rgl::cur3d()
    on.exit(rgl::set3d(current_dev, silent = TRUE))
    # Temporarily switch to the scene device
    rgl::set3d(scene_device, silent = TRUE)
    # Check if any of the POIs are here:
    scene_id <- attr(pois_obj, "scene_id")
    objects <- rgl::ids3d(type = "shapes", tags = TRUE)
    in_layer <- startsWith(objects$tag, paste0(scene_id, "/poi/"))
    
    if (any(in_layer, na.rm = TRUE)) {
      return(pois_obj)
    }
  }

  # If we are here, the scene is either not set or stale, so we'll redo it
  # when the time comes. For now, handle pristine (i.e., nothing set) and
  # partially complete data.frames:
  if (dim(pois_obj)[2] == 0) {
    pois_obj <- data.frame(x = numeric(0), y = numeric(0), z = numeric(0))
  }
  if (dim(pois_obj)[2] == 3) {
    pois_obj[, 4] <- seq_len(nrow(pois_obj))
  }
  if (dim(pois_obj)[2] == 4) {
    pois_obj[, 5] <- rep(NA, nrow(pois_obj))
  }

  # Ensure reserved names are set properly (may not be from a CSV import, for
  # instance). The rest of the names should remain untouched.
  names(pois_obj)[1:5] <- c("x", "y", "z", "Tag", "Uid")

  # Time has come: Attach scene-specific default attributes:
  attr(pois_obj, "scene_id") <- basename(tempfile("Lithics3D-pois-"))
  attr(pois_obj, "rgl_device") <- NA
  attr(pois_obj, "scene_style") <- list(prev_color = NA,
                                        size = 12,
                                        show_tags = FALSE)

  return(pois_obj)
}

#' Refresh a POI layer in an RGL scene
#'
#' Removes the scene objects associated with a set of points of interest (POIs)
#' and redraws that POI layer in its associated RGL device. Other scene objects
#' are left unchanged.
#'
#' @param pois A data frame returned by [mesh_mark_pois()].
#' @param mesh A triangular mesh object (`mesh3d`). It is used to position
#' displayed POI labels.
#'
#' @return `pois`, invisibly.
#'
#' @keywords internal
.refresh_poi_scene <- function(pois, mesh) {
  # Ensure the scene doesn't change if called from poi_drop and missing normals
  # prevent completion
  if (nrow(pois) > 0L && isTRUE(attr(pois, "scene_style")$show_tags) &&
      is.null(mesh$normals)) {
    stop("POI labels need vertex normals. Use Rvcg::vcgUpdateNormals() first.")
  }

  scene_id <- attr(pois, "scene_id")
  scene_style <- attr(pois, "scene_style")
  prev_color <- scene_style$prev_color
  size <- scene_style$size
  show_tags <- scene_style$show_tags
  
  rgl::set3d(attr(pois, "rgl_device"))

  # Remove all objects associated with this POI set.
  objects <- rgl::ids3d(type = "shapes", tags = TRUE)
  in_layer <- startsWith(objects$tag, paste0(scene_id, "/poi/"))
  rgl::pop3d(id = objects$id[which(in_layer)])
  
  
  # Handle a refresh by poi_drop where all pois have been dropped.
  if (nrow(pois) == 0) {
    return(invisible(pois))
  }

  point_size <- round(size * 0.8)
  if (point_size < 2) {
    point_size <- size
  }

  if (is.na(prev_color)) {
    if (nrow(pois) == 1) {
      point_color <- grDevices::hcl.colors(2, "Blue-Red 2", rev = TRUE)[2]
    } else {
      point_color <- grDevices::colorRampPalette(
        grDevices::hcl.colors(3, "Blue-Red 2", rev = TRUE))(nrow(pois))
    }
  } else {
    point_color <- rep(prev_color, nrow(pois))
  }
  
  scene_tags <- paste0(scene_id, "/poi/", pois$Tag)
  for (i in seq_len(nrow(pois))) {
    rgl::points3d(pois[i, 1:3], tag = scene_tags[i],
                  color = point_color[i], size = point_size)
  }
  if (show_tags) {
    poi_show_tags(pois, mesh, scene_tag = scene_tags)
  }
  invisible(pois)
}


#' Move a point of interest
#'
#' `r lifecycle::badge("experimental")`
#'
#' Replaces one existing point of interest (POI) with a newly selected point on
#' the mesh.
#'
#' @inheritParams poi_drop pois
#' @param id The value in the `Tag` column identifying the POI to move (which
#' corresponds to the value displayed by [poi_show_tags()] or
#' [mesh_mark_pois()] if run with `show_tags = TRUE`).
#' @param mesh A triangular mesh object (`mesh3d`) on which to select the new
#' point. When reusing an RGL window, ensure that the displayed mesh matches
#' `mesh`. If you have transformed the mesh and POIs, close the original
#' window before editing.
#' @param button,color,window_size Arguments passed directly to
#' [mesh_mark_pois()].
#' @param prev_color,size,show_tags Optional display arguments. If `NULL`,
#'   the current display settings are used when the associated scene is still
#'   open; otherwise, the defaults of [mesh_mark_pois()] are used.
#'
#' @return The updated POI data frame. Only the selected POI's coordinates
#' change. Its `Tag`, `Uid` and any user-defined values are preserved.
#' If no point is selected, the POI data are unchanged.
#'
#' @details
#' Only the scene objects belonging to this POI set are redrawn. Other objects
#' in the RGL scene are left unchanged.
#'
#' If the supplied POIs are no longer associated with an open RGL
#' scene in which they are displayed, a new window is opened and
#' the mesh and previously marked POIs are displayed.
#' 
#' @template pois
#'
#' @examplesIf interactive()
#' mesh <- mesh_recenter(demoFlake2$mesh)$mesh
#' pois <- mesh_mark_pois(mesh)
#' pois <- poi_move(pois, id = 1, mesh = mesh)
#'
#' @export
poi_move <- function(pois, id, mesh, button = "right", prev_color = NULL,
                     color = "red", size = NULL, window_size = NULL,
                     show_tags = NULL) {
  # Check the input first
  pois <- .as_pois(pois)
  
  # Re-use scene attributes if no new ones requested
  scene_style <- attr(pois, "scene_style")
  if (is.null(prev_color)) {
    prev_color <- scene_style$prev_color
  }
  if (is.null(size)) {
    size <- scene_style$size
  }
  if (is.null(show_tags)) {
    show_tags <- scene_style$show_tags
  }
  
  if (length(id) != 1 || !id %in% pois$Tag) {
    stop("'id' must identify exactly one existing POI.")
  }
  
  marked <- mesh_mark_pois(mesh, pois = pois, button = button,
                           prev_color = prev_color, color = color, size = size,
                           window_size = window_size, show_tags = show_tags,
                           max_new_pois = 1)
  
  # Return the new 'marked' set here, even though no POI data has changed,
  # because the attributes may have changed (e.g., rgl device may have been
  # stale)
  if (nrow(marked) == nrow(pois)) {
    return(marked)
  }
  
  marked[marked$Tag == id, 1:3] <- marked[nrow(marked), 1:3]
  pois <- marked[-nrow(marked), ]
  .refresh_poi_scene(pois, mesh)
  
  return(pois)
}

#' Move a point of interest (deprecated)
#'
#' `r lifecycle::badge("deprecated")`
#'
#' Use [poi_move()] instead. The arguments and behaviour are unchanged.
#'
#' @inherit poi_move params return
#' @export
move_poi <- function(pois, id, mesh, button = "right", prev_color = NULL,
                       color = "red", size = NULL, window_size = NULL,
                       show_tags = NULL) {
  .Deprecated("poi_move")
  poi_move(pois, id, mesh, button = button, prev_color = prev_color,
             color = color, size = size, window_size = window_size,
             show_tags = show_tags)
}


#' Insert a point of interest
#'
#' `r lifecycle::badge("experimental")`
#'
#' Inserts a newly selected point at a specified position in an ordered set of
#' points of interest (POIs). POIs at and after that position are shifted by one
#' and the `Tag` column is reindexed.
#'
#' @inheritParams poi_drop pois
#' @param id The position at which to insert the new POI. It must be between 1
#' and `nrow(pois) + 1`.
#' @inheritParams poi_move mesh
#' @param button,color,window_size Arguments passed directly to
#' [mesh_mark_pois()].
#' @param prev_color,size,show_tags Optional display arguments. If `NULL`,
#'   the current display settings are used when the associated scene is still
#'   open; otherwise, the defaults of [mesh_mark_pois()] are used.
#'
#' @return The updated POI data frame. The new POI has `NA` in `Uid` and
#' any user-defined columns. If no point is selected, the POI data are
#' unchanged.
#'
#' @details
#' Only the scene objects belonging to this POI set are redrawn. Other objects
#' in the RGL scene are left unchanged.
#' 
#' If the supplied POI set is non-empty and is not associated with
#' an open RGL scene in which the POIs are displayed, a new window
#' is opened and the mesh and previously marked POIs are displayed.
#' If the supplied POI set is empty, the current RGL window is used
#' if one is open (in which case the mesh must already be displayed).
#' Otherwise, a new window is opened and the mesh is displayed.
#'
#' @template pois
#'
#' @examplesIf interactive()
#' mesh <- mesh_recenter(demoFlake2$mesh)$mesh
#' pois <- mesh_mark_pois(mesh)
#' pois <- poi_insert(pois, id = 2, mesh = mesh)
#'
#' @export
poi_insert <- function(pois, id, mesh, button = "right", prev_color = NULL,
                       color = "red", size = NULL, window_size = NULL,
                       show_tags = NULL) {
  # Validate input
  pois <- .as_pois(pois)
  
  # Re-use scene parameters if no new ones requested
  scene_style <- attr(pois, "scene_style")
  if (is.null(prev_color)) {
    prev_color <- scene_style$prev_color
  }
  if (is.null(size)) {
    size <- scene_style$size
  }
  if (is.null(show_tags)) {
    show_tags <- scene_style$show_tags
  }

  if (length(id) != 1L || !id %in% seq_len(nrow(pois) + 1L)) {
    stop("'id' must be the position of the new POI.")
  }
  
  marked <- mesh_mark_pois(mesh, pois = pois, button = button,
                           prev_color = prev_color, color = color, size = size,
                           window_size = window_size, show_tags = show_tags,
                           max_new_pois = 1)
  
  # Return the new 'marked' set here, even though no POI data has changed,
  # because the attributes may have changed (e.g., rgl device may have been
  # stale)
  if (nrow(marked) == nrow(pois)) {
    return(marked)
  }
  
  row_order <- append(seq_len(nrow(pois)), nrow(marked), after = id - 1)
  pois <- marked[row_order, ]
  pois$Tag <- seq_len(nrow(pois))
  rownames(pois) <- NULL
  
  # Refresh the scene
  .refresh_poi_scene(pois, mesh)
  
  return(pois)
}

#' Insert a point of interest (deprecated)
#'
#' `r lifecycle::badge("deprecated")`
#'
#' Use [poi_insert()] instead. The arguments and behaviour are unchanged.
#'
#' @inherit poi_insert params return
#' @export
insert_poi <- function(pois, id, mesh, button = "right", prev_color = NULL,
                       color = "red", size = NULL, window_size = NULL,
                       show_tags = NULL) {
  .Deprecated("poi_insert")
  poi_insert(pois, id, mesh, button = button, prev_color = prev_color,
             color = color, size = size, window_size = window_size,
             show_tags = show_tags)
}

#' Remove points of interest by identifier
#'
#' `r lifecycle::badge("experimental")`
#'
#' Removes one or more points of interest (POIs) and reindexes the `Tag` column
#' so that it contains consecutive values starting at 1. By default, the
#' scene is not redrawn.
#'
#' @param pois A data.frame-like object containing previously
#' marked POIs, with finite numeric X, Y and Z coordinates in the first
#' three columns, in mesh units. If supplied, the fourth column must
#' contain consecutive numeric identifiers starting at 1, in row order.
#' The fifth column is reserved for internal use. Additional user-defined
#' columns are preserved.
#' 
#' @param ids Values in the `Tag` column identifying the POIs to remove.
#' @param mesh A triangular mesh object (`mesh3d`). Required when
#' `refresh_scene = TRUE`.
#' @param refresh_scene Logical. If `TRUE`, refresh the POI layer
#' when its associated RGL device is open. Ensure that the displayed
#' mesh matches `mesh`, as the mesh itself is not redrawn.
#' If `FALSE`, the default, modify only the POI data.
#'
#' @return A data frame containing the remaining POIs in their original
#' order. Each remaining POI retains its `Uid` and any user-defined values.
#'
#' @details
#' Refreshing with `refresh_scene = TRUE` redraws only the objects belonging to
#' this POI set. Other objects in the RGL scene are left unchanged. If the
#' associated device is no longer open, the data are updated without opening a
#' new scene.
#'
#' If you intend to resume marking POIs in the same scene using
#' [mesh_mark_pois()], set `refresh_scene = TRUE`.
#'
#' @template pois
#'
#' @examples
#' pois <- demoFlake2$lms
#' pois <- poi_drop(pois, ids = c(2, 3))
#' @examplesIf interactive()
#' mesh <- mesh_recenter(demoFlake2$mesh)$mesh
#' pois <- mesh_mark_pois(mesh)
#' pois <- poi_drop(pois, ids = c(2, 3))
#'
#' @export
poi_drop <- function(pois, ids, mesh = NULL, refresh_scene = FALSE) {
  
  # Verify the input
  pois <- .as_pois(pois)
  
  if (refresh_scene && is.null(mesh)) {
    stop("'mesh' is required when 'refresh_scene = TRUE'.")
  }
  
  missing_ids <- setdiff(ids, pois$Tag)
  if (length(missing_ids) > 0) {
    stop("Some requested POI IDs do not exist.")
  }
  
  pois <- pois[!pois$Tag %in% ids, ]
  pois$Tag <- seq_len(nrow(pois))
  rownames(pois) <- NULL
  
  # If requested, and the rgl device is still active, refresh the scene
  if (refresh_scene && attr(pois, "rgl_device") %in% rgl::rgl.dev.list()) {
    .refresh_poi_scene(pois, mesh)
  }
  
  return(pois)
}

#' Remove points of interest by identifier (deprecated)
#'
#' `r lifecycle::badge("deprecated")`
#'
#' Use [poi_drop()] instead. The arguments and behaviour are unchanged.
#'
#' @inherit poi_drop params return
#' @export
drop_poi_ids <- function(pois, ids, mesh = NULL, refresh_scene = FALSE) {
  .Deprecated("poi_drop")
  poi_drop(pois, ids, mesh = mesh, refresh_scene = refresh_scene)
}

#' Show stored Points of Interest (POIs) on a mesh
#'
#' `r lifecycle::badge("experimental")`
#'
#' Displays previously recorded POIs on a mesh without entering interactive
#' point selection mode. A new scene is always created and existing scenes
#' remain unchanged.
#'
#' @inheritParams mesh_mark_pois mesh
#' @inheritParams poi_drop pois
#' @param show_tags Logical. If `TRUE`, display POI identifiers using
#'   [poi_show_tags()]. If `FALSE` (default), hide them.
#'
#' @return The new `rgl` device ID, invisibly.
#'   
#' @template pois
#'
#' @examplesIf interactive()
#' # Recenter the mesh and its saved POIs/landmarks
#' res <- mesh_recenter(mesh = demoFlake2$mesh, coords = demoFlake2$lms)
#' # Make sure normals are updated so tags can be shown
#' mesh <- Rvcg::vcgUpdateNormals(res$mesh)
#' rgl_dev <- mesh_show_pois(mesh = mesh, pois = res$coords, show_tags = TRUE)
#'
#' @export
mesh_show_pois <- function(mesh, pois, show_tags = FALSE) {
  if (!inherits(mesh, "mesh3d")) {
    stop("'mesh' must be a mesh3d object.")
  }

  if (!is.logical(show_tags) || length(show_tags) != 1L || is.na(show_tags)) {
    stop("'show_tags' must be set to TRUE or FALSE")
  }
  # Ignore any editing scene and its display settings. It's safer to simply
  # display a new window when the user simply wants to see a POI projection.
  # Safer because the mesh may have been modified (e.g., by functions such as
  # mesh_recenter, and the POI data/attributes don't keep track of that)
  attr(pois, "rgl_device") <- NULL
  pois <- .as_pois(pois)
  if (nrow(pois) > 0 && show_tags && is.null(mesh$normals)) {
    stop("POI labels need vertex normals. Use Rvcg::vcgUpdateNormals() first.")
  }

  current <- rgl::cur3d()
  device <- rgl::open3d()
  if (current != 0) on.exit(rgl::set3d(current, silent = TRUE))
  
  attr(pois, "rgl_device") <- device
  attr(pois, "scene_style")$show_tags <- show_tags
  rgl::shade3d(mesh, color = "green")
  .refresh_poi_scene(pois, mesh)
  invisible(device)
}
