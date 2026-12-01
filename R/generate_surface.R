#'@title generate_surface
#'
#'@description Makes the base below the 3D elevation map.
#'
#'@param heightmap A two-dimensional matrix, where each entry in the matrix is the elevation at that point. All points are assumed to be evenly spaced.
#'@param zscale Default `1`. The ratio between the x and y spacing (which are assumed to be equal) and the z axis. For example, if the elevation levels are in units
#'of 1 meter and the grid values are separated by 10 meters, `zscale` would be 10.
#' @param geographic_aspect Default `get_scene_geographic_aspect()`. Geographic
#' aspect metadata used to scale the horizontal axes.
#'@keywords internal
generate_surface = function(
  heightmap,
  zscale,
  geographic_aspect = get_scene_geographic_aspect()
) {
  nr = nrow(heightmap)
  nc = ncol(heightmap)
  origin = terrain_quad_origins(heightmap)
  if (!length(origin)) {
    return(list(
      verts = matrix(numeric(), 0L, 3L),
      inds = matrix(integer(), 3L, 0L),
      texcoords = matrix(numeric(), 0L, 2L)
    ))
  }
  vertex_matrix_row = matrix(seq_len(nr) - 1, nrow = nr, ncol = nc) -
    (nr - 1) / 2
  vertex_matrix_col = matrix(
    seq_len(nc) - 1,
    nrow = nr,
    ncol = nc,
    byrow = TRUE
  ) -
    (nc - 1) / 2
  row_vert = c(vertex_matrix_row)
  col_vert = c(vertex_matrix_col)
  verts = matrix(c(row_vert, c(heightmap) / zscale, col_vert), ncol = 3L)
  verts = apply_geographic_aspect_to_vertices(
    verts,
    aspect = geographic_aspect
  )

  # Both triangles of each complete grid square share the same diagonal.
  across = origin + nr
  down = origin + 1L
  triangles = matrix(
    rbind(origin, across, down, down, across, across + 1L),
    nrow = 3L
  )

  #Set NA values to mean height since rgl uses all the vertices to determine the bounding box
  #(even if they aren't referenced in indices)
  verts[is.na(verts[, 2L]), 2L] = mean(verts[, 2L], na.rm = TRUE)

  texcoords_x = matrix(
    seq(0, 1, length.out = nr),
    nrow = nr,
    ncol = nc,
    byrow = FALSE
  )
  texcoords_y = matrix(
    seq(1, 0, length.out = nc),
    nrow = nr,
    ncol = nc,
    byrow = TRUE
  )

  texcoords = matrix(c(c(texcoords_x), c(texcoords_y)), ncol = 2L)

  return(list(
    verts = verts,
    inds = triangles,
    texcoords = texcoords
  ))
}

#' @param heightmap Terrain elevation matrix.
#' @return Linear indices of the first corner of every complete terrain square.
#' @keywords internal
#' @noRd
terrain_quad_origins = function(heightmap) {
  nr = nrow(heightmap)
  nc = ncol(heightmap)
  if (nr < 2L || nc < 2L) {
    return(integer())
  }
  grid = matrix(seq_along(heightmap), nr, nc)
  origin = as.vector(grid[-nr, -nc, drop = FALSE])
  finite = is.finite(heightmap)
  origin[
    finite[origin] &
      finite[origin + 1L] &
      finite[origin + nr] &
      finite[origin + nr + 1L]
  ]
}

#' @param heightmap Terrain elevation matrix.
#' @return A rendering copy with samples outside every complete grid square masked.
#' @keywords internal
#' @noRd
terrain_surface_heightmap = function(heightmap) {
  if (min(dim(heightmap)) >= 2L && all(is.finite(heightmap))) {
    return(heightmap)
  }
  origin = terrain_quad_origins(heightmap)
  nr = nrow(heightmap)
  used = rep(FALSE, length(heightmap))
  used[origin] = TRUE
  used[origin + 1L] = TRUE
  used[origin + nr] = TRUE
  used[origin + nr + 1L] = TRUE
  heightmap[!used] = NA_real_
  heightmap
}
