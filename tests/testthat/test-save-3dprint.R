# Read the exported records independently of the STL writer.
read_binary_stl_triangles = function(filename) {
  con = file(filename, "rb")
  on.exit(close(con))
  expect_length(readBin(con, "raw", 80L), 80L)
  triangle_count = readBin(con, "integer", 1L, size = 4L, endian = "little")
  expect_length(triangle_count, 1L)
  expect_gt(triangle_count, 0L)
  expect_equal(file.info(filename)$size, 84 + 50 * triangle_count)

  records = matrix(readBin(con, "raw", 50L * triangle_count), nrow = 50L)
  # Each record has twelve float32 values and two attribute bytes.
  values = matrix(
    readBin(
      as.vector(records[1:48, , drop = FALSE]),
      "numeric",
      12L * triangle_count,
      size = 4L,
      endian = "little"
    ),
    nrow = 12L
  )
  triangles = t(values[4:12, , drop = FALSE])
  expect_true(all(is.finite(triangles)))
  return(triangles)
}

# Expand indexed and unindexed RGL objects into one row per triangle.
rgl_stl_triangles = function(id) {
  vertices = rgl::rgl.attrib(id, "vertices")
  indices = as.vector(rgl::rgl.attrib(id, "indices"))
  if (length(indices)) {
    vertices = vertices[indices, , drop = FALSE]
  }
  return(matrix(t(vertices), ncol = 9L, byrow = TRUE))
}

# Weld float32 coordinates at 0.0001 mm before counting undirected edges.
stl_edge_incidence = function(triangles) {
  vertices = matrix(t(triangles), ncol = 3L, byrow = TRUE)
  vertex_keys = apply(round(vertices, 4), 1L, paste, collapse = ",")
  vertex_ids = matrix(
    match(vertex_keys, unique(vertex_keys)), ncol = 3L, byrow = TRUE
  )
  edges = rbind(
    vertex_ids[, c(1, 2)], vertex_ids[, c(2, 3)], vertex_ids[, c(3, 1)]
  )
  edge_keys = paste(
    pmin(edges[, 1], edges[, 2]), pmax(edges[, 1], edges[, 2]), sep = ","
  )
  return(table(edge_keys))
}

test_that("save_3dprint exports the bottom plate of a masked heightmap", {
  local_rgl_use_null()
  on.exit(rgl::close3d(), add = TRUE)
  filename = tempfile(fileext = ".stl")
  on.exit(unlink(filename), add = TRUE)

  # Reproduce #352: volcano masked to a circle, with NA outside its boundary.
  hm = volcano
  radius = min(dim(hm)) / 2
  outside = (row(hm) - nrow(hm) / 2)^2 +
    (col(hm) - ncol(hm) / 2)^2 > radius^2
  hm[outside] = NA
  plot_3d_test(height_shade(hm), hm, zscale = 3, solid = TRUE, shadow = FALSE)
  ids = rgl::ids3d(tags = TRUE)
  bottom_id = ids$id[ids$tag == "basebottom"]
  expect_length(bottom_id, 1L)
  # RGL retains the full grid extent, including unreferenced masked vertices.
  expected_bottom = rgl_stl_triangles(bottom_id) * 100 / max(dim(hm) - 1)

  suppressMessages(save_3dprint(filename, max_width = 100, rotate = FALSE))
  triangles = read_binary_stl_triangles(filename)
  y = triangles[, c(2, 5, 8), drop = FALSE]
  bottom = triangles[rowSums(abs(y - min(y)) < 1e-5) == 3L, , drop = FALSE]
  expect_gt(nrow(bottom), 0L)
  # Match every bottom face, including its winding, after float32 export.
  expect_equal(dim(bottom), dim(expected_bottom))
  expect_equal(bottom, expected_bottom, tolerance = 1e-6)

  edge_counts = stl_edge_incidence(triangles)
  expect_true(all(edge_counts == 2L))
})

test_that("save_3dprint retains the ordinary base of an unmasked heightmap", {
  local_rgl_use_null()
  on.exit(rgl::close3d(), add = TRUE)
  filename = tempfile(fileext = ".stl")
  on.exit(unlink(filename), add = TRUE)

  hm = volcano
  plot_3d_test(height_shade(hm), hm, zscale = 3, solid = TRUE, shadow = FALSE)
  ids = rgl::ids3d(tags = TRUE)
  expect_false(any(ids$tag == "basebottom"))
  base_id = ids$id[ids$tag == "base"]
  expect_length(base_id, 1L)
  base = rgl_stl_triangles(base_id) * 100 / max(dim(hm) - 1)
  base_y = base[, c(2, 5, 8), drop = FALSE]
  expected_bottom = base[
    rowSums(abs(base_y - min(base_y)) < 1e-5) == 3L, , drop = FALSE
  ]
  expect_gt(nrow(expected_bottom), 0L)

  suppressMessages(save_3dprint(filename, max_width = 100, rotate = FALSE))
  triangles = read_binary_stl_triangles(filename)
  y = triangles[, c(2, 5, 8), drop = FALSE]
  bottom = triangles[rowSums(abs(y - min(y)) < 1e-5) == 3L, , drop = FALSE]
  expect_equal(dim(bottom), dim(expected_bottom))
  expect_equal(bottom, expected_bottom, tolerance = 1e-6)
})
