test_that("tiled stream clipping preserves fragments and terrain heights", {
  skip_if_not_installed("sf")

  heightmap = outer(seq_len(39L), seq_len(43L), function(x, z) {
    0.1 * x * z + sin(x + z)
  })
  heightmap[18:21, 20:22] = NA_real_
  scale = c(1.4, 0.65)
  lines = list(
    rbind(c(-25, -8), c(0, 0), c(25, 8)),
    rbind(c(-22, 10), c(0, 0), c(22, -10)),
    rbind(c(-23, 0.65), c(23, 0.65)),
    rbind(c(6, 2), c(9, 2), c(9, 6), c(6, 6), c(6, 2))
  )
  width = 0.09
  epsilon = 1e-12
  footprint = make_render_highquality_water_path_buffer_footprint(lines, width)
  triangles = make_render_highquality_water_path_valid_terrain_triangles(
    heightmap,
    bbox = sf::st_bbox(footprint),
    margin = width,
    terrain_scale = scale
  )
  reference = clip_render_highquality_water_path_footprint_to_terrain(
    footprint, triangles, epsilon
  )
  expect_gt(nrow(reference), 200L)

  by_triangle = function(fragments) {
    tapply(as.numeric(sf::st_area(fragments)), fragments$tri_id, sum)
  }
  for (tile_size in c(5L, 16L, 128L)) {
    tiled = clip_render_highquality_water_path_tiles(
      footprint, heightmap, scale, epsilon, tile_size
    )
    expect_equal(by_triangle(tiled), by_triangle(reference), tolerance = 1e-9)
    difference = sf::st_sym_difference(
      sf::st_union(sf::st_geometry(reference)),
      sf::st_union(sf::st_geometry(tiled))
    )
    expect_lt(sum(as.numeric(sf::st_area(difference))), 1e-8)

    mesh = triangulate_render_highquality_water_path_fragments(tiled, width)
    sampled = sample_render_highquality_water_path_surface(
      mesh$vertices_xz, heightmap, sf::st_drop_geometry(tiled),
      mesh$vertex_tri_id, scale
    )
    expected = sample_render_highquality_water_path_surface(
      mesh$vertices_xz, heightmap, triangles, mesh$vertex_tri_id, scale
    )
    expect_true(all(is.finite(sampled)))
    expect_equal(sampled, expected, tolerance = 1e-10)
  }
})

test_that("tile boundaries do not add internal stream walls", {
  skip_if_not_installed("sf")
  skip_if_not_installed("rayrender")

  heightmap = outer(seq_len(51L), seq_len(37L), function(x, z) {
    0.01 * x * z + sin(x + z) / 8
  })
  task = list(
    points = cbind(c(-23.8, 18.3), 0, c(-3, 3)),
    bbox_center = c(0, 0, 0),
    width = 0.125,
    heightmap = heightmap,
    zscale = 1,
    material = rayrender::dielectric()
  )
  top_surface = make_render_highquality_joined_water_path_mesh(
    list(task), bottom_cap = FALSE, return_mesh = TRUE
  )
  solid = make_render_highquality_joined_water_path_mesh(
    list(task), return_mesh = TRUE
  )
  vertex = t(solid$vb[1:3, , drop = FALSE])
  # Smooth top and hard side normals use separate vertices at the same points.
  vertex_key = apply(round(vertex, 8L), 1L, paste, collapse = ":")
  face = t(solid$it)
  edges = rbind(face[, c(1L, 2L)], face[, c(2L, 3L)], face[, c(3L, 1L)])
  key1 = vertex_key[edges[, 1L]]
  key2 = vertex_key[edges[, 2L]]
  multiplicity = table(paste(pmin(key1, key2), pmax(key1, key2)))
  expect_true(all(multiplicity == 2L))
  expect_gt(ncol(solid$it), ncol(top_surface$it))
})

test_that("tiled stream clipping handles empty and invalid terrain", {
  skip_if_not_installed("sf")

  footprint = make_render_highquality_water_path_buffer_footprint(
    list(rbind(c(-2, 0), c(2, 0))), 0.25
  )
  invalid = clip_render_highquality_water_path_tiles(
    footprint, matrix(NA_real_, 5L, 5L), c(1, 1), 1e-12
  )
  outside = clip_render_highquality_water_path_tiles(
    footprint + c(100, 100), matrix(0, 5L, 5L), c(1, 1), 1e-12
  )
  expect_s3_class(invalid, "sf")
  expect_equal(nrow(invalid), 0L)
  expect_s3_class(outside, "sf")
  expect_equal(nrow(outside), 0L)
})

test_that("fragment triangulation preserves holes and joins shared vertices", {
  skip_if_not_installed("sf")

  outer_ring = rbind(c(0, 0), c(4, 0), c(4, 4), c(0, 4), c(0, 0))
  hole = rbind(c(1, 1), c(1, 3), c(3, 3), c(3, 1), c(1, 1))
  adjacent = rbind(c(4, 0), c(5, 0), c(5, 4), c(4, 4), c(4, 0))
  fragments = sf::st_sf(
    tri_id = c(1L, 2L),
    geometry = sf::st_sfc(
      sf::st_polygon(list(outer_ring, hole)),
      sf::st_polygon(list(adjacent))
    )
  )
  mesh = triangulate_render_highquality_water_path_fragments(fragments)
  v = mesh$vertices_xz
  faces = mesh$indices
  u = v[faces[, 2L], ] - v[faces[, 1L], ]
  w = v[faces[, 3L], ] - v[faces[, 1L], ]
  expect_equal(sum(abs(u[, 1L] * w[, 2L] - u[, 2L] * w[, 1L])) / 2, 16)
  expect_equal(sum(v[, 1L] == 4 & v[, 2L] == 0), 1L)
  expect_equal(sum(v[, 1L] == 4 & v[, 2L] == 4), 1L)
})
