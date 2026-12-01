test_that("a DEM with no complete square leaves an empty scene", {
  local_rgl_use_null()
  withr::defer(if (rgl::cur3d() != 0) rgl::close3d())
  withr::defer(reset_scene_context())
  point = matrix(NA_real_, 3, 3)
  point[2, 2] = 1
  line = matrix(NA_real_, 3, 4)
  line[2, 2:3] = 1
  diagonal = diag(1, 5)
  diagonal[diagonal == 0] = NA_real_

  for (h in list(
    point,
    line,
    t(line),
    diagonal,
    matrix(NA_real_, 4, 4),
    matrix(1, 1, 1),
    matrix(1, 1, 5),
    matrix(1, 5, 1)
  )) {
    for (solid in c(TRUE, FALSE)) {
      expect_no_warning(plot_3d_test(
        array(0.5, c(dim(h), 3)),
        h,
        water_input = 2,
        solid = solid
      ))
      expect_length(rgl::ids3d()$id, 0)
      expect_equal(get_scene_heightmap(), h)
      render_water(water_input = 2)
      expect_length(rgl::ids3d()$id, 0)
    }
  }
  for (method in c("raster", "optimized", "legacy")) {
    render_water(
      water_input = 2,
      heightmap = t(line),
      water_render_method = method
    )
    expect_length(rgl::ids3d()$id, 0)
  }
})

test_that("a single valid square renders independently of isolated elevations", {
  local_rgl_use_null()
  withr::defer(if (rgl::cur3d() != 0) rgl::close3d())
  withr::defer(reset_scene_context())
  h = matrix(NA_real_, 7, 8)
  h[2:3, 2:3] = 1
  h[5, 2] = -100
  h[5, 5:7] = 100
  plot_3d_test(array(0.5, c(dim(h), 3)), h, water_input = 2)
  objects = rgl::ids3d(tags = TRUE)
  surface = objects$id[startsWith(objects$tag, "surface_tris-")]
  indices = as.integer(rgl::rgl.attrib(surface, "indices"))
  v = rgl::rgl.attrib(surface, "vertices")[indices, , drop = FALSE]
  expect_equal(length(indices), 6)
  # Both triangles must have upward winding and cover half the square.
  for (start in c(1, 4)) {
    ab = v[start + 1, ] - v[start, ]
    ac = v[start + 2, ] - v[start, ]
    expect_equal(unname(ab[3] * ac[1] - ab[1] * ac[3]), 1)
  }
  for (tag in c("base", "lines", "water")) {
    vertices = rgl::rgl.attrib(objects$id[objects$tag == tag], "vertices")
    expect_gt(nrow(vertices), 0)
    expect_true(all(
      vertices[, 1] >= min(v[, 1]) & vertices[, 1] <= max(v[, 1])
    ))
    expect_true(all(
      vertices[, 3] >= min(v[, 3]) & vertices[, 3] <= max(v[, 3])
    ))
  }
  expect_equal(get_scene_heightmap(), h)
})

test_that("base walls and outlines follow only edges of complete squares", {
  local_rgl_use_null()
  withr::defer(if (rgl::cur3d() != 0) rgl::close3d())
  withr::defer(reset_scene_context())
  h = matrix(NA_real_, 6, 6)
  h[2:3, 2:3] = 1
  h[3:4, 4:5] = 1
  # Both ends of the edge between the two squares are finite. Neither
  # adjacent cell is complete, so that edge cannot carry a wall or outline.
  plot_3d_test(array(0.5, c(dim(h), 3)), h, shadow = FALSE)
  objects = rgl::ids3d(tags = TRUE)
  walls = rgl::rgl.attrib(objects$id[objects$tag == "base"], "vertices")
  expect_equal(nrow(walls), 8 * 2 * 3)
  lines = rgl::rgl.attrib(objects$id[objects$tag == "lines"], "vertices")
  delta = lines[seq(2, nrow(lines), 2), ] - lines[seq(1, nrow(lines), 2), ]
  expect_equal(sum(sqrt(rowSums(delta^2))), 8)
})
