test_that("interpolated water follows a plane without interior steps", {
  local_rgl_use_null()
  rgl::open3d(useNULL = TRUE)
  on.exit(rgl::close3d())
  terrain = matrix(-3, 5, 7)
  levels = outer(-2:2, -3:3, function(x, z) 2 + 0.1 * x + 0.3 * z)
  mesh = make_water(terrain, levels, water_render_method = "interpolated")
  expect_length(mesh$vertices, 1L)
  v = mesh$vertices[[1]]
  top = v[, 2] > -3
  expect_equal(v[top, 2], 2 + 0.1 * v[top, 1] + 0.3 * v[top, 3])
  expect_true(all(abs(v[!top, 1]) == 2 | abs(v[!top, 3]) == 3))
  expect_equal(nrow(mesh$lines), 2 * (2 * 4 + 2 * 6))
  expect_equal(nrow(v) / 3, 2 * 4 * 6 + 2 * (2 * 4 + 2 * 6))
})

test_that("masked shorelines preserve isolated samples and distinct diagonal lakes", {
  h = matrix(0, 5, 5)
  w = matrix(NA_real_, 5, 5)
  w[2, 2] = 1
  w[3, 3] = 3
  expect_length(make_water_mesh_cpp(h, w)$vertices, 0L)
  mesh = make_water_mesh_cpp(h, w, interpolate_mask = TRUE)
  expect_length(mesh$vertices, 2L)
  expect_equal(sort(unique(mesh$lines[, 2])), c(1, 3))
  for (part in mesh$vertices) {
    expect_equal(nrow(part), 3 * (4 + 8))
    expect_true(all(is.finite(part)))
    expect_length(unique(part[, 2]), 2L)
    expect_equal(diff(range(part[, 1])), 1)
    expect_equal(diff(range(part[, 3])), 1)
  }
})

test_that("interpolated shores stop at rising ground and leave holes open", {
  h = matrix(4, 5, 5)
  w = matrix(NA_real_, 5, 5)
  h[3, 3] = 0
  w[3, 3] = 1
  mesh = make_water_mesh_cpp(h, w, interpolate_mask = TRUE)
  expect_equal(nrow(mesh$vertices[[1]]), 12)
  expect_equal(range(mesh$lines[, 1]), c(-.25, .25))
  h[] = 0
  w[] = 1
  w[3, 3] = NA_real_
  mesh = make_water_mesh_cpp(h, w, interpolate_mask = TRUE)
  expect_false(any(rowSums(abs(mesh$vertices[[1]][, c(1, 3)])) < .5))
  h[3, 3] = NA_real_
  mesh = make_water_mesh_cpp(h, w, interpolate_mask = TRUE)
  expect_true(all(is.finite(mesh$vertices[[1]])))
  expect_false(any(rowSums(abs(mesh$vertices[[1]][, c(1, 3)])) < 1))
})
