test_that("scalar polygon water draws its interior terrain shoreline", {
  skip_if_not_installed("sf")
  skip_if_not_installed("terra")
  local_rgl_use_null()
  withr::defer(if (rgl::cur3d() != 0) rgl::close3d())
  withr::defer(reset_scene_context())
  h = outer(-12:12, -12:12, function(x, z) sqrt(x^2 + z^2) - 6.5)
  plot_3d_test(
    height_shade(h),
    h,
    water = TRUE,
    water_input = 0,
    water_alpha = 1,
    water_line_color = "white",
    water_render_method = "polygon",
    background = "black",
    solid = FALSE,
    shadow = FALSE,
    close_previous = TRUE,
    theta = 0,
    phi = 70,
    fov = 0,
    window_size = 160
  )
  tagged_vertices = function(tag) {
    rgl::rgl.attrib(get_ids_with_labels(typeval = tag)$id, "vertices")
  }
  water = tagged_vertices("water")
  lines = tagged_vertices("waterlines")
  expect_true(nrow(lines) > 0)
  indoor = abs(lines[, 1L]) < 10 & abs(lines[, 3L]) < 10
  expect_gt(sum(indoor), 48L)
  shoreline_radius = sqrt(rowSums(lines[indoor, c(1L, 3L)]^2))
  expect_true(all(shoreline_radius > 6 & shoreline_radius < 7))
  white = tempfile(fileext = ".png")
  without = tempfile(fileext = ".png")
  withr::defer(unlink(c(white, without)))
  render_snapshot(white, software_render = TRUE, rayvertex_lighting = FALSE)
  rgl::pop3d(tag = "waterlines")
  render_snapshot(without, software_render = TRUE, rayvertex_lighting = FALSE)
  a = png::readPNG(white)
  b = png::readPNG(without)
  expect_identical(dim(a), dim(b))
  # Crop out the scene perimeter. Only the interior shoreline can affect it.
  focus = seq(41L, 120L)
  inside = abs(a[focus, focus, ] - b[focus, focus, ])
  expect_gt(sum(apply(inside, c(1L, 2L), max) > 0.2), 25L)

  render_water(
    water_input = 0,
    water_alpha = 1,
    water_line_color = "white",
    water_render_method = "polygon",
    clear_previous = TRUE
  )
  expect_identical(tagged_vertices("waterlines"), lines)
  expect_identical(tagged_vertices("water"), water)
})

test_that("shoreline edges interpolate the rendered triangle and omit tangencies", {
  terrain = list(
    a = rbind(c(-1, -1, 0), c(0, 0, 0)),
    b = rbind(c(1, 1, 0), c(1, -1, 0)),
    c = rbind(c(1, 1, 4), c(1, -1, 1))
  )
  line = polygon_water_terrain_shoreline(terrain, 0)
  expect_equal(nrow(line), 2L)
  expect_equal(unname(line[, 1L:2L]), matrix(0, nrow = 2L, ncol = 2L))
  expect_equal(sort(unname(line[, 3L])), c(0, 2))
})
