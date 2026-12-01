test_that("masked soil walls keep distinct texture coordinates", {
  skip_if_not_installed("ambient")
  local_rgl_use_null()

  elmat = matrix(as.numeric(10:34), 5, 5)
  elmat[1:2, 1:3] = NA_real_
  plot_3d_test(
    height_shade(elmat),
    elmat,
    zscale = 1,
    solid = TRUE,
    solid_depth = 0,
    soil = TRUE,
    shadow = FALSE,
    triangulate = FALSE,
    plot_new = TRUE
  )
  withr::defer(rgl::close3d())

  ids = rgl::ids3d(tags = TRUE)
  wall = ids$id[ids$tag == "base_soil1"]
  expect_length(wall, 1L)
  vertices = rgl::rgl.attrib(wall, "vertices")[1:6, , drop = FALSE]
  uv = rgl::rgl.attrib(wall, "texcoords")[1:6, , drop = FALSE]
  expect_gt(diff(range(vertices[, 2])), 0)
  expect_gt(nrow(unique(uv)), 1L)
})
