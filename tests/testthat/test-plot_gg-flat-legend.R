test_that("flat_legend comes immediately before dots in plot_gg", {
  expect_identical(tail(names(formals(plot_gg)), 2L), c("flat_legend", "..."))
})

test_that("flat_legend removes guide relief without changing the panel", {
  skip_if_not_installed("ggplot2")
  local_rgl_use_null()
  withr::defer(if (rgl::cur3d() != 0) rgl::close3d())

  d = data.frame(x = c(1, 2, 1, 2), y = c(1, 1, 2, 2), value = c(1, 4, 3, 2))
  p = ggplot2::ggplot(d, ggplot2::aes(x, y, fill = value)) +
    ggplot2::geom_tile() +
    ggplot2::scale_fill_viridis_c() +
    ggplot2::theme(legend.position = "right")

  with_relief = plot_gg_test(
    p, width = 3, height = 2, solid = FALSE, shadow = FALSE,
    raytrace = FALSE, save_height_matrix = TRUE
  )
  rgl::close3d()
  flat = plot_gg_test(
    p, width = 3, height = 2, solid = FALSE, shadow = FALSE,
    raytrace = FALSE, save_height_matrix = TRUE, flat_legend = TRUE
  )
  panel = attr(with_relief, "ggplot_panel_info", exact = TRUE)
  expect_equal(attr(flat, "ggplot_panel_info", exact = TRUE), panel)

  y = seq.int(ceiling(panel$panel_ymin) + 2L, floor(panel$panel_ymax) - 2L)
  data_x = seq.int(ceiling(panel$panel_xmin) + 2L, floor(panel$panel_xmax) - 2L)
  guide_x = seq.int(ceiling(panel$panel_xmax) + 4L, nrow(flat))
  expect_equal(flat[data_x, y], with_relief[data_x, y])
  expect_gt(max(with_relief[guide_x, y]), with_relief[1L, 1L] + 0.1)
  expect_equal(max(abs(flat[guide_x, y] - as.numeric(flat[1L, 1L]))), 0)
})
