test_that("point overlays respect symbol size and support filled symbols", {
  skip_if_not_installed("sf")
  if (!requireNamespace("ragg", quietly = TRUE) && !capabilities("cairo")) {
    skip("No headless PNG device")
  }
  point = sf::st_sfc(sf::st_point(c(0.5, 0.5)))
  draw = function(pch, size, ...) {
    generate_point_overlay(
      point,
      extent = c(xmin = 0, xmax = 1, ymin = 0, ymax = 1),
      heightmap = matrix(0, 160, 160),
      pch = pch,
      size = size,
      color = "blue",
      ...
    )
  }
  for (symbol in c(16L, 21L)) {
    small = draw(symbol, 2, fill = "red")
    large = draw(symbol, 4, fill = "red")
    expect_gt(sum(large[,, 4] > 0.5), sum(small[,, 4] > 0.5))
    expect_equal(as.numeric(large[80, 80, ]), if (symbol == 21L) {
      c(1, 0, 0, 1)
    } else {
      c(0, 0, 1, 1)
    })
  }
  expect_equal(as.numeric(draw(21, 4)[80, 80, 4]), 0)
})
