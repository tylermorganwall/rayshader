test_that("stream endpoint snapping includes the distance limit", {
  lines = list(
    rbind(c(2, 1), c(2, 4)),
    rbind(c(0, 0), c(5, 0)),
    rbind(c(20, 20), c(25, 20))
  )

  snapped = clamp_render_highquality_water_path_endpoints(lines, width = 1)
  expect_equal(snapped[[1]], rbind(c(2, 0), c(2, 4)))
  expect_equal(snapped[[3]], lines[[3]])

  not_snapped = clamp_render_highquality_water_path_endpoints(
    lines, width = 1, snap_distance = 0.999
  )
  expect_equal(not_snapped, lines)
})

test_that("stream endpoint snapping preserves ties and excludes its own path", {
  line = rbind(c(0, 0), c(0, 4))
  lower = rbind(c(-5, -1), c(5, -1))
  upper = rbind(c(-5, 1), c(5, 1))

  snapped = clamp_render_highquality_water_path_endpoints(
    list(line, lower, upper), width = 1
  )
  expect_equal(snapped[[1]][1, ], c(0, -1))

  reversed = clamp_render_highquality_water_path_endpoints(
    list(line, upper, lower), width = 1
  )
  expect_equal(reversed[[1]][1, ], c(0, 1))

  loop = rbind(c(0, 0), c(10, 0), c(10, 0.5), c(-5, 0.5))
  expect_equal(
    clamp_render_highquality_water_path_endpoints(list(loop), width = 1),
    list(loop)
  )
})

test_that("bounds never replace the exact stream endpoint distance", {
  line = rbind(c(0, 0), c(-4, 0))
  diagonal = rbind(c(0.8, 0.8), c(3, 3))
  degenerate = rbind(c(0, 0.2), c(0, 0.2))
  partial = rbind(c(NA_real_, 0), c(3, 0.5), c(5, 0.5))

  snapped = clamp_render_highquality_water_path_endpoints(
    list(line, diagonal, degenerate, partial), width = 1
  )
  expect_equal(snapped[[1]], line)
})
