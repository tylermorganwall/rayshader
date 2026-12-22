test_that("enclosed pinholes keep short rims and require fine red evidence to soften", {
  grid = terra::rast(nrows = 21, ncols = 32)
  mask = matrix(1, 21, 32)
  mask[, 1:2] = 0
  mask[11, 11] = mask[11, 21] = mask[11, 28] = 0
  mask[12, 28] = NA
  v = function(m) as.vector(t(m))
  red = .1 + .7 * mask
  red[11, 11] = red[11, 28] = .8
  plain = cloud_footprint_edges(v(mask), grid, c(75, 75), 375)
  edge = cloud_footprint_edges(v(mask), grid, c(75, 75), 375, v(red))
  at = function(row, col) terra::cellFromRowCol(grid, row, col)
  expect_equal(edge$softened, 1)
  expect_equal(edge$footprint[at(11, 11)], .95)
  expect_equal(edge$footprint[at(11, 21)], 0)
  expect_equal(edge$footprint[at(11, 28)], 0)
  expect_true(is.na(edge$footprint[at(12, 28)]))
  expect_gt(plain$gain[at(11, 10)], plain$gain[at(11, 3)])
  expect_gt(edge$gain[at(11, 10)], plain$gain[at(11, 10)])
  expect_equal(plain$gain[at(11, 3)], edge$gain[at(11, 3)])
  expect_equal(
    cloud_footprint_edges(rep(1, 672), grid, 75, 375)$gain,
    rep(1, 672)
  )
})

test_that("thin cirrus tapers inside class 10 and uses only informative red contrast", {
  template = terra::rast(nrows = 21, ncols = 21)
  grid = list(template = template, spacing_xy = c(75, 75))
  cover = rep(0, 441)
  cover[terra::cellFromRowCol(
    template,
    rep(3:19, each = 17),
    rep(3:19, 17)
  )] = 1
  centre = terra::cellFromRowCol(template, 11, 11)
  rim = terra::cellFromRowCol(template, 11, 3)
  flat = cloud_cirrus_profile(cover, grid, rep(.1, 441))
  expect_false(flat$guided)
  expect_equal(flat$weight[centre], 1)
  expect_gt(flat$weight[rim], 0)
  expect_lt(flat$weight[rim], 1)
  red = rep(seq(.05, .25, length.out = 21), each = 21)
  red[cover == 0] = 1
  guided = cloud_cirrus_profile(cover, grid, red)
  expect_true(guided$guided)
  expect_lt(guided$weight[centre - 42], guided$weight[centre + 42])
  expect_true(all(guided$weight <= cover))
  expect_equal(cloud_cirrus_profile(cover, grid, NULL), flat)
})

test_that("thin cirrus fills only the missing high cloud budget", {
  grid = list(
    nx = 2L,
    nz = 2L,
    ground = rep(-100, 4),
    source_ground = rep(0, 4),
    width = c(2, 2)
  )
  low = c(2, 2, 0, 0)
  high = c(0, .2, .6, 0)
  model = list(
    tau = low + high,
    mean_asl = rep(1000, 4),
    slabs = list(low, high),
    bounds = rbind(c(800, 1000), c(8000, 8200))
  )
  volume = reconstruct_cloud_volume(
    grid,
    rep(0, 4),
    list(gain = rep(0, 4), distance_m = rep(0, 4)),
    list(tau = rep(6, 4), measured = rep(FALSE, 4), smooth = rep(NA_real_, 4)),
    1:4,
    rep(NA_real_, 4),
    rep(NA_real_, 4),
    model,
    500,
    1500,
    100,
    17L,
    1L,
    "uniform",
    1,
    cirrus_tau = c(.35, .35, .35, 0)
  )
  expect_equal(volume$altitude, c(700, 9900))
  tau = apply(volume$density, c(1, 3), sum) * volume$size[2] / 17
  expect_equal(as.numeric(tau), c(2.35, 2.35, .6, 0))
})

test_that("the model floor and native budgets survive relief, terrain shifts and vertical binning", {
  skip_if_not_installed("ambient")
  grid = list(
    nx = 3L,
    nz = 2L,
    ground = rep(100, 6),
    source_ground = rep(200, 6),
    metres = cbind(c(0, 80, 160, 0, 80, 160), c(80, 80, 80, 0, 0, 0)),
    width = c(3, 2),
    spacing_m = 80
  )
  footprint = c(1, 1, 1, 1, NA, 0)
  edge = list(gain = c(.8, 1, 1, .7, 0, 0), distance_m = rep(600, 6))
  tau = c(1, 3, 13, 11, 5, 0)
  model = list(
    tau = tau,
    mean_asl = rep(1200, 6),
    slabs = list(tau * .6, tau * .4),
    bounds = rbind(c(1000, 1200), c(3800, 4000))
  )
  optical = list(tau = rep(10, 6), measured = rep(TRUE, 6), smooth = rep(10, 6))
  make = function(amp) {
    reconstruct_cloud_volume(
      grid,
      footprint,
      edge,
      optical,
      c(1, 1, 2, 2, 3, 3),
      c(.2, .9, .3, .5, NA, NA),
      rep(1500, 6),
      model,
      700,
      1700,
      80,
      48L,
      42L,
      "uniform",
      amp
    )
  }
  smooth = make(0)
  textured = make(1)
  column = function(v) {
    as.numeric(apply(v$density, c(1, 3), sum)) * v$size[2] / 48
  }
  expect_equal(sum(column(smooth)[1:2]), 20)
  expect_equal(column(smooth)[3:6], c(13, 11, 5, 0))
  expect_equal(column(smooth), column(textured))
  expect_false(isTRUE(all.equal(smooth$density, textured$density)))
  limits = seq(smooth$altitude[1], smooth$altitude[2], length.out = 49)
  empty = head(limits, -1) > 1500 & tail(limits, -1) < 3500
  expect_true(any(empty))
  expect_true(all(smooth$density[2, empty, 2] == 0))
  expect_equal(smooth$altitude[2], 3900)
})

test_that("partial height support tapers the top while preserving column depth", {
  skip_if_not_installed("ambient")
  weights = c(1, .75, .5, .25, 0)
  n = length(weights)
  grid = list(
    nx = n,
    nz = 1L,
    width = c(n, 1),
    metres = cbind(seq_len(n) * 300, 0),
    spacing_m = 300,
    ground = numeric(n),
    source_ground = numeric(n),
    height_weight = weights
  )
  volume = reconstruct_cloud_volume(
    grid,
    rep(1, n),
    list(gain = rep(1, n), distance_m = rep(500, n)),
    list(tau = rep(6, n), measured = rep(FALSE, n), smooth = rep(NA_real_, n)),
    seq_len(n),
    rep(NA_real_, n),
    c(rep(11000, n - 1), NA),
    NULL,
    1000,
    2000,
    1,
    100L,
    42L,
    "uniform",
    0
  )
  tops = apply(volume$density[,, 1], 1, function(d) {
    1000 + 100 * max(which(d > 0))
  })
  expect_equal(unname(tops), c(11000, 8800, 6500, 4300, 2000))
  expect_equal(rowSums(volume$density[,, 1]) * 100, rep(6, n))
})

test_that("native optical depth interpolates within connected cloud support", {
  native = terra::rast(
    nrows = 1,
    ncols = 2,
    xmin = 0,
    xmax = 2,
    ymin = 0,
    ymax = 1
  )
  grid = terra::rast(
    nrows = 1,
    ncols = 8,
    xmin = 0,
    xmax = 2,
    ymin = 0,
    ymax = 1
  )
  xy = terra::xyFromCell(grid, 1:8)
  obs = list(geometry = native, xy = xy, cells = terra::cellFromXY(native, xy))
  opacity = list(tau = c(rep(8, 4), rep(24, 4)), measured = rep(TRUE, 8))
  smooth = cloud_native_depth(rep(1, 8), grid, obs, opacity)
  expect_true(all(diff(smooth) >= 0))
  expect_gt(smooth[4], 8)
  expect_lt(smooth[5], 24)
  separated = cloud_native_depth(c(1, 1, 1, 0, 0, 1, 1, 1), grid, obs, opacity)
  expect_equal(separated, c(8, 8, 8, NA, NA, 24, 24, 24))
})

test_that("red supplies missing depth only in a cloud with independent matching retrievals", {
  grid = terra::rast(
    nrows = 1,
    ncols = 20,
    xmin = 0,
    xmax = 20,
    ymin = 0,
    ymax = 1,
    crs = "EPSG:3857"
  )
  footprint = c(rep(1, 16), 0, 1, 1, 1)
  core = c(seq(.1, .9, length.out = 12), .5, 1, NA, .1, .4, .5, .6, .7)
  observed = seq_along(core) <= 12
  native = seq_along(core)
  opacity = list(tau = ifelse(observed, 3 + 20 * core, 6), measured = observed)
  result = cloud_depth_from_red(footprint, grid, native, opacity, core)
  expect_equal(result[c(13, 14, 16)], c(13, 21, 5))
  expect_true(all(is.na(result[c(1:12, 15, 17:20)])))
  expect_true(all(is.na(cloud_depth_from_red(
    footprint,
    grid,
    ceiling(native / 2),
    opacity,
    core
  ))))
  opacity$tau[observed] = rev(opacity$tau[observed])
  expect_true(all(is.na(cloud_depth_from_red(
    footprint,
    grid,
    native,
    opacity,
    core
  ))))
})

test_that("pressure-level model clouds use ASL, mixing ratio and terrain clipping", {
  r = terra::rast(
    nrows = 3,
    ncols = 3,
    xmin = -91,
    xmax = -90,
    ymin = 38,
    ymax = 39,
    crs = "EPSG:4326"
  )
  values = c(1000, 1200, 1400, .001, .001, .001, 0, 0, 0)
  model = do.call(c, lapply(values, function(v) terra::setValues(r, v)))
  names(model) = unlist(lapply(
    c("height", "liquid", "ice"),
    paste,
    c(900, 850, 800),
    sep = "_"
  ))
  ll = terra::xyFromCell(r, c(2, 5, 8))
  g = list(ll = ll, ground = c(0, 1100, 1500), source_ground = c(0, 1100, 1500))
  p = cloud_model_profile(model, g)
  expect_equal(p$tau, 32 * .001 * c(400, 300, 0), tolerance = 1e-6)
  expect_equal(p$mean_asl[1:2], c(1200, 1250), tolerance = 1e-6)
  expect_error(cloud_model_profile(model[[1]], g), "HRRR bands")
  expect_null(cloud_hrrr_analysis(
    as.POSIXct("2024-06-01", tz = "UTC"),
    list(ll = matrix(c(0, -20), 1, 2), ground = 0),
    tempdir()
  ))
})
