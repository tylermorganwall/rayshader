test_that("cloud texture recovers the scale of correlated brightness", {
  # Each axis has exponential covariance rho^lag. Its 1/e distance is
  # -pixel/log(rho), and its short-lag structure function has H near 0.5.
  n = 192L
  pixel = 30
  rho = .85
  z = withr::with_seed(22, matrix(rnorm(n * n), n))
  for (j in 2:n) {
    z[, j] = rho * z[, j - 1] + sqrt(1 - rho^2) * z[, j]
  }
  for (i in 2:n) {
    z[i, ] = rho * z[i - 1, ] + sqrt(1 - rho^2) * z[i, ]
  }
  red = terra::rast(
    nrows = n,
    ncols = n,
    xmin = 300000,
    xmax = 300000 + n * pixel,
    ymin = 4100000,
    ymax = 4100000 + n * pixel,
    crs = "EPSG:32615",
    vals = as.vector(t(.5 + .04 * z))
  )
  texture = estimate_cloud_texture(red, 96 * pixel)
  v = terra::values(texture)
  expect_identical(names(texture), c("contrast", "range_m", "hurst"))
  expect_true(all(is.finite(v)))
  expect_equal(median(v[, 1]), .08, tolerance = .2)
  expect_equal(median(v[, 2]), -pixel / log(rho), tolerance = .35)
  expect_equal(median(v[, 3]), .5, tolerance = .35)
  expect_equal(
    terra::values(estimate_cloud_texture(10000 * red, 96 * pixel)),
    v,
    tolerance = 1e-6
  )
  expect_error(estimate_cloud_texture(red, pixel * 2), "12 pixels")
  # A cloud-free half can have arbitrary reflectance without affecting estimates.
  x = terra::init(red, "x")
  cloud = x < mean(terra::ext(red)[1:2])
  a = estimate_cloud_texture(
    terra::ifel(cloud, red, 9),
    96 * pixel,
    cloud_mask = cloud
  )
  b = estimate_cloud_texture(
    terra::ifel(cloud, red, .01),
    96 * pixel,
    cloud_mask = cloud
  )
  expect_equal(terra::values(a), terra::values(b))
  expect_true(all(is.na(terra::values(a)[c(2, 4), ])))
  expect_equal(cloud_window_variogram(matrix(.8, 40, 40), 30), c(0, NA, NA))
  expect_true(all(is.na(cloud_window_variogram(matrix(NA_real_, 40, 40), 30))))
})

test_that("billow distributions preserve optical depth and use local texture statistics", {
  skip_if_not_installed("ambient")
  nx = 96L
  nz = 64L
  xy = as.matrix(expand.grid(x = seq_len(nx) * 60, y = seq_len(nz) * 60))
  grid = list(
    metres = xy,
    spacing_m = 60,
    nx = nx,
    nz = nz,
    ground = rep(0, nrow(xy)),
    width = c(nx, nz)
  )
  footprint = rep(c(1, 0, .25, NA_real_), length.out = nrow(xy))
  wet = is.finite(footprint) & footprint > 0
  tau = rep(5, nrow(xy))
  # The west is a measured flat deck. In the east use measured roughness.
  local = cbind(ifelse(xy[, 1] < 2500, 0, .5), 300, .6, 1, 1, 1)
  height = cloud_billow_multiplier(xy, 60, 1, local)
  expect_true(all(height[xy[, 1] < 2500] == 1))
  expect_gt(sd(height[xy[, 1] >= 2500]), .15)
  volumes = lapply(list("uniform", "clustered", local), function(texture) {
    v = goes_cloud_volume(footprint, grid, 500, 1300, 60, 12, 1, tau, texture)
    integrated = as.vector(apply(v$density, c(1, 3), sum)) * v$size[2] / 12
    expect_equal(integrated, ifelse(wet, 5 * footprint, 0), tolerance = 1e-8)
    v
  })
  expect_false(identical(volumes[[1]]$density, volumes[[2]]$density))
  a = cloud_billow_multiplier(xy, 60, 1, "clustered")
  expect_identical(a, cloud_billow_multiplier(xy, 60, 1, "clustered"))
  expect_false(identical(a, cloud_billow_multiplier(xy, 60, 2, "clustered")))
  expect_true(all(a > 0 & is.finite(a)))
})

test_that("unresolved texture statistics use the seeded regional fallback", {
  skip_if_not_installed("ambient")
  r = terra::rast(
    nrow = 5,
    ncol = 6,
    xmin = 400000,
    xmax = 400600,
    ymin = 4000000,
    ymax = 4000500,
    crs = "EPSG:32615"
  )
  texture = c(
    terra::setValues(r, 0),
    terra::setValues(r, NA_real_),
    terra::setValues(r, NA_real_)
  )
  names(texture) = c("contrast", "range_m", "hurst")
  target = terra::extend(r, 4)
  aligned = cloud_billow_on_grid(texture, target)
  xy = terra::xyFromCell(target, seq_len(terra::ncell(target)))
  h = cloud_billow_multiplier(xy, 100, 5, aligned)
  expect_true(all(is.finite(h)))
  expect_true(all(h[aligned[, 4] == 1] == 1))
  prior = cloud_billow_multiplier(xy, 100, 5, "clustered")
  expect_equal(h[aligned[, 4] == 0], prior[aligned[, 4] == 0])
  expect_error(
    cloud_billow_on_grid(texture, terra::shift(target, dx = 10000)),
    "no measured contrast"
  )
  texture = terra::setValues(
    texture,
    cbind(rep(0, terra::ncell(texture)), NA_real_, 2)
  )
  names(texture) = c("contrast", "range_m", "hurst")
  expect_error(cloud_billow_on_grid(texture, target), "hurst")
})
