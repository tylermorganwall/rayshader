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
  # A pre-masked image needs no second mask. Even a one-row overlap with
  # a tile is valid coverage, but cannot support a texture measurement.
  masked = terra::ifel(cloud, red, NA)
  expect_equal(
    cloud_billow_on_grid("measured", red, masked),
    cloud_billow_on_grid(estimate_cloud_texture(masked), red)
  )
  strip = terra::crop(red, terra::ext(red, cells = seq_len(ncol(red))))
  expect_identical(
    cloud_billow_on_grid("measured", strip, red, cloud),
    "clustered"
  )
  expect_equal(cloud_window_variogram(matrix(.8, 40, 40), 30), c(0, NA, NA))
  expect_true(all(is.na(cloud_window_variogram(matrix(NA_real_, 40, 40), 30))))
})

test_that("render_clouds measures billows directly from matching red and Sen2Cor rasters", {
  skip_if_not_installed("ambient")
  local_rgl_use_null()
  on.exit(rgl::close3d(), add = TRUE)
  local_mocked_bindings(goes_cloud_observation = function(...) stop("offline"))
  # The red image has four 1.5 km windows. Only the two western windows
  # contain cloud. Sampling on the coarser terrain would lose this pattern.
  red = terra::rast(
    nrows = 100,
    ncols = 100,
    xmin = 300000,
    xmax = 303000,
    ymin = 4100000,
    ymax = 4103000,
    crs = "EPSG:32615",
    vals = withr::with_seed(48, runif(10000, .3, .8))
  )
  terrain = terra::rast(terra::aggregate(red, 5), vals = 100)
  scl = terra::ifel(terra::init(terrain, "x") < 301500, 9, 11)
  red_file = tempfile(fileext = ".tif")
  terra::writeRaster(red, red_file, datatype = "FLT8S")
  plot_3d(
    height_shade(terrain),
    heightmap = terrain,
    solid = FALSE,
    shadow = FALSE
  )
  render = function(
    texture = "auto",
    cover = scl,
    window = 1500,
    band = red_file
  ) {
    render_clouds(
      "2024-06-01T17:03:00Z",
      hrrr = NULL,
      layers = 12,
      cloud_source = cover,
      cloud_source_type = "sen2cor",
      cloud_reflectance = band,
      billow_texture = texture,
      billow_window = window,
      clear_clouds = TRUE,
      verbose = FALSE
    )
  }
  expect_error(render("measured", window = NA_real_), "billow_window")
  expect_error(render(window = 0), "billow_window")
  expect_error(render("measured", window = 300), "12 pixels")
  expect_error(
    render_clouds("2024-06-01T17:03Z", billow_texture = "measured"),
    "cloud_reflectance"
  )

  measured = render("measured")
  expect_identical(measured$billow_texture, "measured")
  expect_equal(measured$billow_window, 1500)
  expect_equal(measured$softened_cells, 0)
  red_row = startsWith(measured$sources$product, "fine red")
  expect_identical(measured$sources$status[red_row], "used")
  expect_match(measured$sources$detail[red_row], "1500 m")
  density = get_scene_context_value("goes_cloud_volumes")[[1]]$density
  # Call the public entry point without a texture preset. The mask and red
  # file alone should select the same texture and cloud volume.
  paired = render_clouds(
    "2024-06-01T17:03:00Z",
    hrrr = NULL,
    layers = 12,
    cloud_source = scl,
    cloud_source_type = "sen2cor",
    cloud_reflectance = red_file,
    billow_window = 1500,
    clear_clouds = TRUE,
    verbose = FALSE
  )
  expect_identical(paired$billow_texture, "measured")
  expect_equal(paired$sources, measured$sources)
  expect_equal(
    get_scene_context_value("goes_cloud_volumes")[[1]]$density,
    density
  )

  # A fractional mask also enables the default with the standard 3 km window.
  fractional = render_clouds(
    "2024-06-01T17:03:00Z",
    hrrr = NULL,
    cloud_source = scl == 9,
    cloud_reflectance = red,
    clear_clouds = TRUE,
    verbose = FALSE
  )
  expect_identical(fractional$billow_texture, "measured")
  expect_equal(fractional$billow_window, 3000)
  map = estimate_cloud_texture(red, window_size = 1500, cloud_mask = scl == 9)
  render(map)
  expect_equal(
    get_scene_context_value("goes_cloud_volumes")[[1]]$density,
    density
  )
  uniform = render("uniform")
  expect_identical(uniform$billow_texture, "uniform")
  expect_null(uniform$billow_window)
  expect_false(identical(
    get_scene_context_value("goes_cloud_volumes")[[1]]$density,
    density
  ))
  expect_identical(render("clustered")$billow_texture, "clustered")
  expect_identical(render(band = NULL)$billow_texture, "uniform")
  # A coarse or geographic band can still correct pinholes. It must not
  # invalidate the whole scene just because auto measurement is unsuitable.
  coarse = render(window = 300)
  expect_identical(coarse$billow_texture, "uniform")
  expect_match(coarse$sources$detail[red_row], "12 pixels")
  expect_identical(coarse$sources$status[red_row], "unused")
  geographic = terra::project(red, "EPSG:4326")
  expect_match(render(band = geographic)$sources$detail[red_row], "projected")
  expect_error(render("measured", band = geographic), "projected")
  expect_error(render(band = red * 10000), "reflectance units")

  clear = render(cover = terra::setValues(scl, 11))
  expect_identical(clear$billow_texture, "clustered")
  expect_match(clear$sources$detail[red_row], "insufficient cloudy pixels")
  expect_identical(clear$sources$status[red_row], "unused")
  expect_length(get_scene_context_value("goes_cloud_volumes"), 0L)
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
