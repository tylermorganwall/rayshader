test_that("ceiling supports the lowest deck only when the estimates are close", {
  base = c(38, 100, 100, 100, 500, NA, 200, NA, 0, 38, 38)
  ceiling = c(286, 400, 550, 900, 250, 300, NA, NA, 180, 286, NA)
  vis = c(rep(14400, 9), 1000, 200)
  expect_equal(
    cloud_floor_estimate(base, ceiling, vis),
    c(286, 400, 325, 100, 500, 300, 200, NA, 0, 0, 0)
  )
})

test_that("model heights use local terrain, native support and visibility", {
  r = terra::rast(
    ncols = 4,
    nrows = 2,
    xmin = -91,
    xmax = -90,
    ymin = 38,
    ymax = 39,
    crs = "EPSG:4326"
  )
  ground = c(40, 250, 500, 80, 40, 50, 40, 50)
  values = cbind(
    surface_height = ground,
    cloud_base = ground + c(30, 30, 30, 30, NA, -50, 1e9, 0),
    cloud_ceiling = ground + c(250, 250, 250, 250, NA, NA, NA, 150),
    visibility = c(14000, 14000, 200, 14000, rep(NA, 4))
  )
  bands = terra::rast(r, nlyrs = 4)
  terra::values(bands) = values
  names(bands) = colnames(values)
  xy = terra::xyFromCell(r, 1:8)
  xy[3, 1] = xy[3, 1] - .1
  xy[5, 1] = xy[5, 1] + .1
  grid = list(ll = xy, ground = c(0, -50, 80, NA, 0, 0, 0, 0))
  expect_equal(cloud_floor_grid(bands, grid), c(250, 250, 0, NA, NA, NA, NA, 0))
  expect_equal(
    cloud_floor_grid(bands[[1:2]], grid),
    c(30, 30, 30, NA, NA, NA, NA, 0)
  )
  expect_null(cloud_floor_grid(bands[[2:4]], grid))
  expect_null(cloud_floor_grid(bands[[1]], grid))
})

test_that("the first deck clears the surface without moving ice or removing fog", {
  grid = list(
    nx = 3L,
    nz = 2L,
    ground = rep(-100, 6),
    source_ground = rep(100, 6),
    width = c(3, 2),
    floor_agl = c(286, 38, 0, NA, 950, 300)
  )
  low = rep(2, 6)
  high = rep(.35, 6)
  model = list(
    slabs = list(low * .3, low * .7, high),
    bounds = rbind(c(0, 400), c(400, 800), c(9400, 9600)),
    tau = low + high,
    mean_asl = rep(1800, 6)
  )
  build = function(g, layers) {
    reconstruct_cloud_volume(
      g,
      rep(0, 6),
      list(gain = rep(1, 6), distance_m = rep(1000, 6)),
      list(
        tau = rep(0, 6),
        measured = rep(FALSE, 6),
        smooth = rep(NA_real_, 6)
      ),
      seq_len(6),
      rep(NA_real_, 6),
      c(rep(1500, 5), 350),
      model,
      1000,
      2000,
      50,
      layers,
      42,
      "uniform",
      0
    )
  }
  original = grid
  original$floor_agl = NULL
  for (count in c(1L, 48L, 190L)) {
    v = build(grid, count)
    reference = build(original, count)
    expect_equal(dim(v$density)[2], count)
    expect_true(all(is.finite(v$density) & v$density >= 0))
    expect_equal(v$floor_fraction, 2 / 6)
    tau = rowSums(aperm(v$density, c(1, 3, 2)), dims = 2) * v$size[2] / count
    expect_equal(as.vector(tau), low + high)
    expect_equal(v$density[,, 2], reference$density[,, 2])
    expect_equal(v$density[3, , 1], reference$density[3, , 1])
    if (count > 1) {
      expect_equal(v$density[1:2, 1, 1], c(0, 0))
      expect_gt(v$density[3, 1, 1], 0)
      expect_equal(v$density[, count, ], reference$density[, count, ])
    }
  }
})

test_that("a diagnosed floor can position satellite residuals without creating cloud", {
  skip_if_not_installed("ambient")
  grid = list(
    nx = 2L,
    nz = 1L,
    ground = c(50, 50),
    source_ground = c(150, 150),
    width = c(2, 1),
    metres = cbind(c(0, 500), 0),
    spacing_m = 500,
    floor_agl = c(230, 400)
  )
  v = reconstruct_cloud_volume(
    grid,
    c(1, 0),
    list(gain = c(1, 0), distance_m = c(600, 0)),
    list(
      tau = c(8, 8),
      measured = c(FALSE, FALSE),
      smooth = c(NA_real_, NA_real_)
    ),
    1:2,
    c(NA_real_, NA_real_),
    c(950, 950),
    NULL,
    1000,
    2000,
    2,
    10,
    1,
    "uniform",
    0
  )
  expect_equal(v$altitude, c(280, 850))
  expect_equal(rowSums(v$density[,, 1]) * v$size[2] / 10, c(8, 0))
  expect_equal(v$floor_fraction, 1)
})

test_that("negligible ice tails cannot set the vertical resolution of a low deck", {
  r = terra::rast(
    ncols = 2,
    nrows = 2,
    xmin = -93,
    xmax = -92,
    ymin = 34,
    ymax = 35,
    crs = "EPSG:4326"
  )
  grid = list(
    ll = terra::xyFromCell(r, 1:4),
    source_ground = rep(0, 4),
    ground = rep(0, 4)
  )
  profile = function(ice) {
    v = c(100, 400, 600, 9800, 10000, .001, .001, 0, 0, 0, 0, 0, 0, 0, ice)
    layers = do.call(c, lapply(v, function(x) terra::setValues(r, x)))
    names(layers) = unlist(lapply(
      c("height", "liquid", "ice"),
      paste,
      c(1000, 975, 950, 275, 250),
      sep = "_"
    ))
    cloud_model_profile(layers, grid)
  }
  clear = profile(0)
  trace = profile(1e-12)
  cloud = profile(1e-5)
  expect_equal(trace, clear)
  expect_equal(max(trace$bounds), 600)
  expect_equal(max(cloud$bounds), 10000)
  expect_true(all(cloud$tau > trace$tau))
})

test_that("automatic and supplied HRRR profiles report the same terrain clearance", {
  skip_if_not_installed("ambient")
  local_rgl_use_null()
  on.exit(rgl::close3d(), add = TRUE)
  r = terra::rast(
    ncols = 8,
    nrows = 8,
    xmin = -91,
    xmax = -90.98,
    ymin = 38,
    ymax = 38.02,
    crs = "EPSG:4326",
    vals = 100
  )
  plot_3d(height_shade(r), heightmap = r, solid = FALSE, shadow = FALSE)
  vals = c(
    height_1000 = 100,
    height_950 = 700,
    liquid_1000 = .001,
    liquid_950 = .001,
    ice_1000 = 0,
    ice_950 = 0,
    surface_height = 200,
    cloud_base = 240,
    cloud_ceiling = 450,
    visibility = 14000
  )
  weather = do.call(c, unname(lapply(vals, function(x) terra::setValues(r, x))))
  names(weather) = names(vals)
  instant = as.POSIXct("2024-06-01 17:00:00", tz = "UTC")
  local_mocked_bindings(
    goes_nearest_scan = function(...) stop("archive offline"),
    cloud_hrrr_analysis = function(instant, grid, cache) {
      list(
        weather = weather[[1:6]],
        diagnostics = weather[[7:10]],
        cycle = instant
      )
    }
  )
  auto = render_clouds(instant, verbose = FALSE, layers = 6)
  expect_equal(auto$hrrr_floor$fraction, 1)
  expect_equal(
    auto$sources$status[auto$sources$product == "cloud floor"],
    "used"
  )
  volume = get_scene_context_value("goes_cloud_volumes")[[1]]
  expect_equal(auto$hrrr_floor$cell_height_m, diff(volume$altitude) / 6)
  expect_true(all(volume$density[, 1, ] == 0))
  local = render_clouds(
    instant,
    hrrr = weather,
    verbose = FALSE,
    layers = 6,
    clear_clouds = TRUE
  )
  expect_equal(local$hrrr_floor, auto$hrrr_floor)
  expect_equal(
    get_scene_context_value("goes_cloud_volumes")[[1]]$density,
    volume$density
  )
  plain = render_clouds(
    instant,
    hrrr = weather[[1:6]],
    verbose = FALSE,
    layers = 6,
    clear_clouds = TRUE
  )
  expect_null(plain$hrrr_floor)
  expect_true(any(
    get_scene_context_value("goes_cloud_volumes")[[1]]$density[, 1, ] > 0
  ))
})
