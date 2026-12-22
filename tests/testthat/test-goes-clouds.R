test_that("GOES date-times identify an instant independently of the system timezone", {
  expected = as.POSIXct("2024-06-01 17:03:00", tz = "UTC")
  expect_equal(goes_datetime("2024-06-01 17:03"), expected)
  expect_equal(goes_datetime("2024-06-01T12:03:00-05:00"), expected)
  expect_equal(
    goes_datetime(as.POSIXlt(expected, tz = "America/Chicago")),
    expected
  )
  expect_error(goes_datetime("2024-02-30T01:00Z"), "valid datetime")
  expect_error(goes_datetime("2024-06-01T12:03:00+01:67"), "valid datetime")
  expect_error(goes_datetime(c(expected, expected)), "one valid datetime")
  expect_error(goes_datetime("2001-01-01T12:00Z"), "archive")
})

test_that("archive midpoint lookup handles ties, year boundaries and missing days", {
  # Two scans straddle New Year with their midpoints exactly two minutes away.
  listing = function(platform, prefix, directories, cache) {
    keys = switch(
      prefix,
      "ABI-L2-ACMF/" = c("ABI-L2-ACMF/2023/", "ABI-L2-ACMF/2024/"),
      "ABI-L2-ACMF/2024/" = "ABI-L2-ACMF/2024/001/",
      "ABI-L2-ACMF/2023/" = "ABI-L2-ACMF/2023/365/",
      "ABI-L2-ACMF/2023/365/" = "ABI-L2-ACMF/2023/365/23/OR_ABI-L2-ACMF-M6_G16_s20233652357000_e20233652359000_c20240010000000.nc",
      "ABI-L2-ACMF/2024/001/" = "ABI-L2-ACMF/2024/001/00/OR_ABI-L2-ACMF-M6_G16_s20240010001000_e20240010003000_c20240010004000.nc",
      character()
    )
    data.frame(key = keys, bytes = rep(100, length(keys)))
  }
  local_mocked_bindings(goes_archive_listing = listing)
  a = goes_nearest_scan(
    "ABI-L2-ACMF",
    goes_datetime("2024-01-01 00:00Z"),
    16L,
    tempdir()
  )
  expect_equal(a$midpoint, goes_datetime("2023-12-31 23:58Z"))
  b = goes_nearest_scan(
    "ABI-L2-ACMF",
    goes_datetime("2024-01-15 01:00Z"),
    16L,
    tempdir()
  )
  expect_equal(b$midpoint, goes_datetime("2024-01-01 00:02Z"))
  # A later request on the same map can be closest to a scan after that time.
  next_scan = goes_nearest_scan(
    "ABI-L2-ACMF",
    goes_datetime("2024-01-01 00:01Z"),
    16L,
    tempdir()
  )
  expect_equal(next_scan$midpoint, goes_datetime("2024-01-01 00:02Z"))
})

test_that("a valid full-disk mask fills local gaps ahead of an unknown regional mask", {
  time = goes_datetime("2024-06-01T17:03:00Z")
  grid = list(ll = matrix(c(-90, 38), nrow = 1), ground = 0)
  full_disk = 1
  local_mocked_bindings(
    goes_nearest_scan = function(product, instant, ...) {
      data.frame(
        product,
        midpoint = instant + as.integer(product == "ABI-L2-ACMF")
      )
    },
    goes_download_scan = function(scan, cache) scan$product,
    goes_cloud_footprint = function(path, ...) {
      list(cover = if (path == "ABI-L2-ACMF") full_disk else NA_real_)
    }
  )
  lookup = function() goes_cloud_observation(time, grid, 1500, tempdir(), TRUE)
  expect_equal(lookup()$scan$product, "ABI-L2-ACMF")
  full_disk = NA_real_
  expect_equal(lookup()$scan$product, "ABI-L2-ACMC")
})

test_that("GOES depth uses the coarser retrieval grid and native pixel budgets", {
  file = test_path("fixtures", "goes-cloud-depth.nc")
  local_mocked_bindings(goes_same_scan_file = function(...) file)
  cod = goes_abi_read(terra::sds(file)["COD"])
  if (max(terra::res(cod)) < .001) {
    meta = terra::metags(cod)
    h = as.numeric(meta$value[
      meta$name == "goes_imager_projection#perspective_point_height"
    ])
    terra::ext(cod) = terra::ext(as.vector(terra::ext(cod)) * h)
  }
  mask = terra::disagg(terra::rast(cod), 2)
  # The last four native pixels contain a flagged depth of 4, a fill
  # value, a negative depth and a flagged zero. Sample the first one
  # again outside the cloud footprint to check the mask still applies.
  tail_cells = terra::ncell(cod) - c(3:0, 3)
  xy = rbind(
    terra::xyFromCell(mask, 3:4),
    terra::xyFromCell(cod, tail_cells)
  )
  obs = list(
    cover = c(rep(1, 6), 0),
    cells = terra::cellFromXY(mask, xy),
    geometry = mask,
    xy = xy
  )
  op = goes_scan_optical_depth(
    list(product = "ABI-L2-ACMF"),
    16L,
    tempdir(),
    obs
  )
  expect_equal(op$cells, c(terra::cellFromXY(cod, xy[1:6, ]), NA_real_))
  expect_equal(op$cells[1], op$cells[2])
  expect_equal(op$measured, c(TRUE, TRUE, TRUE, FALSE, FALSE, TRUE, FALSE))
  expect_equal(op$tau, c(12, 12, 4, 6, 6, 0, 6))
  expect_equal(op$fraction, 4 / 6)
})

test_that("overcast red contrast is bounded and rejects flat or missing imagery", {
  footprint = rep(1, 101)
  red = seq(.25, .65, length.out = 101)
  red[51] = NA_real_
  core = goes_core_fraction(red, footprint, overcast = TRUE)
  expect_equal(range(core, na.rm = TRUE), c(.35, .65))
  expect_true(is.na(core[51]))
  expect_true(all(is.na(goes_core_fraction(red / 20, footprint, TRUE))))
  expect_true(all(is.na(goes_core_fraction(
    rep(NA_real_, 101),
    footprint,
    TRUE
  ))))
  expect_equal(mean(core, na.rm = TRUE), .5)
  # One tiny clear opening should not set the brightness scale of the deck.
  expect_equal(
    goes_core_fraction(c(red, .01), c(footprint, 0), TRUE),
    c(core, NA_real_)
  )
})

test_that("GOES red guidance requires clear reference and within-cloud contrast", {
  footprint = c(0, 0, .5, 1, 1, NA)
  for (red in list(
    rep(NA_real_, 6),
    c(0, 0, .5, .5, .5, .8),
    c(0, 0, .01, .01, .005, .01)
  )) {
    expect_true(all(is.na(goes_core_fraction(red, footprint))))
  }
  expect_true(all(is.na(goes_core_fraction(
    seq(.1, .9, length.out = 6),
    rep(1, 6)
  ))))
  core = goes_core_fraction(c(.1, .1, .1, .5, .9, .2), footprint)
  expect_equal(core[c(1, 2, 3, 5, 6)], c(NA, NA, 0, 1, NA))
  ext = c(0, 3, 4, 7, 0, 0)
  native = c(1L, 1L, 2L, 2L, 3L, 3L)
  changed = goes_core_extinction(ext, native, rep(c(0, 1), 3))
  expect_equal(rowsum(changed, native), rowsum(ext, native))
  expect_lt(changed[3], ext[3])
})

test_that("render_clouds uses the cached map, preserves missing data and replaces clouds transactionally", {
  skip_if_not_installed("ambient")
  local_rgl_use_null()
  on.exit(rgl::close3d(), add = TRUE)
  # The small ABI fixture is cloudy northwest of its subpoint, clear to
  # the northeast and southwest, and has bad quality in the southeast.
  path = test_path("fixtures", "goes-cloud-mask.nc")
  cache = tempfile()
  withr::local_options(list(rayshader.goes_cache = cache))
  available = TRUE
  depth_available = FALSE
  depth_path = test_path("fixtures", "goes-cloud-depth.nc")
  red_path = test_path("fixtures", "goes-cloud-red.nc")
  red_available = FALSE
  local_mocked_bindings(
    goes_archive_listing = function(platform, prefix, ...) {
      if (startsWith(prefix, "ABI-L2-CMIPF/")) {
        bands = if (red_available) c("C02", "C13") else "C13"
        return(data.frame(
          key = paste0(
            prefix,
            "OR_ABI-L2-CMIPF-M6",
            bands,
            "_G16_s20241531702000_e20241531704000_c20241531705000.nc"
          ),
          bytes = file.size(red_path)
        ))
      }
      if (depth_available) {
        data.frame(
          key = "ABI-L2-CODF/2024/153/17/OR_ABI-L2-CODF-M6_G16_s20241531702000_e20241531704000_c20241531705000.nc",
          bytes = file.size(depth_path)
        )
      } else {
        data.frame(key = character(), bytes = numeric())
      }
    },
    goes_nearest_scan = function(product, instant, platform, cache) {
      expect_equal(platform, 16L)
      if (product == "ABI-L2-ACMC") {
        return(NULL)
      }
      data.frame(
        product = product,
        start = instant - 60,
        end = instant + 60,
        midpoint = instant,
        url = "OR_ABI-L2-ACMF-M6_G16_s20241531702000_e20241531704000_c20241531705000.nc",
        bytes = file.size(path)
      )
    },
    goes_download_scan = function(scan, cache) {
      if (!available) {
        stop("test archive unavailable")
      }
      if (grepl("CMIPF", scan$url, fixed = TRUE)) {
        expect_match(scan$url, "M6C02_G16")
        return(red_path)
      }
      if (grepl("CODF", scan$url, fixed = TRUE)) depth_path else path
    }
  )
  r = terra::rast(
    nrows = 12,
    ncols = 18,
    xmin = -75.14,
    xmax = -74.86,
    ymin = -.1,
    ymax = .1,
    crs = "EPSG:4326"
  )
  # Negative bathymetry should put the cloud base above sea level.
  terra::values(r) = rep(-100, terra::ncell(r))
  plot_3d(height_shade(r), heightmap = r, solid = FALSE, shadow = FALSE)
  render_nominal = function(...) render_clouds(..., cloud_structure = "nominal")
  scan = render_nominal("2024-06-01T17:03:00Z", layers = 5)
  expect_equal(scan$product, "ABI-L2-ACMF")
  expect_equal(scan$sources$status, c("used", "unavailable"))
  expect_equal(scan$sources$time_utc[1], scan$midpoint)
  expect_equal(scan$valid_fraction, .75, tolerance = .025)
  expect_equal(scan$cloud_fraction, 1 / 3, tolerance = .025)
  v = get_scene_context_value("goes_cloud_volumes")[[1L]]
  expect_equal(min(v$altitude), 1000)
  column = apply(v$density, c(1, 3), sum) * v$size[2] / 5
  ix = round(nrow(column) * c(.2, .8))
  iz = round(ncol(column) * c(.2, .8))
  expect_equal(as.numeric(column[ix, iz]), c(6, 0, 0, 0), tolerance = 1e-8)
  expect_true(all(v$ids %in% rgl::ids3d()$id))
  available = FALSE
  expect_error(
    render_nominal(datetime = scan$requested, clear_clouds = TRUE),
    "test archive unavailable"
  )
  expect_true(all(v$ids %in% rgl::ids3d()$id))
  available = TRUE
  render_nominal(datetime = scan$requested, layers = 5, clear_clouds = TRUE)
  expect_false(any(v$ids %in% rgl::ids3d()$id))
  next_clouds = get_scene_context_value("goes_cloud_volumes")
  expect_length(next_clouds, 1L)
  expect_equal(next_clouds[[1]]$density, v$density)
  depth_available = TRUE
  measured = render_nominal(
    datetime = scan$requested,
    layers = 5,
    clear_clouds = TRUE
  )
  expect_identical(measured$optical_depth_file, depth_path)
  expect_match(measured$optical_depth_rule, "any DQF")
  expect_match(
    measured$sources$detail[measured$sources$product == "optical depth"],
    measured$optical_depth_rule,
    fixed = TRUE
  )
  expect_equal(
    measured$sources$time_utc[measured$sources$product == "optical depth"],
    measured$midpoint
  )
  expect_gt(measured$measured_opacity_fraction, .8)
  v = get_scene_context_value("goes_cloud_volumes")[[1L]]
  uniform_density = v$density
  expect_equal(
    sum(v$density[ix[1], , iz[1]]) * v$size[2] / 5,
    12,
    tolerance = 1e-8
  )
  traced = render_highquality(
    return_scene = TRUE,
    light = FALSE,
    reset_scene_cache = TRUE
  )
  settings = attr(traced, "ray_render_settings")
  expect_identical(settings$max_depth, 600L)
  expect_identical(settings$roulette_active_depth, 20L)
  custom = render_highquality(
    return_scene = TRUE,
    light = FALSE,
    max_depth = 80L,
    roulette_active_depth = 10L
  )
  overrides = attr(custom, "ray_render_settings")
  expect_identical(overrides$max_depth, 80L)
  expect_identical(overrides$roulette_active_depth, 10L)
  media = lapply(seq_len(nrow(traced)), function(i) {
    traced$shape_info[[i]]$medium$type
  })
  expect_equal(sum(vapply(media, identical, logical(1), "grid")), 1L)
  shape = traced$shape_info[[which(vapply(
    media,
    identical,
    logical(1),
    "grid"
  ))]]
  expect_equal(
    shape$medium$bounds,
    rbind(-v$size / 2, v$size / 2),
    ignore_attr = TRUE
  )
  expect_gt(shape$shape_properties$boxinfo[2], v$size[2])
  missing_red = render_clouds(
    scan$requested,
    layers = 5,
    clear_clouds = TRUE,
    cloud_structure = "goes_red"
  )
  expect_null(missing_red$reflectance_file)
  expect_equal(missing_red$reflectance_guided_fraction, 0)
  expect_equal(
    get_scene_context_value("goes_cloud_volumes")[[1L]]$density,
    uniform_density
  )
  red_available = TRUE
  guided = render_clouds(
    scan$requested,
    layers = 5,
    clear_clouds = TRUE,
    cloud_structure = "goes_red"
  )
  expect_identical(guided$reflectance_file, red_path)
  expect_gt(guided$reflectance_guided_fraction, .5)
  guided_volume = get_scene_context_value("goes_cloud_volumes")[[1L]]
  initial_tau = apply(uniform_density, c(1, 3), sum) * v$size[2] / 5
  red_tau = apply(guided_volume$density, c(1, 3), sum) *
    guided_volume$size[2] /
    5
  expect_equal(sum(red_tau), sum(initial_tau), tolerance = 1e-10)
  expect_equal(red_tau == 0, initial_tau == 0)
  expect_gt(max(abs(red_tau - initial_tau)), 1)
  expect_false(isTRUE(all.equal(guided_volume$altitude, v$altitude)))
  # Override the north with a clear SCL code, add puffs over GOES-clear and
  # QA-missing cells in the south, and leave a northwest strip unclassified.
  xy = terra::xyFromCell(r, seq_len(terra::ncell(r)))
  scl = terra::rast(r)
  terra::values(scl) = ifelse(xy[, 1] < -75.07, 7, ifelse(xy[, 2] > 0, 11, 9))
  scl_file = tempfile(fileext = ".tif")
  terra::writeRaster(scl, scl_file)
  fused = render_nominal(
    scan$requested,
    layers = 5,
    clear_clouds = TRUE,
    cloud_source = scl_file,
    cloud_source_type = "sen2cor"
  )
  expect_equal(fused$cloud_source$type, "sen2cor")
  expect_match(
    fused$sources$product[fused$sources$source == "User"],
    "Sen2Cor SCL"
  )
  expect_equal(
    fused$sources$fraction[fused$sources$source == "User"],
    fused$cloud_source$coverage_fraction
  )
  expect_equal(fused$cloud_source$files, normalizePath(scl_file))
  expect_equal(
    fused$cloud_source$coverage_fraction,
    mean(terra::values(scl) != 7),
    tolerance = .002
  )
  expect_equal(fused$valid_fraction, 1)
  expect_gt(fused$measured_opacity_fraction, 0)
  expect_lt(fused$measured_opacity_fraction, measured$measured_opacity_fraction)
  v = get_scene_context_value("goes_cloud_volumes")[[1L]]
  column = apply(v$density, c(1, 3), sum) * v$size[2] / 5
  ix = round(nrow(column) * c(.1, .4, .8))
  iz = round(ncol(column) * c(.2, .8))
  expect_equal(
    as.numeric(column[ix, iz]),
    c(12, 0, 0, 0, 6, 6),
    tolerance = 1e-7
  )

  # The same footprint as an in-memory fractional product should be identical.
  fraction = terra::ifel(scl == 7, NA, scl == 9)
  generic = render_nominal(
    scan$requested,
    layers = 5,
    clear_clouds = TRUE,
    cloud_source = fraction
  )
  expect_equal(generic$cloud_fraction, fused$cloud_fraction)
  current = get_scene_context_value("goes_cloud_volumes")[[1L]]
  expect_equal(current$density, v$density)
  expect_error(
    render_nominal(scan$requested, cloud_source = scl, clear_clouds = TRUE),
    "between 0 and 1"
  )
  expect_true(all(current$ids %in% rgl::ids3d()$id))
  render_floating_overlay(clear_layers = TRUE)
  expect_null(get_scene_context_value("goes_cloud_volumes"))
  expect_null(get_scene_zaxis_data("cloud"))
  # The public entry point also accepts a saved texture map in terrain coordinates.
  profile = c(
    terra::rast(r, vals = .25),
    terra::rast(r, vals = 350),
    terra::rast(r, vals = .6)
  )
  names(profile) = c("contrast", "range_m", "hurst")
  texture_file = tempfile(fileext = ".tif")
  terra::writeRaster(profile, texture_file)
  with_texture = render_nominal(
    scan$requested,
    layers = 5,
    billow_texture = texture_file
  )
  expect_equal(with_texture$cloud_fraction, measured$cloud_fraction)
  v = get_scene_context_value("goes_cloud_volumes")[[1]]
  expect_false(identical(v$density, uniform_density))
  expect_equal(with_texture$billow_texture, "measured")
  expect_error(
    render_nominal(scan$requested, billow_texture = "bad-mode"),
    "clustered"
  )
  render_floating_overlay(clear_layers = TRUE)
  # The automatic path uses the same fixture with optional height/model absent.
  auto = render_clouds(scan$requested, clear_clouds = TRUE)
  expect_identical(auto$billow_texture, "uniform")
  expect_null(auto$billow_window)
  expect_identical(auto$reflectance_file, red_path)
  expect_identical(auto$optical_depth_file, depth_path)
  expect_true(all(
    c("cloud-top height", "C02 red", "CONUS pressure levels") %in%
      auto$sources$product
  ))
  expect_identical(
    auto$optical_depth_rule,
    "finite nonnegative depths, any DQF"
  )
  auto_volume = get_scene_context_value("goes_cloud_volumes")[[1]]
  expect_equal(dim(auto_volume$density)[2], 48L)
  expect_identical(auto_volume$phase_g, .85)
  expect_gt(auto$reflectance_guided_fraction, .5)
  expect_false(auto$hrrr_cloud_used)
  expect_gt(auto$acquisition$sun_elevation, 0)
  traced = render_highquality(return_scene = TRUE, cloud_view = "satellite")
  cam = attr(traced, "ray_cameras")[[1]]
  expect_equal(cam$motion$fov, 0)
  angles = auto$acquisition
  sunlight = c(
    -cospi(angles$sun_elevation / 180) * sinpi(angles$sun_direction / 180),
    sinpi(angles$sun_elevation / 180),
    cospi(angles$sun_elevation / 180) * cospi(angles$sun_direction / 180)
  )
  expect_equal(attr(traced, "ray_infinite_lights")[[1]]$direction, sunlight)
  override = render_highquality(
    return_scene = TRUE,
    light_altitude = 0,
    light_direction = 90
  )
  expect_equal(
    attr(override, "ray_infinite_lights")[[1]]$direction,
    c(-1, 0, 0)
  )
  direction = as.numeric(cam$motion[1, c("x", "y", "z")]) -
    as.numeric(cam$motion[1, c("dx", "dy", "dz")])
  expect_equal(direction / sqrt(sum(direction^2)), auto$acquisition$toward)
  render_floating_overlay(clear_layers = TRUE)
  # A fine red band without a separate footprint may include bright ground.
  # Keep it available for gap correction without learning a texture from it.
  red_only = render_clouds(
    scan$requested,
    cloud_reflectance = terra::rast(r, vals = .5),
    layers = 4,
    verbose = FALSE
  )
  expect_identical(red_only$billow_texture, "uniform")
  expect_null(red_only$billow_window)
  expect_true("fine red" %in% red_only$sources$product)
  render_floating_overlay(clear_layers = TRUE)
  deck = render_clouds(
    scan$requested,
    cloud_source = terra::rast(r, vals = 1),
    hrrr = NULL,
    layers = 4,
    verbose = FALSE
  )
  expect_true(deck$overcast_contrast)
  expect_true(any(grepl("within overcast cloud", deck$sources$detail)))
  expect_equal(deck$estimated_opacity_fraction, 0)
  expect_false(auto$overcast_contrast)
  render_floating_overlay(clear_layers = TRUE)
  depth_available = FALSE
  night = render_clouds("2024-06-01T05:03:00Z", hrrr = NULL, layers = 4)
  expect_lt(night$acquisition$sun_elevation, 0)
  expect_equal(
    night$sources$detail[night$sources$product == "C02 red"],
    "nighttime"
  )
  expect_null(night$reflectance_file)
  expect_null(attr(
    render_highquality(return_scene = TRUE),
    "ray_infinite_lights"
  ))
  render_floating_overlay(clear_layers = TRUE)
  # Entirely clear observed sky is a successful observation with no volume.
  clear = terra::crop(r, terra::ext(-74.94, -74.86, .04, .1))
  plot_3d(height_shade(clear), heightmap = clear, solid = FALSE, shadow = FALSE)
  clear_scan = render_clouds(datetime = scan$requested)
  expect_equal(clear_scan$cloud_fraction, 0)
  expect_length(get_scene_context_value("goes_cloud_volumes"), 0L)
})

test_that("fine cloud masks preserve fractional area at no-data holes and tile edges", {
  tile = terra::rast(
    nrow = 2,
    ncol = 2,
    xmin = .5,
    xmax = 2.5,
    ymin = 0,
    ymax = 2,
    crs = "EPSG:4326",
    vals = c(1, .5, NA, 0)
  )
  template = terra::rast(
    nrow = 1,
    ncol = 3,
    xmin = 0,
    xmax = 6,
    ymin = 0,
    ymax = 2,
    crs = "EPSG:4326"
  )
  cover = goes_cloud_source_cover(tile, "fraction", template)
  expect_equal(cover$cloud_area, c(1.25, .25, 0) / 4)
  expect_equal(cover$observed_area, c(2, 1, 0) / 4)
  # The same physical strip on a Mercator map retains its area and west/east order.
  corners = terra::project(
    rbind(c(0, 0), c(6, 2)),
    terra::crs(template),
    "EPSG:3857"
  )
  projected = terra::rast(
    terra::ext(corners[, 1], corners[, 2]),
    nrow = 1,
    ncol = 3,
    crs = "EPSG:3857"
  )
  warped = goes_cloud_source_cover(tile, "fraction", projected)
  expect_equal(warped$cloud_area, cover$cloud_area, tolerance = .001)
  expect_equal(warped$observed_area, cover$observed_area, tolerance = .001)
  scl = terra::rast(
    nrow = 3,
    ncol = 4,
    xmin = 0,
    xmax = 4,
    ymin = 0,
    ymax = 3,
    crs = "EPSG:4326",
    vals = 0:11
  )
  cover = goes_cloud_source_cover(
    terra::as.factor(scl),
    "sen2cor",
    terra::rast(scl)
  )
  expect_equal(cover$cloud_area, as.numeric(0:11 %in% c(8, 9)))
  expect_equal(cover$observed_area, as.numeric(!0:11 %in% c(0, 1, 7)))
  expect_null(cover$cirrus_area)
  ice = goes_cloud_source_cover(
    terra::as.factor(scl),
    "sen2cor",
    terra::rast(scl),
    include_cirrus = TRUE
  )
  expect_equal(ice$cloud_area, cover$cloud_area)
  expect_equal(ice$cirrus_area, as.numeric(0:11 == 10))
  half = goes_cloud_source_cover(
    scl,
    "sen2cor",
    terra::aggregate(scl, fact = c(1, 2)),
    TRUE
  )
  expect_equal(half$cirrus_area, c(rep(0, 5), .5))
})

test_that("Sen2Cor cirrus is opt-in and can supply the only visible layer", {
  expect_error(render_clouds(cirrus_optical_depth = -1), "nonnegative")
  expect_error(
    render_clouds("2024-05-01", cirrus_optical_depth = .4),
    "Sen2Cor"
  )
  skip_if_not_installed("ambient")
  local_rgl_use_null()
  on.exit(rgl::close3d(), add = TRUE)
  local_mocked_bindings(goes_cloud_observation = function(...) {
    stop("no satellite")
  })
  r = terra::rast(
    nrows = 24,
    ncols = 24,
    xmin = 400000,
    xmax = 406000,
    ymin = 4600000,
    ymax = 4606000,
    crs = "EPSG:32617",
    vals = 0
  )
  plot_3d(
    height_shade(r),
    heightmap = r,
    vertical_exaggeration = 1,
    solid = FALSE,
    shadow = FALSE
  )
  ice = terra::setValues(r, 10)
  draw = function(tau) {
    render_clouds(
      "2024-05-01 16:00",
      cloud_source = ice,
      cloud_source_type = "sen2cor",
      hrrr = NULL,
      cirrus_optical_depth = tau,
      clear_clouds = TRUE,
      verbose = FALSE
    )
  }
  expect_equal(draw(0)$cloud_fraction, 0)
  expect_length(get_scene_context_value("goes_cloud_volumes"), 0)
  obs = draw(.35)
  expect_equal(obs$cloud_source$cirrus_fraction, 1, tolerance = .001)
  expect_equal(obs$cloud_fraction, obs$cloud_source$cirrus_fraction)
  expect_true(any(grepl("thin cirrus", obs$sources$product)))
  v = get_scene_context_value("goes_cloud_volumes")[[1]]
  expect_equal(v$altitude, c(9000, 10000))
  tau = apply(v$density, c(1, 3), sum) * v$size[2] / dim(v$density)[2]
  expect_equal(mean(tau), .35 * obs$cloud_source$cirrus_fraction)
})

test_that("cloud sources are validated before fetching GOES or clearing a scene", {
  skip_if_not_installed("ambient")
  local_rgl_use_null()
  on.exit(rgl::close3d(), add = TRUE)
  local_mocked_bindings(goes_nearest_scan = function(...) {
    stop("unexpected archive access")
  })
  r = terra::rast(
    nrows = 8,
    ncols = 12,
    xmin = -75.1,
    xmax = -74.9,
    ymin = -.1,
    ymax = .1,
    crs = "EPSG:4326",
    vals = 10
  )
  plot_3d(height_shade(r), heightmap = r, solid = FALSE, shadow = FALSE)
  time = "2024-06-01 17:03Z"
  expect_error(render_clouds(cloud_source = r, clear_clouds = TRUE), "datetime")
  expect_error(render_clouds(time, cloud_source = c(r, r)), "one band")
  expect_error(
    render_clouds(time, cloud_source = matrix(0, 2, 2)),
    "georeferenced"
  )
  expect_error(
    render_clouds(time, cloud_source = r, cloud_source_type = "RGB"),
    "fraction"
  )
  expect_error(
    render_clouds(time, cloud_source = terra::shift(r, dx = 10)),
    "does not overlap"
  )
  expect_error(
    render_clouds(time, cloud_source = terra::rast(r, vals = NA_real_)),
    "no valid coverage"
  )
  no_crs = terra::rast(r, vals = 0)
  terra::crs(no_crs) = ""
  expect_error(render_clouds(time, cloud_source = no_crs), "CRS")
})

test_that("unreferenced terrain and out-of-view maps fail before archive access", {
  skip_if_not_installed("ambient")
  local_rgl_use_null()
  on.exit(rgl::close3d(), add = TRUE)
  local_mocked_bindings(goes_nearest_scan = function(...) {
    stop("unexpected archive access")
  })
  m = matrix(1, 12, 15)
  plot_3d(height_shade(m), heightmap = m, solid = FALSE, shadow = FALSE)
  expect_error(render_clouds(datetime = "2024-06-01 00:00"), "extent, CRS")
  r = terra::rast(
    nrows = 10,
    ncols = 12,
    xmin = 106,
    xmax = 107,
    ymin = 3,
    ymax = 4,
    crs = "EPSG:4326"
  )
  terra::values(r) = rep(10, terra::ncell(r))
  plot_3d(height_shade(r), heightmap = r, solid = FALSE, shadow = FALSE)
  expect_error(render_clouds(datetime = "2024-06-01 00:00"), "field of view")
})

test_that("a datetime uses available HRRR or supplied cover during a GOES outage", {
  skip_if_not_installed("ambient")
  local_rgl_use_null()
  on.exit(rgl::close3d(), add = TRUE)
  r = terra::rast(
    nrows = 8,
    ncols = 9,
    xmin = -91,
    xmax = -90.98,
    ymin = 38,
    ymax = 38.02,
    crs = "EPSG:4326",
    vals = 100
  )
  plot_3d(height_shade(r), heightmap = r, solid = FALSE, shadow = FALSE)
  values = c(1000, 1400, .001, .001, 0, 0)
  model = do.call(c, lapply(values, function(v) terra::setValues(r, v)))
  names(model) = c(
    "height_900",
    "height_850",
    "liquid_900",
    "liquid_850",
    "ice_900",
    "ice_850"
  )
  cycle = as.POSIXct("2024-06-01 17:00:00", tz = "UTC")
  time = cycle + 600
  local_mocked_bindings(
    goes_nearest_scan = function(...) stop("archive offline"),
    cloud_hrrr_analysis = function(instant, grid, cache) {
      expect_equal(instant, time)
      list(weather = model, cycle = cycle)
    }
  )
  msgs = utils::capture.output(info <- render_clouds(time), type = "message")
  expect_match(paste(msgs, collapse = " "), "HRRR.*2024-06-01 17:00:00 UTC")
  expect_match(paste(msgs, collapse = " "), "GOES.*archive offline")
  expect_equal(info$sources$source, c("GOES", "HRRR"))
  expect_equal(info$sources$status, c("unavailable", "used"))
  expect_null(info$midpoint)
  expect_null(info$acquisition$toward)
  expect_true(info$hrrr_cloud_used)
  v = get_scene_context_value("goes_cloud_volumes")[[1L]]
  expect_gt(max(v$density), 0)
  expect_error(
    render_highquality(return_scene = TRUE, cloud_view = "satellite"),
    "GOES"
  )
  expect_error(
    render_clouds(time, hrrr = NULL, clear_clouds = TRUE, verbose = FALSE),
    "archive offline"
  )
  expect_true(all(v$ids %in% rgl::ids3d()$id))
  vals = terra::values(model)
  vals[, 3:4] = 0
  terra::values(model) = vals
  expect_message(
    clear <- render_clouds(time, verbose = FALSE, clear_clouds = TRUE),
    NA
  )
  expect_equal(clear$sources$status, c("unavailable", "clear"))
  expect_length(get_scene_context_value("goes_cloud_volumes"), 0L)
  detail = terra::setValues(r, rep(c(0, 1), length.out = terra::ncell(r)))
  info = render_clouds(
    time,
    hrrr = NULL,
    cloud_source = detail,
    verbose = FALSE
  )
  expect_equal(info$sources$status, c("unavailable", "skipped", "used"))
  expect_equal(info$valid_fraction, 1)
  expect_gt(info$cloud_fraction, 0)
  expect_equal(
    goes_datetime("2016-06-01T12:00Z", require_goes = FALSE),
    as.POSIXct("2016-06-01 12:00:00", tz = "UTC")
  )
})
