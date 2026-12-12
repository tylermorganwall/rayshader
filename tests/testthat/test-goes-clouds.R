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
  local_mocked_bindings(
    goes_archive_listing = function(...) {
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
  scan = render_clouds("2024-06-01T17:03:00Z", layers = 5)
  expect_equal(scan$product, "ABI-L2-ACMF")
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
    render_clouds(datetime = scan$requested, clear_clouds = TRUE),
    "test archive unavailable"
  )
  expect_true(all(v$ids %in% rgl::ids3d()$id))
  available = TRUE
  render_clouds(datetime = scan$requested, layers = 5, clear_clouds = TRUE)
  expect_false(any(v$ids %in% rgl::ids3d()$id))
  next_clouds = get_scene_context_value("goes_cloud_volumes")
  expect_length(next_clouds, 1L)
  expect_equal(next_clouds[[1]]$density, v$density)
  depth_available = TRUE
  measured = render_clouds(
    datetime = scan$requested,
    layers = 5,
    clear_clouds = TRUE
  )
  expect_identical(measured$optical_depth_file, depth_path)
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
  media = lapply(seq_len(nrow(traced)), function(i) {
    traced$shape_info[[i]]$medium$type
  })
  expect_equal(sum(vapply(media, identical, logical(1), "grid")), 1L)
  # Override the north with a clear SCL code, add puffs over GOES-clear and
  # QA-missing cells in the south, and leave a northwest strip unclassified.
  xy = terra::xyFromCell(r, seq_len(terra::ncell(r)))
  scl = terra::rast(r)
  terra::values(scl) = ifelse(xy[, 1] < -75.07, 7, ifelse(xy[, 2] > 0, 11, 9))
  scl_file = tempfile(fileext = ".tif")
  terra::writeRaster(scl, scl_file)
  fused = render_clouds(
    scan$requested,
    layers = 5,
    clear_clouds = TRUE,
    cloud_source = scl_file,
    cloud_source_type = "sen2cor"
  )
  expect_equal(fused$cloud_source$type, "sen2cor")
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
  generic = render_clouds(
    scan$requested,
    layers = 5,
    clear_clouds = TRUE,
    cloud_source = fraction
  )
  expect_equal(generic$cloud_fraction, fused$cloud_fraction)
  current = get_scene_context_value("goes_cloud_volumes")[[1L]]
  expect_equal(current$density, v$density)
  expect_error(
    render_clouds(scan$requested, cloud_source = scl, clear_clouds = TRUE),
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
  with_texture = render_clouds(
    scan$requested,
    layers = 5,
    billow_texture = texture_file
  )
  expect_equal(with_texture$cloud_fraction, measured$cloud_fraction)
  v = get_scene_context_value("goes_cloud_volumes")[[1]]
  expect_false(identical(v$density, uniform_density))
  expect_equal(with_texture$billow_texture, "measured")
  expect_error(
    render_clouds(scan$requested, billow_texture = "bad-mode"),
    "clustered"
  )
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
