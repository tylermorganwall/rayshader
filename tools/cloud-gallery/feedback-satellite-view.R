#' @param view GOES or Sentinel camera key from the experiment table.
#' @param frame Projected HRRR render grid in metres.
#' @param case Matched acquisition from the scene manifest.
#' @param gallery Gallery script directory.
#' @param cache Weather file cache directory.
#' @return Scene-space camera basis, sun direction, and fixed ground-grid ray coordinates.
#' @keywords internal
gallery_satellite_view = function(view, frame, case, gallery, cache) {
  angles = read.csv(file.path(gallery, "feedback-view-angles.csv"))
  angles = angles[angles$example == case$example, ]
  center = c(
    mean(c(terra::xmin(frame), terra::xmax(frame))),
    mean(c(terra::ymin(frame), terra::ymax(frame)))
  )
  ll = terra::project(matrix(center, 1), terra::crs(frame), "EPSG:4326")
  north = terra::project(
    ll + matrix(c(0, .01), 1),
    "EPSG:4326",
    terra::crs(frame)
  ) -
    center
  rotation = atan2(north[1], north[2]) * 180 / pi
  samples = vapply(
    seq_len(nrow(angles)),
    function(i) {
      a = angles[i, ]
      path = fetch_texture_asset(
        a$url,
        file.path(cache, a$directory, a$filename),
        a$bytes,
        TRUE
      )
      r = terra::rast(path)
      terra::extract(
        r,
        terra::project(matrix(center, 1), terra::crs(frame), terra::crs(r))
      )[[1]]
    },
    numeric(1)
  )
  names(samples) = angles$product
  az = samples[["vaa"]]
  zen = samples[["vza"]]
  nav = "HLS S30 viewing angles"
  if (view == "goes-view") {
    path = file.path(cache, "matched-cover-cod", basename(case$cod_url))
    variables = c(
      "nominal_satellite_subpoint_lon",
      "nominal_satellite_subpoint_lat",
      "nominal_satellite_height"
    )
    # ncdump exposes the three scalar coordinates omitted by GDAL's 2D raster view.
    dump = system2(
      "ncdump",
      c("-v", paste(variables, collapse = ","), shQuote(path)),
      stdout = TRUE
    )
    stopifnot(is.null(attr(dump, "status")))
    position = vapply(
      variables,
      function(key) {
        line = grep(paste0("^\\s*", key, " = "), dump, value = TRUE)
        stopifnot(length(line) == 1)
        as.numeric(sub(" ;.*", "", sub(".* = ", "", line)))
      },
      numeric(1)
    )
    sat_lon = position[[1]] * pi / 180
    sat_lat = position[[2]] * pi / 180
    h = position[[3]] * 1000
    ecef = function(lon, lat, alt) {
      e2 = 6.69437999014e-3
      n = 6378137 / sqrt(1 - e2 * sin(lat)^2)
      c(
        (n + alt) * cos(lat) * cos(lon),
        (n + alt) * cos(lat) * sin(lon),
        (n * (1 - e2) + alt) * sin(lat)
      )
    }
    lon = ll[1] * pi / 180
    lat = ll[2] * pi / 180
    delta = ecef(sat_lon, sat_lat, h) - ecef(lon, lat, 0)
    enu = rbind(
      c(-sin(lon), cos(lon), 0),
      c(-sin(lat) * cos(lon), -sin(lat) * sin(lon), cos(lat)),
      c(cos(lat) * cos(lon), cos(lat) * sin(lon), sin(lat))
    ) %*%
      delta
    az = (atan2(enu[1], enu[2]) * 180 / pi) %% 360
    zen = acos(enu[3] / sqrt(sum(enu^2))) * 180 / pi
    nav = "GOES-16 nominal ephemeris"
  }
  # World -X is map east and +Z is north. Keep camera image-up along
  # projected grid north. This basis is shared by rayrender and regridding.
  a = (az + rotation) * pi / 180
  z = zen * pi / 180
  toward = c(-sin(a) * sin(z), cos(z), cos(a) * sin(z))
  cross = function(x, y) {
    c(
      x[2] * y[3] - x[3] * y[2],
      x[3] * y[1] - x[1] * y[3],
      x[1] * y[2] - x[2] * y[1]
    )
  }
  right = cross(c(0, 0, 1), toward)
  right = right / sqrt(sum(right^2))
  up = cross(toward, right)
  # The satellite source panels are already reprojected to a ground map.
  # Render parallel rays, then sample the image at each ground map point's
  # projection, so elevated features exhibit satellite displacement.
  full_xy = terra::xyFromCell(frame, seq_len(terra::ncell(frame)))
  keep = abs(full_xy[, 1] - center[1]) < 15000 &
    abs(full_xy[, 2] - center[2]) < 12000
  xy = full_xy[keep, , drop = FALSE]
  east = xy[, 1] - center[1]
  northing = xy[, 2] - center[2]
  uv = cbind(
    -east * right[1] + northing * right[3],
    -east * up[1] + northing * up[3]
  )
  # Two spare pixels all around avoid bilinear edge padding.
  spacing = terra::res(frame)[1]
  dims = 2 * ceiling(apply(abs(uv), 2, max) / spacing + 2)
  list(
    toward = toward,
    up = up,
    dims = dims,
    uv = uv,
    spacing = spacing,
    shape = c(length(unique(northing)), length(unique(east))),
    sun_direction = samples[["saa"]] + rotation,
    sun_altitude = 90 - samples[["sza"]],
    meta = data.frame(
      view = view,
      source = nav,
      azimuth_true_deg = az,
      zenith_deg = zen,
      grid_north_rotation_deg = rotation,
      sun_azimuth_true_deg = samples[["saa"]],
      sun_elevation_deg = 90 - samples[["sza"]]
    )
  )
}

#' @param path Temporary rayrender PNG in the camera plane.
#' @param camera Satellite camera geometry and ground pixel positions.
#' @param output Destination of the north-up, ground-referenced image.
#' @return Output path after resampling the ray-traced image into the map frame.
#' @keywords internal
map_satellite_render = function(path, camera, output) {
  im = png::readPNG(path)
  x = camera$uv[, 1] / camera$spacing + ncol(im) / 2 + .5
  y = nrow(im) / 2 + .5 - camera$uv[, 2] / camera$spacing
  j = floor(x)
  i = floor(y)
  dx = x - j
  dy = y - i
  stopifnot(all(i >= 1 & i < nrow(im)), all(j >= 1 & j < ncol(im)))
  out = array(0, c(camera$shape, 3))
  for (k in 1:3) {
    band = im[,, k]
    v = (1 - dy) *
      ((1 - dx) * band[cbind(i, j)] + dx * band[cbind(i, j + 1)]) +
      dy * ((1 - dx) * band[cbind(i + 1, j)] + dx * band[cbind(i + 1, j + 1)])
    out[,, k] = matrix(v, nrow = camera$shape[1], byrow = TRUE)
  }
  png::writePNG(out, output)
  invisible(output)
}
