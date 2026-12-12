#' @param weather Cropped 3 km HRRR grid, including geopotential heights.
#' @param profiles Cloud liquid water plus ice (g/kg), with cells in rows and altitudes in columns.
#' @param altitude Vertical cell centers in metres above sea level.
#' @param center Modeled eye in the HRRR projection, in metres.
#' @param fix_xy NHC eye fix in the same coordinates.
#' @param cache Directory for archived inputs.
#' @param satellite_weight Default `0.65`. Satellite fraction of the target column optical depth.
#' @param layer_depth_m Default `1200`. Nominal depth in metres for cloud added below the estimated top.
#' @return Two render density arrays and the co-framed GOES red-band reference image.
#' @keywords internal
build_dorian_fusion = function(
  weather,
  profiles,
  altitude,
  center,
  fix_xy,
  cache,
  satellite_weight = 0.65,
  layer_depth_m = 1200
) {
  stopifnot(
    length(satellite_weight) == 1,
    satellite_weight >= 0,
    satellite_weight <= 1,
    length(layer_depth_m) == 1,
    is.finite(layer_depth_m),
    layer_depth_m > 0
  )
  terrain = weather[["terrain"]]
  fine = terra::disagg(terra::rast(terrain), fact = 5)
  nx = terra::ncol(fine)
  nz = terra::nrow(fine)
  dz = diff(altitude)[1]
  # Convert one 400 m voxel of mixing ratio to the baseline render optical depth.
  tau_per_voxel = 8 * dz / 1000

  # Compare like with like. Move only the model clouds to the NHC fix.
  # Both control and fusion have identical terrain, registration and fine grid.
  shift_m = fix_xy - center
  aligned = array(0, c(nx, length(altitude), nz))
  model_tau = numeric(terra::ncell(fine))
  for (k in seq_along(altitude)) {
    layer = terra::setValues(terra::rast(terrain), profiles[, k])
    shifted = terra::shift(layer, dx = shift_m[1], dy = shift_m[2])
    q = terra::values(
      terra::resample(shifted, fine, method = "bilinear"),
      mat = FALSE
    )
    q[!is.finite(q)] = 0
    aligned[, k, ] = q
    model_tau = model_tau + q * tau_per_voxel
  }

  goes = read_dorian_goes(cache, terrain)
  # An IR brightness temperature only approximates the emitting top. Use the
  # median storm-area temperature sounding down to the tropopause, retaining
  # the first upward crossing at inversions. Thin cirrus can appear too warm.
  pressure = seq(1000, 100, -50)
  temp = read_gallery_hrrr(
    cache,
    numeric(),
    cycle = "20190901-18",
    temperature_levels = pressure
  )
  temp = temp[[paste0("temperature_", pressure)]]
  unit = unique(terra::units(temp))
  stopifnot(length(unit) == 1, unit %in% c("C", "K"))
  temp = terra::crop(temp, terrain)
  stopifnot(terra::compareGeom(temp, terrain))
  kelvin = apply(terra::values(temp), 2, median, na.rm = TRUE) +
    if (unit == "C") 273.15 else 0
  heights = apply(
    terra::values(weather[[paste0("height_", pressure)]]),
    2,
    median,
    na.rm = TRUE
  )
  ascending = seq_along(kelvin) <= which.min(kelvin) &
    !duplicated(cummin(kelvin))
  estimate_top = function(bt) {
    h = approx(kelvin[ascending], heights[ascending], xout = bt, rule = 2)$y
    pmin(max(altitude), pmax(dz, h))
  }

  # Sample the GOES fixed grid at cloud height. Higher clouds appear farther
  # from the satellite subpoint. Two height updates approximate this parallax.
  # NOAA GOES-R PUG vol. 3, ABI fixed-grid navigation (east-positive X scan).
  ll = terra::crds(terra::project(
    terra::as.points(fine, values = FALSE),
    "EPSG:4326"
  )) *
    pi /
    180
  scan_xy = goes16_scan_navigation(ll)
  zero_xy = scan_xy(0)
  check = unique(round(seq(1, nrow(ll), length.out = 9)))
  known = terra::vect(ll[check, , drop = FALSE] * 180 / pi, crs = "EPSG:4326")
  stopifnot(
    max(abs(
      terra::crds(terra::project(known, terra::crs(goes$bt))) - zero_xy[check, ]
    )) <
      2
  )
  xy = zero_xy
  for (iteration in 1:2) {
    bt = terra::extract(goes$bt, xy, method = "bilinear")[[1]]
    top = estimate_top(bt)
    clear = terra::extract(goes$clear, xy)[[1]] == 1
    top[which(clear)] = 0
    xy = scan_xy(ifelse(is.finite(top), top, 0))
  }
  sat_tau = terra::extract(goes$tau, xy)[[1]]
  ground = terra::values(
    terra::resample(terrain, fine, method = "bilinear"),
    mat = FALSE
  )
  # Assign positive, satellite-supported residual extinction to a nominal
  # layer beneath the estimated top. A partially filled voxel receives
  # its share by vertical overlap. Quality gaps retain the aligned HRRR profile.
  bottom = pmax(0, ground, top - layer_depth_m)
  thickness = top - bottom
  valid = is.finite(sat_tau) &
    (sat_tau == 0 | (is.finite(thickness) & thickness > 0))
  goal = model_tau
  goal[valid] = (1 - satellite_weight) *
    model_tau[valid] +
    satellite_weight * sat_tau[valid]
  retain = rep(1, length(goal))
  thinner = model_tau > goal
  retain[thinner] = goal[thinner] / model_tau[thinner]
  excess = pmax(0, goal - model_tau)
  add = valid & excess > 0
  fused = aligned
  check_tau = numeric(length(goal))
  for (k in seq_along(altitude)) {
    q = as.vector(aligned[, k, ]) * retain
    overlap = pmax(
      0,
      pmin(top[add], altitude[k] + dz / 2) -
        pmax(bottom[add], altitude[k] - dz / 2)
    )
    q[add] = q[add] + excess[add] * overlap / (thickness[add] * tau_per_voxel)
    fused[, k, ] = q
    check_tau = check_tau + tau_per_voxel * q
  }
  stopifnot(
    all(is.finite(fused)),
    min(fused) >= 0,
    max(abs(check_tau - goal)) < 1e-6
  )

  # The reference shows the actual satellite viewing geometry in the same map
  # frame. Only the volume needs the height-dependent parallax correction.
  frame = terra::rast(
    terra::ext(center[1] + c(-187500, 187500), center[2] + c(-125000, 125000)),
    ncols = 720,
    nrows = 480,
    crs = terra::crs(terrain)
  )
  reference = dorian_visible_reference(goes$display_red, frame)
  in_frame = terra::cells(fine, terra::ext(frame))
  message(sprintf(
    "GOES update covers %.1f%% of the frame; %.1f%% clear. Maximum column optical-depth error %.2g.",
    100 * mean(valid[in_frame]),
    100 * mean(sat_tau[in_frame] == 0, na.rm = TRUE),
    max(abs(check_tau - goal))
  ))
  list("aligned-hrrr" = aligned, "hrrr-goes" = fused, reference = reference)
}

#' @param ll Two-column matrix of geodetic longitude and latitude in radians.
#' @return A function mapping height in metres to GOES-16 fixed-grid x and y in metres.
#' @keywords internal
goes16_scan_navigation = function(ll) {
  # NOAA ABI fixed-grid navigation for the GOES-East slot at 75 degrees west.
  lat = ll[, 2]
  lon = ll[, 1] + 75 * pi / 180
  a = 6378137
  b = 6356752.31414
  h_sat = 35786023
  e2 = 1 - (b / a)^2
  normal_radius = a / sqrt(1 - e2 * sin(lat)^2)
  east = cos(lat) * sin(lon)
  toward_satellite = cos(lat) * cos(lon)
  up = sin(lat)
  function(h) {
    dx = h_sat + a - (normal_radius + h) * toward_satellite
    y = (normal_radius + h) * east
    z = (normal_radius * (1 - e2) + h) * up
    h_sat * cbind(atan2(y, sqrt(dx^2 + z^2)), atan2(z, dx))
  }
}

#' @param cache Directory for source downloads.
#' @param terrain HRRR template used to select a window from the GOES fixed grid.
#' @return Quality-filtered red reflectance, infrared temperature, clear-sky flag and downscaled optical depth.
#' @keywords internal
read_dorian_goes = function(cache, terrain) {
  names_nc = c(
    red = "OR_ABI-L2-CMIPC-M6C02_G16_s20192441801159_e20192441803532_c20192441804060.nc",
    ir = "OR_ABI-L2-CMIPC-M6C13_G16_s20192441801159_e20192441803544_c20192441804020.nc",
    optical = "OR_ABI-L2-CODC-M6_G16_s20192441801159_e20192441803532_c20192441805502.nc",
    mask = "OR_ABI-L2-ACMC-M6_G16_s20192441801159_e20192441803532_c20192441804370.nc"
  )
  bytes = c(red = 80427729, ir = 4769115, optical = 4624744, mask = 433641)
  directory = file.path(cache, "dorian-goes16")
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  files = setNames(file.path(directory, names_nc), names(names_nc))
  for (id in names(files)) {
    if (!file.exists(files[id]) || file.size(files[id]) != bytes[id]) {
      product = sub("^OR_(ABI-L2-[A-Z]+)-.*", "\\1", names_nc[id])
      url = paste(
        "https://noaa-goes16.s3.amazonaws.com",
        product,
        "2019/244/18",
        names_nc[id],
        sep = "/"
      )
      download.file(url, files[id], mode = "wb", quiet = TRUE)
    }
    stopifnot(file.size(files[id]) == bytes[id])
  }
  # sds() preserves the ABI scan-angle georeference. Crop on the 2 km grid
  # first so the four-by-four visible subpixels remain aligned with each COD.
  cod_file = terra::sds(files["optical"])
  cod = cod_file["COD"]
  window = terra::ext(terra::project(
    terra::as.polygons(terra::ext(terrain), crs = terra::crs(terrain)),
    terra::crs(cod)
  )) +
    35000
  cod = terra::crop(cod, window, snap = "out")
  window = terra::ext(cod)
  clear = !read_gallery_goes_cloud_mask(files["mask"], window)
  # COD DQF 0 encodes both daytime and good retrieval. A good clear-sky mask
  # explicitly supplies zero. Missing/degraded cloudy retrievals stay missing.
  good_cod = terra::crop(cod_file["DQF"], window) == 0
  tau = terra::ifel(clear, 0, terra::ifel(good_cod & !is.na(clear), cod, NA))
  ir_file = terra::sds(files["ir"])
  bt = terra::ifel(
    terra::crop(ir_file["DQF"], window) == 0,
    terra::crop(ir_file["CMI"], window),
    NA
  )
  red_file = terra::sds(files["red"])
  red_dqf = terra::crop(red_file["DQF"], window)
  red_raw = terra::crop(red_file["CMI"], window)
  red = terra::ifel(red_dqf == 0, red_raw, NA)
  # Retain finite out-of-range radiances for the display only. Most occur on
  # bright eyewall tops; masking them would draw black holes in a white cloud.
  display_red = terra::ifel(red_dqf <= 2, red_raw, NA)
  parent = terra::aggregate(red, fact = 4, fun = "mean", na.rm = TRUE)
  stopifnot(
    all(abs(terra::res(red) - 501) < 1),
    all(abs(terra::res(cod) - 2004) < 1),
    terra::compareGeom(parent, cod)
  )
  # Split each 2 km retrieval among its 0.5 km subpixels by relative red
  # reflectance. Bound the influence of texture and preserve the parent mean.
  contrast = (red /
    terra::clamp(terra::disagg(parent, fact = 4), lower = 0.02))^2
  weight = terra::ifel(
    is.na(contrast),
    1,
    terra::clamp(contrast, lower = 0.15, upper = 4)
  )
  weight = weight /
    terra::disagg(terra::aggregate(weight, fact = 4, fun = "mean"), fact = 4)
  tau_fine = terra::disagg(tau, fact = 4) * weight
  recovered = terra::aggregate(tau_fine, fact = 4, fun = "mean")
  stopifnot(
    terra::global(abs(recovered - tau), "max", na.rm = TRUE)[1, 1] < 1e-4
  )
  list(
    red = red,
    display_red = display_red,
    bt = bt,
    clear = clear,
    tau = tau_fine
  )
}

#' @param red GOES red-band reflectance with missing data masked.
#' @param frame Grid matching the overhead camera.
#' @return A display-only grayscale matrix.
#' @keywords internal
dorian_visible_reference = function(red, frame) {
  linear = as.matrix(
    terra::project(red, frame, method = "bilinear"),
    wide = TRUE
  )
  stopifnot(all(is.finite(linear)))
  sqrt(pmin(pmax(linear, 0), 1))
}

#' @param fusion Aligned model and fused density arrays.
#' @param terrain Raster defining the model footprint.
#' @param fix_xy NHC eye fix in projected metres.
#' @param altitude Vertical cell centers in metres.
#' @param filename Output PNG.
#' @keywords internal
draw_dorian_fusion_section = function(
  fusion,
  terrain,
  fix_xy,
  altitude,
  filename
) {
  model = fusion[["aligned-hrrr"]]
  dx = (terra::xmax(terrain) - terra::xmin(terrain)) / dim(model)[1]
  dy = (terra::ymax(terrain) - terra::ymin(terrain)) / dim(model)[3]
  distance_km = (terra::xmin(terrain) +
    (seq_len(dim(model)[1]) - 0.5) * dx -
    fix_xy[1]) /
    1000
  row = floor((terra::ymax(terrain) - fix_xy[2]) / dy) + 1L
  x = which(abs(distance_km) <= 140)
  sections = lapply(fusion[c("aligned-hrrr", "hrrr-goes")], function(field) {
    8 * field[x, , row]
  })
  breaks = c(0, 0.01, 0.1, 1, 4, 16, max(17, max(unlist(sections))) + 1)
  colors = c("#F4F6F5", "#D6E8E5", "#9CCDCB", "#54A1A8", "#28788A", "#174A63")
  ragg::agg_png(
    filename,
    width = 1280,
    height = 730,
    res = 115,
    background = "white"
  )
  on.exit(grDevices::dev.off())
  layout(matrix(1:3), heights = c(1, 1.12, 0.20))
  par(
    oma = c(0.8, 0.5, 5, 1),
    las = 1,
    family = "sans",
    fg = "#364F59",
    col.axis = "#364F59",
    col.lab = "#18303C",
    mgp = c(2.3, 0.7, 0)
  )
  for (i in seq_along(sections)) {
    par(mar = c(if (i == 2) 3.3 else 0.8, 4.2, 2.1, 0.9))
    image(
      distance_km[x],
      altitude / 1000,
      sections[[i]],
      breaks = breaks,
      col = colors,
      useRaster = TRUE,
      axes = FALSE,
      xlab = "",
      ylab = "",
      xaxs = "i",
      yaxs = "i"
    )
    axis(2, at = seq(0, 18, 3), lwd = 0, lwd.ticks = 1)
    mtext("km ASL", side = 2, line = 2.5, las = 0)
    abline(v = 0, lty = 3, col = "#66848B")
    mtext(
      c("HRRR alone", "HRRR + GOES")[i],
      side = 3,
      adj = 0,
      line = 0.6,
      font = 2
    )
    if (i == 2) {
      axis(1, at = seq(-120, 120, 40), lwd = 0, lwd.ticks = 1)
      mtext(
        "West–east distance from the reported eye (km)",
        side = 1,
        line = 2.1
      )
    }
  }
  par(mar = c(0, 0, 0, 0))
  plot.new()
  legend(
    "center",
    c("<0.01", "0.01–0.1", "0.1–1", "1–4", "4–16", ">16"),
    title = "Render optical depth per vertical kilometre",
    fill = colors,
    horiz = TRUE,
    bty = "n",
    border = NA,
    cex = 0.90
  )
  mtext(
    "Where the satellite adds cloud",
    side = 3,
    outer = TRUE,
    line = 2.6,
    adj = 0.04,
    cex = 1.65,
    font = 2
  )
  mtext(
    "A 280 km section through Dorian’s eye · Same slice and color scale · Added cloud follows the estimated cloud top",
    side = 3,
    outer = TRUE,
    line = 0.7,
    adj = 0.04,
    cex = 0.93
  )
}
