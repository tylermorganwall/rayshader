# Weather inputs for the gallery. One HRRR analysis supplies every scene's
# terrain, water mask, and model fields. The satellite scene uses a GOES scan.

#' @param grid Horizontal analysis grid.
#' @param red Visible red reflectance at each cell.
#' @param ir Infrared brightness temperature in kelvin at each cell.
#' @param cutoff Minimum red reflectance, either one number or a threshold for each cell.
#' @param min_kelvin Minimum brightness temperature in kelvin.
#' @param min_cells Minimum number of connected analysis cells.
#' @return Integer patch IDs by cell, with missing values outside accepted footprints.
#' @keywords internal
detect_gallery_puffs = function(grid, red, ir, cutoff, min_kelvin, min_cells) {
  selected = red > cutoff & ir >= min_kelvin
  labels = terra::values(
    terra::patches(
      terra::setValues(terra::rast(grid), ifelse(selected, 1, NA)),
      directions = 8
    ),
    mat = FALSE
  )
  counts = table(labels)
  labels[
    !is.na(labels) & !labels %in% as.numeric(names(counts[counts >= min_cells]))
  ] = NA
  labels
}

#' @param brightness Red reflectance on the footprint grid.
#' @param onset Scene or per-cell red threshold.
#' @param detected Logical footprint on the horizontal comparison grid.
#' @param sample_grid Horizontal footprint grid.
#' @param fine Horizontal rendering grid in projected metres.
#' @param base Cloud base in metres, one value or one for each rendering column.
#' @param billows Whether to vary thickness with the gallery's fixed Perlin fields.
#' @return Target render optical depth and cumulative fraction below a given altitude.
#' @keywords internal
gallery_puff_layer = function(
  brightness,
  onset,
  detected,
  sample_grid,
  fine,
  base,
  billows
) {
  strength = pmin(1, pmax(0, (brightness - onset) / .22))
  strength[!detected | !is.finite(strength)] = 0
  strength = terra::resample(
    terra::setValues(terra::rast(sample_grid), strength),
    fine,
    method = "bilinear"
  )
  # Round the sampling-grid corners at the scale of a visible-band pixel.
  # Keep the original unfiltered connected components for every reported size.
  d = (-5:5) * terra::res(fine)[1]
  kernel = exp(-outer(d^2, d^2, "+") / (2 * 300^2))
  strength = terra::values(
    terra::focal(
      strength,
      w = kernel / sum(kernel),
      fun = "sum",
      fillvalue = 0
    ),
    mat = FALSE
  )
  depth = 1100 * sqrt(strength)
  list(
    tau = 14 * strength^1.15,
    fraction_below = gallery_puff_profile(depth, fine, base, billows)
  )
}

#' @param depth Nominal thickness in metres per rendering column.
#' @param fine Projected horizontal rendering grid in metres.
#' @param base Cloud base in metres, scalar or one per column.
#' @param billows Whether to vary nominal thickness with the fixed Perlin fields.
#' @return A function giving the cumulative fraction of each column below a height.
#' @keywords internal
gallery_puff_profile = function(depth, fine, base, billows) {
  if (billows) {
    depth = depth * gallery_billow_multiplier(fine)
  }
  # F(u) is the integral of a tapered vertical density 6u(1-u), for normalized
  # height u in [0,1]. Each voxel gets its exact share of the column even when
  # the assigned puff is shallower than one voxel.
  fraction_below = function(height) {
    u = pmin(1, pmax(0, (height - base) / pmax(depth, 1e-8)))
    u^2 * (3 - 2 * u)
  }
  fraction_below
}

#' @param fine Projected horizontal rendering grid in metres.
#' @return Fixed-seed multiplier for the original two-scale cloud-top relief.
#' @keywords internal
gallery_billow_multiplier = function(fine) {
  # Illustrative unresolved relief. Vary height at two scales inside the
  # existing footprints. Per-column optical depth is identical in both views.
  coord = terra::xyFromCell(fine, seq_len(terra::ncell(fine)))
  broad = ambient::gen_perlin(
    coord[, 1],
    coord[, 2],
    frequency = 1 / 1250,
    seed = 73
  )
  small = ambient::gen_perlin(
    coord[, 1],
    coord[, 2],
    frequency = 1 / 480,
    seed = 37
  )
  relief = pmin(.8, pmax(-.8, 1.5 * broad + .8 * small))
  1 + .8 * relief
}

#' @param file Path to a GOES-R ABI Clear Sky Mask NetCDF (ACM product).
#' @param window Default `NULL`. Optional extent in the satellite fixed-grid projection.
#' @return A native-grid logical SpatRaster. TRUE includes cloudy and probably cloudy. Missing or non-good data are NA.
#' @keywords internal
read_gallery_goes_cloud_mask = function(file, window = NULL) {
  ds = terra::sds(file)
  classification = ds["BCM"]
  if (!is.null(window)) {
    classification = terra::crop(classification, window)
  }
  quality = terra::crop(ds["DQF"], classification)
  terra::ifel(quality == 0, classification == 1, NA)
}

#' @param file Path to a NASA HLS v2 Fmask QA GeoTIFF.
#' @param window Default `NULL`. Optional extent in the tile projection.
#' @return A native-grid logical SpatRaster. TRUE indicates the cloud bit. Fill is NA.
#' @keywords internal
read_gallery_hls_cloud_mask = function(file, window = NULL) {
  qa = terra::rast(file)
  if (!is.null(window)) {
    qa = terra::crop(qa, window)
  }
  # Bit 1 indicates cloud. Shadow, snow and the adjacent-pixel buffer have
  # separate bits. Remove fill before decoding since 255 has every bit set.
  terra::ifel(qa == 255, NA, (floor(qa / 2) %% 2) == 1)
}

#' @param cache_dir Directory for downloaded NOAA files.
#' @param levels Pressure levels in hPa.
#' @param low_cover Default `FALSE`. Include the two-dimensional low cloud cover field.
#' @param cycle Default `"20240601-18"`. UTC analysis in YYYYMMDD-HH format.
#' @param temperature_levels Default `numeric()`. Additional pressure levels in hPa for air temperature.
#' @return A SpatRaster with one named band per field and level.
#' @keywords internal
read_gallery_hrrr = function(
  cache_dir,
  levels,
  low_cover = FALSE,
  cycle = "20240601-18",
  temperature_levels = numeric()
) {
  stopifnot(length(cycle) == 1L, grepl("^[0-9]{8}-([01][0-9]|2[0-3])$", cycle))
  # Keep the original gallery cache usable. Record numbers repeat across runs.
  if (cycle != "20240601-18") {
    cache_dir = file.path(cache_dir, cycle)
  }
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  filename = sprintf("hrrr.t%sz.wrfprsf00.grib2", substr(cycle, 10, 11))
  url = paste0(
    "https://noaa-hrrr-bdp-pds.s3.amazonaws.com/hrrr.",
    substr(cycle, 1, 8),
    "/conus/",
    filename
  )
  index_file = file.path(cache_dir, paste0(filename, ".idx"))
  if (!file.exists(index_file)) {
    download.file(paste0(url, ".idx"), index_file, mode = "wb", quiet = TRUE)
  }
  index = read.delim(index_file, sep = ":", header = FALSE)
  keys = paste(index$V4, index$V5)
  liquid_name = if ("CLMR 1000 mb" %in% keys) "CLMR" else "CLWMR"
  requested = c(terrain = "HGT surface", land = "LAND surface")
  if (low_cover) {
    requested["low_cover"] = "LCDC low cloud layer"
  }
  if (length(levels)) {
    variables = c(height = "HGT", liquid = liquid_name, ice = "CIMIXR")
    for (variable in names(variables)) {
      requested[paste0(variable, "_", levels)] = paste(
        variables[[variable]],
        levels,
        "mb"
      )
    }
  }
  if (length(temperature_levels)) {
    requested[paste0("temperature_", temperature_levels)] = paste(
      "TMP",
      temperature_levels,
      "mb"
    )
  }
  records = match(requested, keys)
  if (anyNA(records)) {
    stop(
      "Missing HRRR records: ",
      paste(requested[is.na(records)], collapse = ", ")
    )
  }
  paths = file.path(cache_dir, paste0(records, ".grib2"))
  for (i in seq_along(records)) {
    first = index$V2[records[i]]
    last = index$V2[records[i] + 1L] - 1
    bytes = last - first + 1
    if (file.exists(paths[i]) && file.size(paths[i]) == bytes) {
      next
    }
    response = curl::curl_fetch_memory(
      url,
      curl::new_handle(range = sprintf("%.0f-%.0f", first, last))
    )
    stopifnot(response$status_code == 206, length(response$content) == bytes)
    writeBin(response$content, paths[i])
  }
  weather = terra::rast(paths)
  names(weather) = names(requested)
  weather
}

#' @param cache_dir Directory for downloaded NOAA files.
#' @return Path to the GOES-16 CONUS cloud-top height NetCDF.
#' @keywords internal
download_gallery_goes = function(cache_dir) {
  name = "OR_ABI-L2-ACHAC-M6_G16_s20241531801153_e20241531803526_c20241531806509.nc"
  path = file.path(cache_dir, name)
  if (!file.exists(path) || file.size(path) != 285649) {
    download.file(
      paste0(
        "https://noaa-goes16.s3.amazonaws.com/ABI-L2-ACHAC/2024/153/18/",
        name
      ),
      path,
      mode = "wb",
      quiet = TRUE
    )
  }
  path
}

#' @param weather HRRR bands cropped to the scene.
#' @param levels Pressure levels in hPa, ordered from the ground upward.
#' @param altitude Vertical cell centers in metres above sea level.
#' @return A cell-by-altitude matrix of liquid plus ice mixing ratio in g/kg.
#' @keywords internal
interpolate_cloud_profiles = function(weather, levels, altitude) {
  h = terra::values(weather[[paste0("height_", levels)]])
  q = 1000 *
    (terra::values(weather[[paste0("liquid_", levels)]]) +
      terra::values(weather[[paste0("ice_", levels)]]))
  ground = as.vector(terra::values(weather[["terrain"]]))
  q[h < ground] = NA_real_
  profiles = matrix(0, nrow(h), length(altitude))
  for (i in seq_len(nrow(h))) {
    if (
      !is.finite(ground[i]) ||
        any(!is.finite(h[i, ])) ||
        sum(is.finite(q[i, ])) < 2L
    ) {
      next
    }
    # Missing endpoints leave gaps transparent. Never extend a pressure
    # profile below its lowest sample or above its highest sample.
    qi = approx(h[i, ], q[i, ], xout = altitude, na.rm = FALSE)$y
    valid = is.finite(qi) & altitude >= ground[i]
    profiles[i, valid] = pmax(0, qi[valid])
  }
  profiles
}

#' @param base Bottom of the layer per horizontal cell, in metres above sea level.
#' @param top Top of the layer, in the same units.
#' @param density Density assigned inside the layer.
#' @param ground Terrain elevations in metres above sea level.
#' @param altitude Regularly spaced vertical cell centers in metres above sea level.
#' @return A cell-by-altitude matrix weighted by the fraction of each cell in the layer.
#' @keywords internal
fill_cloud_layer = function(base, top, density, ground, altitude) {
  dz = altitude[2] - altitude[1]
  base = pmax(base, ground)
  profiles = matrix(0, length(ground), length(altitude))
  for (k in seq_along(altitude)) {
    overlap = pmin(top, altitude[k] + dz / 2) - pmax(base, altitude[k] - dz / 2)
    valid = is.finite(overlap) &
      overlap > 0 &
      is.finite(density) &
      altitude[k] >= ground
    profiles[valid, k] = pmax(0, density[valid]) * overlap[valid] / dz
  }
  profiles
}
