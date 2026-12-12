#' @param datetime Requested observation time.
#' @param heightmap Terrain matrix oriented west to east by north to south.
#' @param zscale Effective elevation units per scene unit.
#' @param start_altitude Nominal base above terrain in metres.
#' @param end_altitude Nominal top above terrain in metres.
#' @param layers Number of vertical density slices.
#' @param seed Billow noise seed.
#' @param clear_clouds Replace existing floating layers after a successful lookup.
#' @param cloud_source Additional georeferenced cloud raster or path, or NULL.
#' @param cloud_source_type Interpretation of the additional raster.
#' @param billow_texture Cloud-top distribution preset or estimated texture map.
#' @return Provenance of the selected GOES observation.
#' @keywords internal
#' @noRd
render_goes_clouds = function(
  datetime,
  heightmap,
  zscale,
  start_altitude,
  end_altitude,
  layers,
  seed,
  clear_clouds,
  cloud_source,
  cloud_source_type,
  billow_texture
) {
  instant = goes_datetime(datetime)
  info = get_scene_metadata()
  crs = raster_overlay_terra_crs(info$crs)
  if (
    is.null(info$extent) ||
      is.null(crs) ||
      !nzchar(crs) ||
      !identical(
        as.integer(dim(heightmap)),
        as.integer(info$heightmap_dimensions)
      )
  ) {
    stop(
      "GOES clouds need the active terrain's extent, CRS and dimensions. Use plot_3d() with a georeferenced raster.",
      call. = FALSE
    )
  }
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed)) {
    stop("Supply one finite cloud seed.", call. = FALSE)
  }
  if (layers < 1 || layers != floor(layers) || layers >= .Machine$integer.max) {
    stop("GOES layers must be a positive integer.", call. = FALSE)
  }
  if (!is.null(cloud_source)) {
    if (
      !is_spatial_heightmap_input(cloud_source) ||
        (is.character(cloud_source) && length(cloud_source) != 1L)
    ) {
      stop(
        "Supply a single georeferenced raster or file path for `cloud_source`.",
        call. = FALSE
      )
    }
    if (is.character(cloud_source)) {
      cloud_source = terra::rast(cloud_source, guessCRS = FALSE)
    } else if (!inherits(cloud_source, "SpatRaster")) {
      cloud_source = terra::rast(cloud_source)
    }
    if (
      terra::nlyr(cloud_source) != 1L ||
        !nzchar(terra::crs(cloud_source)) ||
        !terra::hasValues(cloud_source)
    ) {
      stop(
        "`cloud_source` must have one band with values and a CRS.",
        call. = FALSE
      )
    }
  }
  grid = goes_scene_grid(info, crs, heightmap, zscale, cloud_source)
  texture = cloud_billow_on_grid(billow_texture, grid$template)
  detail = NULL
  if (!is.null(cloud_source)) {
    detail = goes_cloud_source_cover(
      cloud_source,
      cloud_source_type,
      grid$template
    )
    if (!any(detail$observed_area > 0 & is.finite(grid$ground))) {
      stop(
        "`cloud_source` has no valid coverage on the active terrain.",
        call. = FALSE
      )
    }
  }
  # Rank the operational longitudes by satellite viewing angle. The horizon
  # satisfies cos(central angle) = Earth radius / orbital radius.
  platforms = if (instant >= as.POSIXct("2025-04-07 15:10:00", tz = "UTC")) {
    19L
  } else {
    16L
  }
  slots = -75.2
  if (instant >= as.POSIXct("2019-02-12 18:00:00", tz = "UTC")) {
    platforms = c(
      platforms,
      if (instant >= as.POSIXct("2023-01-04 18:00:00", tz = "UTC")) 18L else 17L
    )
    slots = c(slots, -137)
  }
  angles = lapply(slots, function(lon) {
    ll = grid$ll[is.finite(grid$ground), , drop = FALSE]
    cospi(ll[, 2] / 180) * cospi((ll[, 1] - lon) / 180)
  })
  visible = vapply(
    angles,
    function(x) mean(x > .1513, na.rm = TRUE),
    numeric(1)
  )
  view = vapply(angles, mean, numeric(1), na.rm = TRUE)
  best = order(-visible, -view)[1]
  if (!is.finite(visible[best]) || visible[best] == 0) {
    stop(
      "This map is outside the operational GOES ABI field of view at the requested time.",
      call. = FALSE
    )
  }
  cache = getOption(
    "rayshader.goes_cache",
    file.path(tools::R_user_dir("rayshader", "cache"), "goes")
  )
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  platform = platforms[best]
  scans = do.call(
    rbind,
    lapply(
      c("ABI-L2-ACMC", "ABI-L2-ACMF"),
      goes_nearest_scan,
      instant = instant,
      platform = platform,
      cache = cache
    )
  )
  if (is.null(scans) || !nrow(scans)) {
    stop(
      "No GOES ABI cloud mask is archived for this satellite.",
      call. = FALSE
    )
  }
  scans = scans[
    order(
      abs(as.numeric(scans$midpoint) - as.numeric(instant)),
      scans$midpoint,
      scans$product
    ),
    ,
    drop = FALSE
  ]
  for (i in seq_len(nrow(scans))) {
    scan = scans[i, , drop = FALSE]
    path = goes_download_scan(scan, cache)
    observed = goes_abi_read(goes_cloud_footprint(
      path,
      grid,
      mean(c(start_altitude, end_altitude))
    ))
    if (
      !is.null(observed) && (any(is.finite(observed$cover)) || !is.null(detail))
    ) {
      break
    }
  }
  if (
    is.null(observed) || (is.null(detail) && !any(is.finite(observed$cover)))
  ) {
    stop(
      "The selected GOES scans have no usable coverage for this map.",
      call. = FALSE
    )
  }
  footprint = observed$cover
  if (!is.null(detail)) {
    # Each source contributes its covered area once. Where GOES is missing,
    # only the measured fine-scale area contributes density.
    use = which(detail$observed_area > 0 & is.finite(grid$ground))
    background = footprint[use]
    background[is.na(background)] = 0
    footprint[use] = detail$cloud_area[use] +
      (1 - detail$observed_area[use]) * background
    observed$cover = footprint
  }
  opacity = goes_scan_optical_depth(scan, platform, cache, observed)
  cloud = goes_cloud_volume(
    footprint,
    grid,
    start_altitude,
    end_altitude,
    zscale,
    layers,
    seed,
    opacity$tau,
    texture
  )
  # Stage the new objects before removing anything from the current scene.
  old = rgl::ids3d(tags = TRUE)
  old_ids = old$id[old$tag %in% c("floating_overlay", "floating_overlay_tris")]
  volumes = get_scene_context_value("goes_cloud_volumes", list())
  volumes = Filter(function(v) all(v$ids %in% old_ids), volumes)
  if (!is.null(cloud)) {
    cloud$ids = draw_goes_cloud_preview(cloud)
  }
  if (clear_clouds) {
    if (length(old_ids)) {
      rgl::pop3d(id = old_ids)
    }
    volumes = list()
    clear_scene_zaxis_data("cloud")
  }
  if (!is.null(cloud)) {
    volumes = c(volumes, list(cloud))
    cache_altitude_zaxis_data(
      source = "cloud",
      altitude = cloud$altitude,
      scene_altitude = cloud$altitude,
      label = "cloud"
    )
  }
  assign("goes_cloud_volumes", volumes, envir = ray_cache_scene_envir)
  cache_scene_cache(NULL)
  result = list(
    requested = instant,
    satellite = paste0("GOES-", platform),
    product = scan$product,
    start = scan$start,
    end = scan$end,
    midpoint = scan$midpoint,
    url = scan$url,
    file = path,
    optical_depth_file = opacity$file,
    measured_opacity_fraction = opacity$fraction,
    valid_fraction = mean(is.finite(footprint)),
    cloud_fraction = mean(footprint, na.rm = TRUE)
  )
  if (!is.null(detail)) {
    files = terra::sources(cloud_source)
    result$cloud_source = list(
      type = cloud_source_type,
      files = files[nzchar(files)],
      coverage_fraction = mean(detail$observed_area[is.finite(grid$ground)])
    )
  }
  result$billow_texture = if (is.matrix(texture)) "measured" else texture
  result
}

#' @param datetime One POSIX time or ISO-8601 string with an optional numeric offset.
#' @return A single UTC POSIXct instant in the operational ABI era.
#' @keywords internal
#' @noRd
goes_datetime = function(datetime) {
  error = "Supply one valid datetime as POSIXt or YYYY-MM-DD HH:MM[:SS] with optional Z or UTC offset."
  if (length(datetime) != 1L || is.na(datetime)) {
    stop(error, call. = FALSE)
  }
  if (inherits(datetime, "POSIXt")) {
    value = as.POSIXct(datetime)
  } else {
    pattern = "^([0-9]{4}-[0-9]{2}-[0-9]{2})[T ]([0-9]{2}:[0-9]{2})(:[0-9]{2}([.][0-9]+)?)?(Z|[+-][0-9]{2}:?[0-9]{2})?$"
    if (!is.character(datetime) || !grepl(pattern, datetime)) {
      stop(error, call. = FALSE)
    }
    parts = regmatches(datetime, regexec(pattern, datetime))[[1]]
    wall = paste(
      parts[2],
      paste0(parts[3], if (nzchar(parts[4])) parts[4] else ":00")
    )
    value = as.POSIXct(strptime(wall, "%Y-%m-%d %H:%M:%OS", tz = "UTC"))
    if (
      is.na(value) ||
        format(value, "%Y-%m-%d %H:%M:%S", tz = "UTC") != substr(wall, 1, 19)
    ) {
      stop(error, call. = FALSE)
    }
    offset = gsub(":", "", parts[6], fixed = TRUE)
    if (nzchar(offset) && offset != "Z") {
      h = as.integer(substr(offset, 2, 3))
      m = as.integer(substr(offset, 4, 5))
      if (h > 23L || m > 59L) {
        stop(error, call. = FALSE)
      }
      value = value -
        (if (startsWith(offset, "-")) -1 else 1) * (h * 3600 + m * 60)
    }
  }
  if (!is.finite(as.numeric(value))) {
    stop(error, call. = FALSE)
  }
  attr(value, "tzone") = "UTC"
  if (value < as.POSIXct("2017-12-18", tz = "UTC") || value > Sys.time()) {
    stop(
      "Requested datetime is outside the operational GOES ABI archive (December 2017 to the present).",
      call. = FALSE
    )
  }
  value
}

#' @param info Active map metadata.
#' @param crs Scene CRS readable by terra.
#' @param heightmap Terrain matrix with scene dimensions.
#' @param zscale Effective elevation units per scene unit.
#' @param cloud_source Optional raster whose pixel spacing can refine the grid.
#' @return Render cell locations, geographic and local metric coordinates, terrain and scene bounds.
#' @keywords internal
#' @noRd
goes_scene_grid = function(info, crs, heightmap, zscale, cloud_source) {
  e = info$extent
  bounds = terra::ext(unname(e[c("xmin", "xmax", "ymin", "ymax")]))
  center = matrix(c(mean(e[1:2]), mean(e[3:4])), 1)
  ll0 = terra::project(center, crs, "EPSG:4326")
  if (!all(is.finite(ll0))) {
    stop("Cannot locate the map in geographic coordinates.", call. = FALSE)
  }
  local_crs = sprintf(
    "+proj=aeqd +lat_0=%.12f +lon_0=%.12f +datum=WGS84 +units=m",
    ll0[2],
    ll0[1]
  )
  # Estimate physical grid spacing at map center. Cap the longest side so
  # a large DEM or continental extent does not allocate an unbounded volume.
  dx = diff(e[1:2]) / 1000
  dy = diff(e[3:4]) / 1000
  offsets = terra::project(
    rbind(center, center + c(dx, 0), center + c(0, dy)),
    crs,
    local_crs
  )
  spans = sqrt(rowSums(
    sweep(offsets[-1, , drop = FALSE], 2, offsets[1, ], "-")^2
  )) *
    1000
  if (any(!is.finite(spans)) || min(spans) <= 0) {
    stop("Cannot measure the map extent for GOES clouds.", call. = FALSE)
  }
  spacing = 125
  if (!is.null(cloud_source)) {
    source_crs = terra::crs(cloud_source)
    origin = terra::project(center, crs, source_crs)
    pixel = terra::res(cloud_source)
    neighbors = rbind(origin, origin + c(pixel[1], 0), origin + c(0, pixel[2]))
    local = terra::project(neighbors, source_crs, local_crs)
    pixel_metres = sqrt(rowSums(
      sweep(local[-1, , drop = FALSE], 2, local[1, ], "-")^2
    ))
    spacing = min(c(
      spacing,
      pixel_metres[is.finite(pixel_metres) & pixel_metres > 0]
    ))
  }
  n = pmax(
    2L,
    as.integer(ceiling(pmin(512, spans / max(spacing, max(spans) / 512))))
  )
  fine = terra::rast(bounds, ncols = n[1], nrows = n[2], crs = crs)
  xy = terra::xyFromCell(fine, seq_len(terra::ncell(fine)))
  ll = terra::project(xy, crs, "EPSG:4326")
  metres = terra::project(xy, crs, local_crs)
  terrain_grid = terra::rast(
    bounds,
    ncols = nrow(heightmap),
    nrows = ncol(heightmap),
    crs = crs
  )
  parent = terra::cellFromXY(terrain_grid, xy)
  source = if (isTRUE(attr(heightmap, "rayshader_curved_terrain"))) {
    get_scene_context_value("scene_source_heightmap", heightmap)
  } else {
    heightmap
  }
  # Bathymetric DEMs measure the seafloor. Place the nominal atmospheric
  # layer above sea level there, preserving the curved scene's vertical datum.
  surface = as.numeric(source)[parent]
  ground = as.numeric(scene_draping_heightmap(heightmap, zscale))[parent] +
    pmax(0, -surface)
  ground[!is.finite(as.numeric(heightmap)[parent])] = NA_real_
  if (is.data.frame(info$panel_info) && nrow(info$panel_info) == 1L) {
    panel = info$panel_info
    outside = xy[, 1] < panel$data_xmin |
      xy[, 1] > panel$data_xmax |
      xy[, 2] < panel$data_ymin |
      xy[, 2] > panel$data_ymax
    ground[outside] = NA_real_
  }
  if (!any(is.finite(ground))) {
    stop("The scene has no finite terrain in the cloud grid.", call. = FALSE)
  }
  list(
    template = fine,
    spacing_m = max(spans / n),
    nx = n[1],
    nz = n[2],
    ll = ll,
    metres = metres,
    local_crs = local_crs,
    source_ground = pmax(0, surface),
    ground = ground,
    width = unname(info$scene_dimensions[c("x", "z")])
  )
}

#' @param source Single-band cloud raster with a known CRS.
#' @param type Fractional cover or Sen2Cor SCL classification.
#' @param template Horizontal render grid in terrain coordinates.
#' @return Cloud-covered and observed proportions of each render cell in raster order.
#' @keywords internal
#' @noRd
goes_cloud_source_cover = function(source, type, template) {
  # Crop before classifying so a small map need only read its part of a tile.
  window = terra::ext(template)
  padded = terra::ext(terra::extend(template, 2))
  same_crs = terra::same.crs(template, source)
  if (!same_crs) {
    window = terra::project(window, terra::crs(template), terra::crs(source))
    padded = terra::project(padded, terra::crs(template), terra::crs(source))
  }
  # Include the neighboring pixels when transforming map bounds, which are
  # approximate for curved projections.
  overlap = terra::intersect(padded, terra::ext(source))
  if (is.null(overlap)) {
    stop("`cloud_source` does not overlap the active terrain.", call. = FALSE)
  }
  source = terra::crop(source, overlap, snap = "out")
  if (type == "sen2cor") {
    # Decode native numeric SCL codes before averaging. Text category labels
    # and interpolation of the categorical IDs would both be ambiguous.
    puff = c(NA, NA, 0, 0, 0, 0, 0, NA, 1, 1, 0, 0)
    mask = terra::classify(source, cbind(0:11, puff), others = NA)
  } else {
    invalid = terra::global(source < 0 | source > 1, "max", na.rm = TRUE)[[1]]
    if (isTRUE(invalid > 0)) {
      stop(
        "Fractional `cloud_source` values must be between 0 and 1. Use `cloud_source_type = \"sen2cor\"` for SCL codes.",
        call. = FALSE
      )
    }
    mask = source
  }
  # Warp two numeric bands together. A clear pixel contributes (0, 1), a
  # cloudy pixel (1, 1), and a missing pixel (0, 0). Include a zero border
  # at tile edges: GDAL otherwise averages just the overlapping source area.
  native = c(terra::ifel(is.na(mask), 0, mask), terra::ifel(is.na(mask), 0, 1))
  margin = abs(as.vector(padded) - as.vector(window))
  border = ceiling(
    c(max(margin[3:4]), max(margin[1:2])) / rev(terra::res(native))
  )
  native = terra::extend(native, border, fill = 0)
  aligned = if (same_crs) {
    terra::resample(native, template, method = "average")
  } else {
    terra::project(native, template, method = "average")
  }
  aligned = terra::values(aligned)
  aligned[is.na(aligned)] = 0
  observed_area = pmin(1, pmax(0, aligned[, 2]))
  cloud_area = pmin(observed_area, pmax(0, aligned[, 1]))
  list(cloud_area = cloud_area, observed_area = observed_area)
}

#' @param product ABI cloud mask sector.
#' @param instant Requested UTC time.
#' @param platform Operational satellite number.
#' @param cache Local archive cache directory.
#' @return The nearest observed scan for this sector, or NULL for an empty archive.
#' @keywords internal
#' @noRd
goes_nearest_scan = function(product, instant, platform, cache) {
  today = as.Date(instant, tz = "UTC")
  target = as.numeric(instant)
  best = NULL
  distance = Inf
  read_day = function(day) {
    prefix = paste0(product, "/", format(day, "%Y/%j"), "/")
    entries = goes_archive_listing(platform, prefix, FALSE, cache)
    keys = entries$key
    ok = grepl("_s[0-9]{14}_e[0-9]{14}_c[0-9]{14}[.]nc$", keys)
    if (!any(ok)) {
      return(NULL)
    }
    keys = keys[ok]
    parse_time = function(marker) {
      stamp = sub(paste0(".*_", marker, "([0-9]{14})_.*"), "\\1", keys)
      as.POSIXct(strptime(substr(stamp, 1, 13), "%Y%j%H%M%S", tz = "UTC")) +
        as.integer(substr(stamp, 14, 14)) / 10
    }
    start = parse_time("s")
    end = parse_time("e")
    mid = start + as.numeric(difftime(end, start, units = "secs")) / 2
    i = order(abs(as.numeric(mid) - target), mid, keys)[1L]
    data.frame(
      product = product,
      start = start[i],
      end = end[i],
      midpoint = mid[i],
      url = paste0(
        "https://noaa-goes",
        platform,
        ".s3.amazonaws.com/",
        keys[i]
      ),
      bytes = entries$bytes[ok][i]
    )
  }
  consider = function(day) {
    row = read_day(day)
    if (is.null(row)) {
      return()
    }
    delta = abs(as.numeric(row$midpoint) - target)
    if (
      delta < distance || (delta == distance && row$midpoint < best$midpoint)
    ) {
      best <<- row
      distance <<- delta
    }
  }
  # Keys are partitioned by scan start. Allow the final scan of the preceding
  # UTC day to finish after midnight, including the historical 15-minute mode.
  lower_bound = function(first, next_start) {
    pmax(
      0,
      as.numeric(first) * 86400 - target,
      target - as.numeric(next_start) * 86400 - 900
    )
  }
  consider(today)
  for (offset in c(-1, 1)) {
    day = today + offset
    if (lower_bound(day, day + 1) <= distance) consider(day)
  }
  if (
    distance <
      min(lower_bound(today - 2, today - 1), lower_bound(today + 2, today + 3))
  ) {
    return(best)
  }

  # During an outage find the nearest populated day from the actual directory
  # index instead of substituting a scheduled scan or stopping at a fixed age.
  years = goes_archive_listing(platform, paste0(product, "/"), TRUE, cache)$key
  years = as.integer(basename(sub("/$", "", years)))
  years = years[is.finite(years)]
  if (!length(years)) {
    return(best)
  }
  starts = as.Date(paste0(years, "-01-01"), format = "%Y-%m-%d")
  ends = as.Date(paste0(years + 1L, "-01-01"), format = "%Y-%m-%d")
  bounds = lower_bound(starts, ends)
  for (j in order(bounds)) {
    if (bounds[j] > distance) {
      break
    }
    dirs = goes_archive_listing(
      platform,
      paste0(product, "/", years[j], "/"),
      TRUE,
      cache
    )$key
    days = starts[j] + as.integer(basename(sub("/$", "", dirs))) - 1
    days = days[is.finite(days) & !days %in% (today + (-1:1))]
    limits = lower_bound(days, days + 1)
    for (k in order(limits)) {
      if (limits[k] > distance) {
        break
      }
      consider(days[k])
    }
  }
  best
}

#' @param platform Satellite number.
#' @param prefix Archive key prefix ending in a slash.
#' @param directories Request child directory names instead of objects.
#' @param cache Cache directory.
#' @return Data frame of keys and byte counts from an anonymous S3 listing.
#' @keywords internal
#' @noRd
goes_archive_listing = function(platform, prefix, directories, cache) {
  path = file.path(
    cache,
    paste0("G", platform),
    prefix,
    if (directories) "directories.rds" else "objects.rds"
  )
  # Completed day listings can be reused offline. Recheck open partitions
  # so a previous lookup cannot hide newly arrived scans.
  day = as.Date(sub("^[^/]+/", "", prefix), format = "%Y/%j/")
  immutable = !directories &&
    !is.na(day) &&
    day < as.Date(Sys.time(), tz = "UTC") - 1
  if (immutable && file.exists(path)) {
    saved = tryCatch(readRDS(path), error = function(e) NULL)
    if (is.data.frame(saved) && all(c("key", "bytes") %in% names(saved))) {
      return(saved)
    }
  }
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp = tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp))
  url = paste0(
    "https://noaa-goes",
    platform,
    ".s3.amazonaws.com/?list-type=2&prefix=",
    utils::URLencode(prefix, reserved = TRUE),
    if (directories) "&delimiter=%2F"
  )
  next_url = url
  pages = list()
  repeat {
    utils::download.file(next_url, tmp, mode = "wb", quiet = TRUE)
    xml = paste(readLines(tmp, warn = FALSE), collapse = "")
    if (!grepl("</ListBucketResult>", xml, fixed = TRUE)) {
      stop("Incomplete NOAA GOES archive listing.", call. = FALSE)
    }
    # NOAA object keys contain only ASCII filenames and paths. Scope the
    # prefix match to CommonPrefixes to exclude S3's echoed request prefix.
    tag = if (directories) "CommonPrefixes" else "Contents"
    blocks = regmatches(
      xml,
      gregexpr(paste0("<", tag, ">.*?</", tag, ">"), xml, perl = TRUE)
    )[[1]]
    keytag = if (directories) "Prefix" else "Key"
    keys = sub(
      paste0(".*<", keytag, ">([^<]*)</", keytag, ">.*"),
      "\\1",
      blocks
    )
    bytes = if (directories) {
      rep(NA_real_, length(keys))
    } else {
      as.numeric(sub(".*<Size>([0-9]+)</Size>.*", "\\1", blocks))
    }
    pages[[length(pages) + 1L]] = data.frame(key = keys, bytes = bytes)
    if (!grepl("<IsTruncated>true</IsTruncated>", xml, fixed = TRUE)) {
      break
    }
    token = sub(
      ".*<NextContinuationToken>([^<]+)</NextContinuationToken>.*",
      "\\1",
      xml
    )
    if (identical(token, xml)) {
      stop("Missing NOAA archive pagination token.", call. = FALSE)
    }
    next_url = paste0(
      url,
      "&continuation-token=",
      utils::URLencode(token, reserved = TRUE)
    )
  }
  result = do.call(rbind, pages)
  if (immutable) {
    saveRDS(result, tmp)
    if (!file.rename(tmp, path) && !file.exists(path)) {
      stop("Could not cache GOES listing.", call. = FALSE)
    }
  }
  result
}

#' @param scan Selected archive entry with URL and expected size.
#' @param cache Cache directory.
#' @return Path of the complete local NetCDF file.
#' @keywords internal
#' @noRd
goes_download_scan = function(scan, cache) {
  path = file.path(cache, basename(scan$url))
  if (file.exists(path) && file.size(path) == scan$bytes) {
    return(path)
  }
  tmp = tempfile(tmpdir = cache)
  on.exit(unlink(tmp))
  utils::download.file(scan$url, tmp, mode = "wb", quiet = TRUE)
  if (file.size(tmp) != scan$bytes) {
    stop("Incomplete GOES scan download.", call. = FALSE)
  }
  if (
    !file.rename(tmp, path) &&
      !(file.exists(path) && file.size(path) == scan$bytes)
  ) {
    stop("Could not save GOES scan in ", cache, call. = FALSE)
  }
  path
}

#' @param path Local ABI clear sky mask file.
#' @param grid Scene sampling grid.
#' @param agl Representative navigation height above terrain in metres.
#' @return Cloud footprint and source-cell geometry, or NULL if a sector misses the map.
#' @keywords internal
#' @noRd
goes_cloud_footprint = function(path, grid, agl) {
  ds = terra::sds(path)
  native = ds["BCM"]
  quality = ds["DQF"]
  # Read the fixed grid of this actual file. Satellite handovers and sectors
  # can have different projection origins, even in the same nominal slot.
  attrs = terra::metags(native)
  projection = function(name) {
    value = as.numeric(attrs$value[
      attrs$name == paste0("goes_imager_projection#", name)
    ])
    if (length(value) != 1L || !is.finite(value)) {
      stop("Missing ABI navigation attribute: ", name, call. = FALSE)
    }
    value
  }
  lon0 = projection("longitude_of_projection_origin")
  a = projection("semi_major_axis")
  b = projection("semi_minor_axis")
  h = projection("perspective_point_height")
  # Depending on the GDAL driver the same nominal 2 km grid is exposed in
  # scan radians (~0.000056) or metres (~2004). Normalize to metres once.
  if (max(terra::res(native)) < .001) {
    terra::ext(native) = terra::ext(as.vector(terra::ext(native)) * h)
    terra::ext(quality) = terra::ext(native)
  }
  surface = grid$source_ground
  surface[!is.finite(surface)] = 0
  height = surface + agl
  navigate = function(ll) {
    lon = (ll[, 1] - lon0) * pi / 180
    lat = ll[, 2] * pi / 180
    e2 = 1 - (b / a)^2
    n = a / sqrt(1 - e2 * sin(lat)^2)
    dx = h + a - (n + height) * cos(lat) * cos(lon)
    east = (n + height) * cos(lat) * sin(lon)
    up = (n * (1 - e2) + height) * sin(lat)
    xy = h * cbind(atan2(east, sqrt(dx^2 + up^2)), atan2(up, dx))
    visible = is.finite(lat) &
      is.finite(lon) &
      (h + a) * cos(lat) * cos(lon) > n * (1 - e2 * sin(lat)^2)
    xy[!visible, ] = NA_real_
    xy
  }
  xy = navigate(grid$ll)
  e = as.vector(terra::ext(native))
  visible = is.finite(xy[, 1]) & is.finite(grid$ground)
  within = visible &
    xy[, 1] >= e[1] &
    xy[, 1] < e[2] &
    xy[, 2] > e[3] &
    xy[, 2] <= e[4]
  if (
    !any(within) ||
      (grepl("ABI-L2-ACMC", basename(path), fixed = TRUE) &&
        any(visible & !within))
  ) {
    return(NULL)
  }
  # Work on a padded native window. Displace both map axes before sampling
  # the native grid so a staircase can move into its adjacent clear cells.
  good_xy = xy[within, , drop = FALSE]
  pad = 2000 + 2 * max(terra::res(native))
  window = terra::ext(
    range(good_xy[, 1]) + c(-pad, pad),
    range(good_xy[, 2]) + c(-pad, pad)
  )
  flag = terra::crop(native, window)
  dqf = terra::crop(quality, terra::ext(flag))
  known = terra::ifel(!is.na(flag) & !is.na(dqf) & dqf == 0, 1, 0)
  mask = terra::ifel(known == 1, flag == 1, NA)
  original = rep(NA_real_, nrow(xy))
  original[within] = terra::extract(mask, good_xy)[[1]]
  valid = is.finite(original)
  # Record the source grid so the same-scan optical-depth product can be
  # sampled once per distinct native cloudy pixel, without reprojecting twice.
  cells = rep(NA_integer_, length(original))
  cloudy = which(original == 1)
  if (length(cloudy)) {
    cells[cloudy] = terra::cellFromXY(native, xy[cloudy, , drop = FALSE])
  }
  observation = list(
    cover = original,
    cells = cells,
    geometry = terra::rast(native)
  )
  if (!any(valid) || all(original[valid] == original[valid][1L])) {
    return(observation)
  }

  metres = grid$metres[valid, , drop = FALSE]
  noise = function(seed) {
    1.65 *
      ambient::gen_perlin(
        metres[, 1],
        metres[, 2],
        frequency = 1 / 4200,
        seed = seed
      ) +
      .65 *
        ambient::gen_perlin(
          metres[, 1],
          metres[, 2],
          frequency = 1 / 1100,
          seed = seed + 1L
        )
  }
  direction = cbind(noise(391L), noise(827L))
  moved = grid$ll
  moved[valid, ] = terra::project(
    metres + 2000 * direction / pmax(1, sqrt(rowSums(direction^2))),
    grid$local_crs,
    "EPSG:4326"
  )
  shifted = navigate(moved)[valid, , drop = FALSE]
  # Require all interpolation neighbors to pass QA. Fall back to the
  # original class at incomplete stencils, preserving unknown observations.
  sampled = terra::extract(
    c(terra::ifel(known == 1, flag == 1, 0), known),
    shifted,
    method = "bilinear"
  )
  score = original
  score[valid] = ifelse(
    is.finite(sampled[[2]]) & sampled[[2]] > 1 - 1e-7,
    sampled[[1]],
    original[valid]
  )
  edge = valid & is.finite(score) & abs(score - original) > 1e-7
  if (any(edge)) {
    s = score[edge]
    area = sum(original[edge])
    weight = function(cut) {
      u = pmin(1, pmax(0, (s - cut) / .16 + .5))
      u^2 * (3 - 2 * u)
    }
    cut = stats::uniroot(
      function(cut) sum(weight(cut)) - area,
      c(-1, 2),
      tol = 1e-11
    )$root
    original[edge] = weight(cut)
  }
  observation$cover = original
  observation
}

#' @param expression A calculation reading native ABI grids.
#' @return The result with the known GDAL angular-axis warning muted.
#' @keywords internal
#' @noRd
goes_abi_read = function(expression) {
  # GDAL may warn on each band read. Navigation uses the file's explicit
  # scan-angle equations and normalizes physical grid units independently.
  withCallingHandlers(expression, warning = function(w) {
    if (
      grepl("Unhandled X/Y axis unit rad", conditionMessage(w), fixed = TRUE)
    ) {
      invokeRestart("muffleWarning")
    }
  })
}

#' @param scan Selected cloud-mask entry.
#' @param platform Satellite number.
#' @param cache Archive cache directory.
#' @param observed Cloud footprint and native cell numbers.
#' @return Optical depth per column, source file and measured fraction of cloudy render columns.
#' @keywords internal
#' @noRd
goes_scan_optical_depth = function(scan, platform, cache, observed) {
  cloudy = which(observed$cover > 0)
  result = list(tau = rep(6, length(observed$cover)), file = NULL, fraction = 0)
  cells = observed$cells[cloudy]
  ids = unique(cells[is.finite(cells)])
  if (!length(ids)) {
    return(result)
  }
  product = sub("ACM", "COD", scan$product, fixed = TRUE)
  prefix = paste0(product, "/", format(scan$start, "%Y/%j/%H/", tz = "UTC"))
  # Both products identify the same ABI exposure with the start token. Avoid
  # applying a neighboring scan's thickness to clouds that may have moved.
  token = regmatches(
    basename(scan$url),
    regexpr("_s[0-9]{14}_", basename(scan$url))
  )
  listing = goes_archive_listing(platform, prefix, FALSE, cache)
  matches = which(grepl(token, basename(listing$key), fixed = TRUE))
  if (!length(matches)) {
    return(result)
  }
  i = tail(matches, 1L)
  entry = data.frame(
    url = paste0(
      "https://noaa-goes",
      platform,
      ".s3.amazonaws.com/",
      listing$key[i]
    ),
    bytes = listing$bytes[i]
  )
  result$file = goes_download_scan(entry, cache)
  values = goes_abi_read({
    ds = terra::sds(result$file)
    cod = ds["COD"]
    quality = ds["DQF"]
    # Native cell indices remain valid when the driver exposes both grids in
    # radians. Compare their axes in the normalized mask coordinate system.
    if (max(terra::res(cod)) < .001) {
      attrs = terra::metags(cod)
      h = as.numeric(attrs$value[
        attrs$name == "goes_imager_projection#perspective_point_height"
      ])
      terra::ext(cod) = terra::ext(as.vector(terra::ext(cod)) * h)
      terra::ext(quality) = terra::ext(cod)
    }
    if (
      !terra::compareGeom(
        observed$geometry,
        cod,
        crs = FALSE,
        stopOnError = FALSE
      ) ||
        !terra::compareGeom(cod, quality, stopOnError = FALSE)
    ) {
      stop("GOES optical depth and mask grids do not match.", call. = FALSE)
    }
    terra::extract(c(cod, quality), ids)
  })
  tau = ifelse(
    values[[2]] == 0 & is.finite(values[[1]]) & values[[1]] >= 0,
    values[[1]],
    NA_real_
  )[match(cells, ids)]
  good = is.finite(tau)
  result$tau[cloudy[good]] = tau[good]
  result$fraction = mean(good)
  result
}

#' @param footprint Cloud weights in scene raster order.
#' @param grid Scene sampling grid and terrain.
#' @param base Nominal cloud base above terrain in metres.
#' @param top Nominal cloud top above terrain in metres.
#' @param zscale Effective elevation units per scene unit.
#' @param layers Number of vertical slices.
#' @param seed Billow noise seed.
#' @param tau In-cloud optical depth per render column.
#' @param texture Cloud-top preset or weighted texture statistics on the scene grid.
#' @return Density in rayrender x/y/z order with scene-unit bounds, or NULL in a clear scene.
#' @keywords internal
#' @noRd
goes_cloud_volume = function(
  footprint,
  grid,
  base,
  top,
  zscale,
  layers,
  seed,
  tau,
  texture
) {
  occupied = is.finite(footprint) &
    footprint > 0 &
    tau > 0 &
    is.finite(grid$ground)
  if (!any(occupied)) {
    return(NULL)
  }
  f = footprint[occupied]
  xy = grid$metres[occupied, , drop = FALSE]
  if (is.matrix(texture)) {
    texture = texture[occupied, , drop = FALSE]
  }
  depth = (top - base) *
    sqrt(f) *
    cloud_billow_multiplier(xy, grid$spacing_m, seed, texture)
  bottom = grid$ground[occupied] + base
  limits = range(c(bottom, bottom + depth))
  levels = seq(limits[1], limits[2], length.out = as.integer(layers) + 1L)
  dz = diff(levels)[1] / zscale
  density = array(0, c(grid$nx, length(levels) - 1L, grid$nz))
  previous = numeric(length(f))
  for (j in seq_len(dim(density)[2])) {
    # Integrate 6u(1-u) over each voxel. Even a thin edge column receives
    # exactly its assigned optical depth multiplied by its fractional footprint.
    u = pmax(0, pmin(1, (levels[j + 1] - bottom) / depth))
    cumulative = u * u * (3 - 2 * u)
    slab = numeric(length(footprint))
    slab[occupied] = tau[occupied] * f * (cumulative - previous) / dz
    density[, j, ] = slab
    previous = cumulative
  }
  size = c(grid$width[1], diff(limits) / zscale, grid$width[2])
  list(
    density = density,
    size = size,
    center = c(0, mean(limits) / zscale, 0),
    altitude = limits
  )
}

#' @param cloud Gridded cloud density and bounds in rgl scene units.
#' @return rgl shape IDs for the textured horizontal preview slices.
#' @keywords internal
#' @noRd
draw_goes_cloud_preview = function(cloud) {
  density = cloud$density
  dz = cloud$size[2] / dim(density)[2]
  x = c(1, 1, -1, -1, 1, -1) * cloud$size[1] / 2
  z = c(1, -1, -1, 1, 1, -1) * cloud$size[3] / 2
  uv = cbind((x > 0) * 1, (z < 0) * 1)
  ids = integer()
  complete = FALSE
  on.exit(if (!complete && length(ids)) rgl::pop3d(id = ids))
  for (j in seq_len(dim(density)[2])) {
    alpha = t(1 - exp(-density[, j, ] * dz))
    if (!any(alpha > 0)) {
      next
    }
    rgba = array(1, c(dim(alpha), 4))
    rgba[,, 4] = alpha
    texture = tempfile(fileext = ".png")
    png::writePNG(rgba, texture)
    y = cloud$center[2] - cloud$size[2] / 2 + (j - .5) * dz
    ids = c(
      ids,
      as.integer(rgl::triangles3d(
        cbind(x, y, z),
        texcoords = uv,
        texture = texture,
        textype = "rgba",
        color = "white",
        lit = FALSE,
        tag = "floating_overlay_tris"
      ))
    )
  }
  complete = TRUE
  ids
}
