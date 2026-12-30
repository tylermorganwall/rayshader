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
#' @param cloud_structure Satellite volume reconstruction mode.
#' @param hrrr Model source, automatic archive selection, or NULL.
#' @param cloud_reflectance Fine red reflectance for enclosed gaps and measured billows.
#' @param billow_amplitude Relative vertical amplitude of fine relief.
#' @param verbose Display source lookup and usage messages.
#' @param billow_window Width of the measured texture windows in metres.
#' @param cirrus_optical_depth Vertical optical depth for Sen2Cor class 10.
#' @return Provenance of the sources used by the reconstruction.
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
  billow_texture,
  cloud_structure,
  hrrr,
  cloud_reflectance,
  billow_amplitude,
  verbose,
  billow_window,
  cirrus_optical_depth
) {
  auto = cloud_structure == "auto"
  instant = goes_datetime(datetime, require_goes = !auto)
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
  grid = goes_scene_grid(
    info,
    crs,
    heightmap,
    zscale,
    cloud_source,
    spacing = if (cloud_structure == "auto") 100 else 125
  )
  red_r = fine_red = NULL
  if (!is.null(cloud_reflectance)) {
    if (
      !is_spatial_heightmap_input(cloud_reflectance) ||
        (is.character(cloud_reflectance) && length(cloud_reflectance) != 1L)
    ) {
      stop(
        "Supply one georeferenced cloud_reflectance raster or file path.",
        call. = FALSE
      )
    }
    red_r = if (inherits(cloud_reflectance, "SpatRaster")) {
      cloud_reflectance
    } else {
      terra::rast(cloud_reflectance, guessCRS = FALSE)
    }
    if (
      terra::nlyr(red_r) != 1 ||
        !nzchar(terra::crs(red_r)) ||
        !terra::hasValues(red_r)
    ) {
      stop(
        "Supply one georeferenced cloud_reflectance band in reflectance units.",
        call. = FALSE
      )
    }
    # Average only the intersecting source window before testing small gaps.
    fine_red = terra::values(
      terra::project(red_r, grid$template, method = "average"),
      mat = FALSE
    )
    if (!any(is.finite(fine_red)) || any(abs(fine_red) > 2, na.rm = TRUE)) {
      stop(
        "cloud_reflectance needs coverage on the scene in reflectance units (usually 0 to 1).",
        call. = FALSE
      )
    }
  }
  detail = NULL
  if (!is.null(cloud_source)) {
    detail = goes_cloud_source_cover(
      cloud_source,
      cloud_source_type,
      grid$template,
      include_cirrus = cirrus_optical_depth > 0
    )
    if (!any(detail$observed_area > 0 & is.finite(grid$ground))) {
      stop(
        "`cloud_source` has no valid coverage on the active terrain.",
        call. = FALSE
      )
    }
  }
  # The public entry point resolves unpaired inputs to uniform. A paired
  # red band may still be useful for gaps even if its grid is too coarse.
  auto_texture = identical(billow_texture, "auto")
  texture = tryCatch(
    cloud_billow_on_grid(
      if (auto_texture) "measured" else billow_texture,
      grid$template,
      reflectance = red_r,
      cloud_mask = detail$mask,
      window_size = billow_window
    ),
    cloud_texture_resolution_error = function(e) {
      if (!auto_texture) {
        stop(e)
      }
      e
    }
  )
  texture_skip = NULL
  if (inherits(texture, "cloud_texture_resolution_error")) {
    texture_skip = conditionMessage(texture)
    texture = "uniform"
  }
  cache = getOption(
    "rayshader.goes_cache",
    file.path(tools::R_user_dir("rayshader", "cache"), "goes")
  )
  dir.create(cache, recursive = TRUE, showWarnings = FALSE)
  # The satellite and model archives can fail independently. Keep a valid
  # clear observation distinct from a missing acquisition.
  if (verbose) {
    message(
      "Looking up ",
      if (auto && identical(hrrr, "auto")) "GOES and HRRR" else "GOES",
      " for ",
      format(instant, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC"),
      " over the active map."
    )
  }
  abi = tryCatch(
    goes_cloud_observation(
      instant,
      grid,
      mean(c(start_altitude, end_altitude)),
      cache,
      allow_missing_mask = !is.null(detail)
    ),
    error = function(e) {
      if (!auto) {
        stop(e)
      }
      list(reason = conditionMessage(e))
    }
  )
  scan = abi$scan
  platform = abi$platform
  observed = abi$observed
  path = abi$file
  time = if (is.null(scan)) instant else scan$midpoint
  geometry = cloud_acquisition_geometry(
    grid$center_ll,
    time,
    observed$satellite_lon,
    observed$orbit_height,
    grid$rotation
  )
  scene = is.finite(grid$ground)
  if (is.null(observed)) {
    observed = list(
      cover = rep(NA_real_, length(scene)),
      cells = rep(NA_integer_, length(scene))
    )
  }
  # Optional archive assets can be unavailable for a particular scan or hour.
  # Report retrieval failures and retain the products that did arrive.
  optional = function(expr, label) {
    tryCatch(expr, error = function(e) {
      warning(label, " unavailable: ", conditionMessage(e), call. = FALSE)
      NULL
    })
  }
  height_file = NULL
  height = rep(NA_real_, length(grid$ground))
  height_weight = numeric(length(height))
  if (
    auto &&
      !is.null(scan) &&
      (any(observed$cover > 0, na.rm = TRUE) || !is.null(detail))
  ) {
    ht_product = sub("ACM", "ACHA", scan$product, fixed = TRUE)
    height_file = optional(
      goes_same_scan_file(scan, platform, cache, ht_product),
      "GOES cloud-top height"
    )
    if (!is.null(height_file)) {
      refined = optional(
        goes_abi_read({
          # Iterate the height-dependent navigation at the same acquisition.
          nominal_height = mean(c(start_altitude, end_altitude))
          agl = rep(nominal_height, length(height))
          for (i in 1:3) {
            sample = goes_sample_band(
              height_file,
              observed$navigate(grid$ll, grid$source_ground + agl),
              "HT"
            )
            ht = sample$value
            good = which(
              is.finite(ht) & ht > grid$source_ground & is.finite(grid$ground)
            )
            agl[] = nominal_height
            agl[good] = nominal_height +
              sample$weight[good] *
                (ht[good] - grid$source_ground[good] - nominal_height)
          }
          obs = goes_cloud_footprint(path, grid, agl)
          if (is.null(obs)) {
            NULL
          } else {
            accepted = rep(NA_real_, length(height))
            accepted[good] = ht[good]
            list(observed = obs, height = accepted, weight = sample$weight)
          }
        }),
        "GOES height navigation"
      )
      if (!is.null(refined)) {
        observed = refined$observed
        height = refined$height
        height_weight = refined$weight
      }
    }
  }
  mask = observed$cover
  footprint = mask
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
  weather = if (auto) cloud_model_source(hrrr, time, grid, cache)
  model = weather$model
  if (is.null(scan) && is.null(detail) && !isTRUE(weather$available)) {
    stop(
      paste0(
        "No cloud data for this map and time. GOES: ",
        abi$reason,
        " HRRR: ",
        weather$detail
      ),
      call. = FALSE
    )
  }
  edge = NULL
  cirrus = NULL
  ice_profile = NULL
  if (cirrus_optical_depth > 0) {
    cirrus = detail$cirrus_area
    cirrus[!scene] = 0
    ice_profile = cloud_cirrus_profile(cirrus, grid, fine_red)
    # Do not fill a classified cirrus opening as a bright gap in the puffs.
    if (!is.null(fine_red)) fine_red[cirrus > 0] = NA_real_
  }
  if (auto) {
    edge = cloud_footprint_edges(
      footprint,
      grid$template,
      grid$spacing_xy,
      375,
      fine_red
    )
    footprint = edge$footprint
    observed$cover = footprint
  }
  opacity = if (is.null(scan)) {
    NULL
  } else if (auto) {
    optional(
      goes_scan_optical_depth(scan, platform, cache, observed),
      "GOES optical depth"
    )
  } else {
    goes_scan_optical_depth(scan, platform, cache, observed)
  }
  if (is.null(opacity)) {
    opacity = list(
      tau = rep(6, length(footprint)),
      measured = rep(FALSE, length(footprint)),
      fraction = 0,
      file = NULL
    )
  }
  if (!is.null(opacity$geometry)) {
    # Smooth and conserve extinction on the footprint of the depth measurement.
    observed$geometry = opacity$geometry
    observed$cells = opacity$cells
  }
  red_file = NULL
  core = rep(NA_real_, length(footprint))
  overcast = FALSE
  if (
    !is.null(scan) &&
      (cloud_structure == "goes_red" || (auto && geometry$sun_elevation > 0)) &&
      any(footprint > 0, na.rm = TRUE)
  ) {
    product = sub("ACM", "CMIP", scan$product, fixed = TRUE)
    read_red = function() {
      file = goes_same_scan_file(scan, platform, cache, product, band = "C02")
      if (is.null(file)) {
        return(NULL)
      }
      list(
        file = file,
        reflectance = goes_abi_read(goes_sample_band(file, observed$xy, "CMI"))
      )
    }
    red = if (auto) optional(read_red(), "GOES red reflectance") else read_red()
    if (!is.null(red)) {
      red_file = red$file
      # A few clear pixels in an otherwise solid fine mask cannot establish
      # a surface reference at ABI resolution. Require four nominal C02 pixels.
      clear_area = sum(
        footprint == 0 & is.finite(red$reflectance),
        na.rm = TRUE
      ) *
        prod(grid$spacing_xy)
      overcast = auto && geometry$sun_elevation >= 10 && clear_area < 1e6
      core = goes_core_fraction(red$reflectance, footprint, overcast)
    }
  }
  if (auto) {
    grid$height_weight = height_weight
    grid$floor_agl = weather$floor_agl
    # Relative contrast within an overcast deck has no clear-sky baseline
    # for inferring missing optical depth.
    inferred = if (overcast) {
      rep(NA_real_, length(footprint))
    } else {
      cloud_depth_from_red(
        footprint,
        grid$template,
        observed$cells,
        opacity,
        core
      )
    }
    opacity$estimated = is.finite(inferred)
    opacity$tau[opacity$estimated] = inferred[opacity$estimated]
    opacity$smooth = cloud_native_depth(
      footprint,
      grid$template,
      observed,
      opacity
    )
    cloud = reconstruct_cloud_volume(
      grid,
      footprint,
      edge,
      opacity,
      observed$cells,
      core,
      height,
      model,
      start_altitude,
      end_altitude,
      zscale,
      layers,
      seed,
      texture,
      billow_amplitude,
      cirrus_tau = ice_profile$weight * cirrus_optical_depth
    )
    if (!is.null(cloud)) cloud$acquisition = geometry
  } else {
    eligible = which(is.finite(core) & opacity$measured)
    if (length(eligible)) {
      contribution = opacity$tau[eligible] * footprint[eligible]
      opacity$tau[eligible] = goes_core_extinction(
        contribution,
        observed$cells[eligible],
        core[eligible]
      ) /
        footprint[eligible]
    }
    cloud = goes_cloud_volume(
      footprint,
      grid,
      start_altitude,
      end_altitude,
      zscale,
      layers,
      seed,
      opacity$tau,
      texture,
      core
    )
  }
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
  total_cover = if (length(cirrus)) pmin(1, footprint + cirrus) else footprint
  result = list(
    requested = instant,
    satellite = if (!is.null(scan)) paste0("GOES-", platform),
    product = scan$product,
    start = scan$start,
    end = scan$end,
    midpoint = scan$midpoint,
    url = scan$url,
    file = path,
    optical_depth_file = opacity$file,
    optical_depth_rule = opacity$rule,
    measured_opacity_fraction = opacity$fraction,
    valid_fraction = mean(is.finite(footprint)),
    cloud_fraction = if (any(is.finite(footprint))) {
      mean(total_cover, na.rm = TRUE)
    } else {
      NA_real_
    }
  )
  if (!is.null(detail)) {
    files = terra::sources(cloud_source)
    result$cloud_source = list(
      type = cloud_source_type,
      files = files[nzchar(files)],
      coverage_fraction = mean(detail$observed_area[is.finite(grid$ground)])
    )
    if (length(cirrus)) {
      result$cloud_source$cirrus_fraction = mean(cirrus[scene])
      result$cloud_source$cirrus_optical_depth = cirrus_optical_depth
      result$cloud_source$cirrus_red_guided = ice_profile$guided
    }
  }
  result$billow_texture = if (is.matrix(texture)) "measured" else texture
  if (auto_texture || identical(billow_texture, "measured")) {
    result$billow_window = billow_window
    result$billow_texture_skip = texture_skip
  }
  result$cloud_structure = cloud_structure
  if (auto) {
    result$estimated_opacity_fraction = sum(opacity$estimated) /
      max(1, sum(footprint > 0, na.rm = TRUE))
    result["height_file"] = list(height_file)
    result["hrrr_cycle"] = list(weather$cycle)
    result$hrrr_cloud_used = !is.null(model)
    if (!is.null(weather$floor_agl)) {
      result$hrrr_floor = list(
        fields = weather$floor_fields,
        fraction = if (is.null(cloud)) 0 else cloud$floor_fraction,
        cell_height_m = if (is.null(cloud)) {
          NA_real_
        } else {
          diff(cloud$altitude) / layers
        }
      )
    }
    result$billow_amplitude = billow_amplitude
    if (!is.null(cloud_reflectance)) {
      files = terra::sources(red_r)
      result$fine_reflectance_files = files[nzchar(files)]
    }
    if (length(weather$files)) {
      result$hrrr_files = weather$files
    }
    result$softened_cells = edge$softened
    result$acquisition = geometry
  }
  if (auto || cloud_structure == "goes_red") {
    result["reflectance_file"] = list(red_file)
    result$reflectance_guided_fraction = sum(is.finite(core)) /
      max(1, sum(footprint > 0, na.rm = TRUE))
    result$overcast_contrast = overcast && any(is.finite(core))
  }
  remaining = if (is.null(detail)) 1 else 1 - detail$observed_area
  mask_fraction = mean((is.finite(mask) * remaining)[scene])
  cloudy = which(footprint > 0 & scene)
  height_fraction = if (length(cloudy)) {
    mean(is.finite(height[cloudy]) & height_weight[cloudy] >= .999)
  } else {
    0
  }
  if (auto) {
    result$interpolated_height_fraction = if (length(cloudy)) {
      mean(is.finite(height[cloudy]) & height_weight[cloudy] < .999)
    } else {
      0
    }
  }
  result$sources = cloud_source_report(
    result,
    abi$reason,
    mask_fraction,
    length(cloudy),
    height_fraction,
    weather,
    billow_texture,
    isTRUE(cloud$measured_relief_used)
  )
  if (verbose) {
    sources = result$sources
    stamp = format(sources$time_utc, "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")
    stamp = paste0(" (", stamp, ")")
    stamp[duplicated(sources$source)] = ""
    stamp[is.na(sources$time_utc)] = ""
    message(paste0(
      "  ",
      sources$source,
      " · ",
      sources$product,
      stamp,
      " — ",
      sources$detail,
      collapse = "\n"
    ))
  }
  result
}

#' @param instant Requested UTC acquisition time.
#' @param grid Cloud sampling grid.
#' @param agl Nominal height above ground for initial navigation.
#' @param cache GOES archive cache.
#' @param allow_missing_mask Whether a supplied footprint can fill missing ABI mask data.
#' @return Selected scan, platform, local file and navigated observations.
#' @keywords internal
#' @noRd
goes_cloud_observation = function(
  instant,
  grid,
  agl,
  cache,
  allow_missing_mask
) {
  if (instant < as.POSIXct("2017-12-18", tz = "UTC")) {
    stop(
      "Requested time precedes the operational GOES ABI archive.",
      call. = FALSE
    )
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
  platform = platforms[best]
  # An unavailable CONUS listing or file should still allow a full-disk scan.
  errors = character()
  attempt = function(expr) {
    tryCatch(expr, error = function(e) {
      errors <<- c(errors, conditionMessage(e))
      NULL
    })
  }
  scans = do.call(
    rbind,
    lapply(c("ABI-L2-ACMC", "ABI-L2-ACMF"), function(product) {
      attempt(goes_nearest_scan(product, instant, platform, cache))
    })
  )
  navigated = NULL
  if (!is.null(scans) && nrow(scans)) {
    ranked = order(
      abs(as.numeric(scans$midpoint) - as.numeric(instant)),
      scans$midpoint,
      scans$product
    )
    for (i in ranked) {
      scan = scans[i, , drop = FALSE]
      path = attempt(goes_download_scan(scan, cache))
      if (is.null(path)) {
        next
      }
      obs = attempt(goes_abi_read(goes_cloud_footprint(path, grid, agl)))
      if (is.null(obs)) {
        next
      }
      candidate = list(
        scan = scan,
        platform = platform,
        file = path,
        observed = obs
      )
      if (any(is.finite(obs$cover))) {
        return(candidate)
      }
      # A local footprint can still use this scan's height and optical depth.
      if (allow_missing_mask && is.null(navigated)) {
        navigated = candidate
      }
    }
  }
  if (!is.null(navigated)) {
    return(navigated)
  }
  if (length(errors)) {
    stop(errors[1], call. = FALSE)
  }
  stop("No usable GOES cloud mask for this map and time.", call. = FALSE)
}

#' @param result Acquisition metadata and optional input files.
#' @param missing_goes Reason the GOES scan could not be used, or NULL.
#' @param mask_fraction Fraction of active terrain receiving a GOES footprint.
#' @param cloudy Number of cloudy footprint columns.
#' @param height_fraction Fraction of cloudy columns with a usable height.
#' @param weather HRRR acquisition and status, or NULL for a satellite-only mode.
#' @param billow_texture Requested texture preset, raster or file.
#' @param measured_relief Whether measured texture contributed to a satellite puff.
#' @return Source table used by both the console summary and the returned provenance.
#' @keywords internal
#' @noRd
cloud_source_report = function(
  result,
  missing_goes,
  mask_fraction,
  cloudy,
  height_fraction,
  weather,
  billow_texture,
  measured_relief
) {
  row = function(
    source,
    product,
    status,
    detail,
    time = NULL,
    fraction = NA_real_
  ) {
    if (is.null(time)) {
      time = as.POSIXct(NA_character_, tz = "UTC")
    }
    data.frame(
      source,
      product,
      status,
      time_utc = time,
      fraction,
      detail,
      stringsAsFactors = FALSE
    )
  }
  percent = function(x) sprintf("%.1f%%", 100 * x)
  if (is.null(result$product)) {
    rows = row("GOES", "cloud mask", "unavailable", missing_goes)
  } else {
    rows = row(
      result$satellite,
      paste(result$product, "cloud mask"),
      if (mask_fraction > 0) "used" else "unused",
      paste("supplies", percent(mask_fraction), "of the terrain footprint"),
      result$midpoint,
      mask_fraction
    )
  }
  if (!is.null(weather)) {
    rows = rbind(
      rows,
      row(
        "HRRR",
        if (weather$supplied) "supplied profile" else "CONUS pressure levels",
        weather$status,
        weather$detail,
        weather$cycle
      )
    )
    if (!is.null(result$hrrr_floor)) {
      fraction = result$hrrr_floor$fraction
      fields = gsub("_", " ", result$hrrr_floor$fields, fixed = TRUE)
      rows = rbind(
        rows,
        row(
          "HRRR",
          "cloud floor",
          if (fraction > 0) "used" else "unused",
          paste0(
            paste(fields, collapse = ", "),
            " guide ",
            percent(fraction),
            " of cloudy columns"
          ),
          weather$cycle,
          fraction
        )
      )
    }
  }
  if (!is.null(result$product)) {
    # A cached product can contain no usable measurements on this footprint.
    add_band = function(label, file, fraction, fallback, skip = NULL) {
      if (!is.null(skip)) {
        return(row(result$satellite, label, "skipped", skip))
      }
      if (fraction > 0) {
        return(row(
          result$satellite,
          label,
          "used",
          paste(percent(fraction), "of cloudy columns"),
          result$midpoint,
          fraction
        ))
      }
      status = if (is.null(file)) "unavailable" else "unused"
      why = if (is.null(file)) {
        "unavailable"
      } else {
        "no usable guidance in this footprint"
      }
      row(
        result$satellite,
        label,
        status,
        paste(why, fallback, sep = ". "),
        if (!is.null(file)) result$midpoint,
        0
      )
    }
    clear = if (!cloudy) "no cloudy footprint"
    depth = add_band(
      "optical depth",
      result$optical_depth_file,
      result$measured_opacity_fraction,
      "Using nominal optical depth.",
      clear
    )
    if (depth$status == "used") {
      depth$detail = sprintf("%s (%s)", depth$detail, result$optical_depth_rule)
    }
    rows = rbind(rows, depth)
    if (isTRUE(result$estimated_opacity_fraction > 0)) {
      rows = rbind(
        rows,
        row(
          result$satellite,
          "red-derived optical depth",
          "estimated",
          paste(
            percent(result$estimated_opacity_fraction),
            "of cloudy columns estimated from same-cloud red and measured depth"
          ),
          result$midpoint,
          result$estimated_opacity_fraction
        )
      )
    }
    if (result$cloud_structure == "auto") {
      rows = rbind(
        rows,
        add_band(
          "cloud-top height",
          result$height_file,
          height_fraction,
          "Using model or nominal heights.",
          clear
        )
      )
      if (isTRUE(result$interpolated_height_fraction > 0)) {
        rows = rbind(
          rows,
          row(
            result$satellite,
            "partially supported cloud-top height",
            "estimated",
            paste(
              percent(result$interpolated_height_fraction),
              "of cloudy columns blend neighboring heights with the nominal layer"
            ),
            result$midpoint,
            result$interpolated_height_fraction
          )
        )
      }
    }
    if (result$cloud_structure != "nominal") {
      skip = if (
        result$cloud_structure == "auto" &&
          result$acquisition$sun_elevation <= 0
      ) {
        "nighttime"
      } else {
        clear
      }
      rows = rbind(
        rows,
        add_band(
          "C02 red",
          result$reflectance_file,
          result$reflectance_guided_fraction,
          "Red-band shaping omitted.",
          skip
        )
      )
      if (isTRUE(result$overcast_contrast)) {
        rows$detail[nrow(rows)] = paste(
          rows$detail[nrow(rows)],
          "using relative contrast within overcast cloud"
        )
      }
    }
  }
  detail = result$cloud_source
  label = function(name, files) {
    if (length(files)) paste0(name, " (", basename(files[1]), ")") else name
  }
  if (!is.null(detail)) {
    name = if (detail$type == "sen2cor") "Sen2Cor SCL" else "fractional cover"
    rows = rbind(
      rows,
      row(
        "User",
        label(name, detail$files),
        "used",
        paste(
          "supplies",
          percent(detail$coverage_fraction),
          "of the terrain footprint"
        ),
        fraction = detail$coverage_fraction
      )
    )
    if (!is.null(detail$cirrus_fraction)) {
      rows = rbind(
        rows,
        row(
          "User",
          "Sen2Cor thin cirrus (class 10)",
          if (detail$cirrus_fraction > 0) "used" else "clear",
          sprintf(
            "%s of terrain, nominal optical depth %g at 9 to 10 km, counting any high HRRR cloud",
            percent(detail$cirrus_fraction),
            detail$cirrus_optical_depth
          ),
          fraction = detail$cirrus_fraction
        )
      )
    }
  }
  if ("fine_reflectance_files" %in% names(result)) {
    n = result$softened_cells
    measured = !is.null(result$billow_window)
    used = measured && measured_relief
    description = sprintf("%d enclosed mask cells softened", n)
    if (measured) {
      description = paste(
        description,
        if (used) {
          sprintf(
            "measured cloud-top relief in %g m windows",
            result$billow_window
          )
        } else if (!is.null(result$billow_texture_skip)) {
          paste("using uniform billows.", result$billow_texture_skip)
        } else if (result$billow_texture == "clustered") {
          "insufficient cloudy pixels for texture, using clustered billows"
        } else {
          "no fine relief applied"
        },
        sep = ", "
      )
    }
    guided = isTRUE(detail$cirrus_red_guided)
    if (guided) {
      description = paste(
        description,
        "and shaping thin cirrus from red contrast"
      )
    }
    rows = rbind(
      rows,
      row(
        "User",
        label("fine red", result$fine_reflectance_files),
        if (n > 0 || used || guided) "used" else "unused",
        description
      )
    )
  }
  if (result$billow_texture == "measured" && is.null(result$billow_window)) {
    files = if (is.character(billow_texture)) {
      billow_texture
    } else {
      terra::sources(billow_texture)
    }
    enabled = measured_relief
    rows = rbind(
      rows,
      row(
        "User",
        label("billow texture", files[nzchar(files)]),
        if (enabled) "used" else "unused",
        if (enabled) "measured cloud-top relief" else "no fine relief applied"
      )
    )
  }
  rows
}

#' @param datetime One POSIX time or ISO-8601 string with an optional numeric offset.
#' @param require_goes Default `TRUE`. Require an instant in the operational ABI era.
#' @return A single UTC POSIXct instant.
#' @keywords internal
#' @noRd
goes_datetime = function(datetime, require_goes = TRUE) {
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
  if (value > Sys.time()) {
    stop("Supply a datetime in the past for archived data.", call. = FALSE)
  }
  if (require_goes && value < as.POSIXct("2017-12-18", tz = "UTC")) {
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
#' @param spacing Default `125`. Target horizontal spacing before fine sources and the grid size cap.
goes_scene_grid = function(
  info,
  crs,
  heightmap,
  zscale,
  cloud_source,
  spacing = 125
) {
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
    spacing_xy = spans / n,
    center_ll = as.numeric(ll0),
    rotation = atan2(
      offsets[2, 2] - offsets[1, 2],
      offsets[2, 1] - offsets[1, 1]
    ) *
      180 /
      pi,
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
#' @param include_cirrus Default `FALSE`. Retain Sen2Cor class 10 separately.
#' @return Cloud-covered and observed proportions of each render cell in raster
#' order, and the decoded native mask for measuring within-cloud texture.
#' @keywords internal
#' @noRd
goes_cloud_source_cover = function(
  source,
  type,
  template,
  include_cirrus = FALSE
) {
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
  if (include_cirrus) {
    ice = terra::classify(
      source,
      cbind(0:11, as.numeric(0:11 == 10)),
      others = 0
    )
    native = c(native, terra::ifel(is.na(ice), 0, ice))
  }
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
  cover = list(
    cloud_area = cloud_area,
    observed_area = observed_area,
    mask = mask
  )
  if (include_cirrus) {
    cover$cirrus_area = pmin(observed_area - cloud_area, pmax(0, aligned[, 3]))
  }
  cover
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
  navigate = function(ll, height_asl = height) {
    lon = (ll[, 1] - lon0) * pi / 180
    lat = ll[, 2] * pi / 180
    e2 = 1 - (b / a)^2
    n = a / sqrt(1 - e2 * sin(lat)^2)
    dx = h + a - (n + height_asl) * cos(lat) * cos(lon)
    east = (n + height_asl) * cos(lat) * sin(lon)
    up = (n * (1 - e2) + height_asl) * sin(lat)
    xy = h * cbind(atan2(east, sqrt(dx^2 + up^2)), atan2(up, dx))
    visible = is.finite(lat) &
      is.finite(lon) &
      (h + a) * cos(lat) * cos(lon) > n * (1 - e2 * sin(lat)^2)
    xy[!visible, ] = NA_real_
    xy
  }
  xy = navigate(grid$ll)
  xy[!is.finite(grid$ground), ] = NA_real_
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
    xy = xy,
    navigate = navigate,
    satellite_lon = lon0,
    orbit_height = h,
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
  result = list(
    tau = rep(6, length(observed$cover)),
    measured = rep(FALSE, length(observed$cover)),
    rule = "finite nonnegative depths, any DQF",
    file = NULL,
    fraction = 0
  )
  cells = observed$cells[cloudy]
  if (!any(is.finite(cells))) {
    return(result)
  }
  product = sub("ACM", "COD", scan$product, fixed = TRUE)
  result$file = goes_same_scan_file(scan, platform, cache, product)
  if (is.null(result$file)) {
    return(result)
  }
  sampled = goes_abi_read({
    ds = terra::sds(result$file)
    cod = ds["COD"]
    # ABI full-disk optical depth can have 4 km cells even with a 2 km mask.
    # Both products use the same scan projection. Locate each supported
    # column in the depth grid using its height-corrected fixed-grid position.
    if (max(terra::res(cod)) < .001) {
      attrs = terra::metags(cod)
      h = as.numeric(attrs$value[
        attrs$name == "goes_imager_projection#perspective_point_height"
      ])
      terra::ext(cod) = terra::ext(as.vector(terra::ext(cod)) * h)
    }
    supported = cloudy[is.finite(cells)]
    native = rep(NA_real_, length(observed$cover))
    native[supported] = terra::cellFromXY(
      cod,
      observed$xy[supported, , drop = FALSE]
    )
    ids = unique(native[is.finite(native)])
    values = if (length(ids)) terra::extract(cod, ids)[[1L]]
    list(
      geometry = terra::rast(cod),
      cells = native,
      ids = ids,
      values = values
    )
  })
  result$geometry = sampled$geometry
  result$cells = sampled$cells
  if (!length(sampled$ids)) {
    return(result)
  }
  tau = sampled$values[match(sampled$cells[cloudy], sampled$ids)]
  # A retrieved zero contributes no satellite extinction. Only absent or
  # nonphysical depths need the red-derived or nominal fallback.
  available = is.finite(tau) & tau >= 0
  result$measured[cloudy[available]] = TRUE
  result$tau[cloudy[available]] = tau[available]
  result$fraction = mean(available)
  result
}

#' @param file Same-scan ABI imagery or height NetCDF.
#' @param xy Cloud navigation coordinates in ABI fixed-grid metres.
#' @param band CMI red reflectance or HT cloud-top metres above sea level.
#' @return For red, quality-screened values. For height, a list with the
#' interpolated valid height and the fraction of bilinear weight it represents.
#' @keywords internal
#' @noRd
goes_sample_band = function(file, xy, band) {
  ds = terra::sds(file)
  red = ds[band]
  quality = ds["DQF"]
  if (max(terra::res(red)) < .001) {
    attrs = terra::metags(red)
    h = as.numeric(attrs$value[
      attrs$name == "goes_imager_projection#perspective_point_height"
    ])
    terra::ext(red) = terra::ext(as.vector(terra::ext(red)) * h)
    terra::ext(quality) = terra::ext(red)
  }
  within = which(is.finite(terra::cellFromXY(red, xy)))
  value = rep(NA_real_, nrow(xy))
  weight = numeric(nrow(xy))
  if (!length(within)) {
    return(if (band == "HT") list(value = value, weight = weight) else value)
  }
  at = xy[within, , drop = FALSE]
  pad = 2 * max(terra::res(red))
  window = terra::ext(
    range(at[, 1]) + c(-pad, pad),
    range(at[, 2]) + c(-pad, pad)
  )
  red = terra::crop(red, window)
  quality = terra::crop(quality, red)
  # Retain clipped-bright observations. A partial bilinear stencil must not
  # create an artificial dark shoulder on the data boundary.
  known = !is.na(red) &
    red >= 0 &
    !is.na(quality) &
    (quality == 0 | (band == "CMI" & quality == 2))
  sampled = terra::extract(
    c(terra::ifel(known, red, 0), terra::ifel(known, 1, 0)),
    at,
    method = "bilinear"
  )
  if (band == "HT") {
    valid = which(is.finite(sampled[[2]]) & sampled[[2]] > 0)
    weight[within[valid]] = sampled[[2]][valid]
    value[within[valid]] = sampled[[1]][valid] / sampled[[2]][valid]
    return(list(value = value, weight = weight))
  }
  value[within] = ifelse(sampled[[2]] >= .999, sampled[[1]], NA_real_)
  value
}

#' @param reflectance Quality-screened red reflectance per cloud-grid column.
#' @param footprint Fractional footprint with NA for unknown.
#' @param overcast Default `FALSE`. Use bounded relative contrast with too little clear sky.
#' @return Relative brightness in observed cloud, or NA without sufficient contrast.
#' @keywords internal
#' @noRd
goes_core_fraction = function(reflectance, footprint, overcast = FALSE) {
  cloud = which(footprint > 0 & is.finite(reflectance))
  clear = reflectance[which(footprint == 0 & is.finite(reflectance))]
  core = rep(NA_real_, length(footprint))
  if (overcast && length(cloud)) {
    # Treat both tails as cloud. A moderate range limits height displacement
    # to 210 m and prevents the darkest percentile becoming a false hole.
    limits = stats::quantile(reflectance[cloud], c(.05, .95), names = FALSE)
    if (diff(limits) > .03) {
      relative = (reflectance[cloud] - limits[1]) / diff(limits)
      core[cloud] = .35 + .3 * pmin(1, pmax(0, relative))
    }
    return(core)
  }
  if (length(cloud) && length(clear)) {
    dark = stats::median(clear)
    bright = as.numeric(stats::quantile(reflectance[cloud], .95))
    # Two reflectance percentage points suppress quantization noise in very dim scenes.
    if (bright - dark > .02 && bright - min(reflectance[cloud]) > .02) {
      core[cloud] = pmin(
        1,
        pmax(0, (reflectance[cloud] - dark) / (bright - dark))
      )
    }
  }
  core
}

#' @param depth Column extinction available for redistribution.
#' @param native Native optical-depth cell for each eligible column.
#' @param core Relative cloud brightness from zero to one.
#' @return Redistributed extinction with the same total for each native cell.
#' @keywords internal
#' @noRd
goes_core_extinction = function(depth, native, core) {
  weighted = depth * (.015 + core^3)
  totals = rowsum(cbind(depth, weighted), native)
  gain = totals[, 1] / ifelse(totals[, 2] > 0, totals[, 2], 1)
  weighted * gain[match(native, rownames(totals))]
}

#' @param scan Selected cloud-mask entry.
#' @param platform Satellite number.
#' @param cache Archive cache directory.
#' @param product ABI product for the same sector.
#' @param band Default `NULL`. Optional ABI channel such as C02.
#' @return Cached product file, or NULL when the exposure is absent.
#' @keywords internal
#' @noRd
goes_same_scan_file = function(scan, platform, cache, product, band = NULL) {
  prefix = paste0(product, "/", format(scan$start, "%Y/%j/%H/", tz = "UTC"))
  token = regmatches(scan$url, regexpr("_s[0-9]{14}_", scan$url))
  if (!length(token)) {
    return(NULL)
  }
  listing = goes_archive_listing(platform, prefix, FALSE, cache)
  files = basename(listing$key)
  matches = startsWith(files, paste0("OR_", product, "-")) &
    grepl(token, files, fixed = TRUE)
  if (!is.null(band)) {
    matches = matches &
      grepl(paste0(band, "_G", platform, "_"), files, fixed = TRUE)
  }
  idx = tail(which(matches), 1L)
  if (!length(idx)) {
    return(NULL)
  }
  entry = data.frame(
    url = paste0(
      "https://noaa-goes",
      platform,
      ".s3.amazonaws.com/",
      listing$key[idx]
    ),
    bytes = listing$bytes[idx]
  )
  goes_download_scan(entry, cache)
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
#' @param core Default `NULL`. Bounded red reflectance within cloudy columns.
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
  texture,
  core = NULL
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
  relief = cloud_billow_multiplier(xy, grid$spacing_m, seed, texture)
  depth = (top - base) * sqrt(f) * relief
  if (!is.null(core)) {
    signal = core[occupied]
    good = which(is.finite(signal))
    s = signal[good]
    thickness = top - base
    envelope = thickness + min(700, .7 * thickness) * (2 * s - 1)
    displacement = thickness * (relief[good] - 1) * (.4 + .6 * s)
    depth[good] = sqrt(f[good]) *
      (envelope + pmax(displacement, -.8 * envelope))
  }
  bottom = grid$ground[occupied] + base
  limits = range(c(bottom, bottom + depth))
  levels = seq(limits[1], limits[2], length.out = as.integer(layers) + 1L)
  dz = diff(limits) / zscale / layers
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
    measured_relief_used = is.matrix(texture) &&
      any(texture[, 4:6, drop = FALSE] > 0),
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
