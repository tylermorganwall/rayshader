#' Generate Fractal Perlin Noise
#'
#' @return image array
#' @keywords internal
#'
#' @examples
#' #Fake example
gen_fractal_perlin = function(
  ray_d,
  xyz,
  altitude,
  nrow = NULL,
  ncol = NULL,
  t_mat = NULL,
  levels = 8,
  inc = 100,
  freq = 0.01 / 2,
  seed = 1,
  time = 0,
  scale_x = 1,
  scale_y = 1,
  scale_z = 1
) {
  fract_perlin = ambient::gen_perlin(
    x = (xyz[, 1] + ray_d[1] * inc) / scale_x,
    y = (altitude + ray_d[2] * inc) / scale_z + time,
    z = (xyz[, 3] - ray_d[3] * inc) / scale_y,
    frequency = freq / 2,
    seed = seed
  )
  if (levels > 1) {
    for (i in seq_len(levels)) {
      temp_fract = 1 /
        i *
        ambient::gen_perlin(
          x = (xyz[, 1] + ray_d[1] * inc) / scale_x,
          y = (altitude + ray_d[2] * inc) / scale_z + time,
          z = (xyz[, 3] - ray_d[3] * inc) / scale_y,
          frequency = freq * i,
          seed = seed + i
        )
      fract_perlin = fract_perlin + temp_fract
    }
  }
  shadow = !is.null(t_mat)
  if (shadow) {
    ncol = ncol(t_mat)
    nrow = nrow(t_mat)
  }
  if (shadow) {
    # Only mask below the local start plane, t == 0 should count
    fract_perlin[t_mat < 0] = NA
  }
  return(matrix(fract_perlin, nrow, ncol))
}

#' Calculate a single raymarched cloud layer
#'
#' @return image array
#' @keywords internal
#'
#' @examples
#' #Fake example
generate_cloud_layer = function(
  heightmap,
  sun_altitude = 90,
  sun_angle = 315,
  levels = 8,
  offset_x = 0,
  offset_y = 0,
  time = 0,
  start_altitude = 1000,
  end_altitude = 2500,
  alpha_coef = 0.8,
  scale_x = 1,
  scale_y = 1,
  scale_z = 1,
  freq = 0.01 / 2,
  coef = 0.05,
  seed = 1,
  geographic_aspect = identity_geographic_aspect()
) {
  nrow = nrow(heightmap)
  ncol = ncol(heightmap)
  aspect = normalize_geographic_aspect(geographic_aspect)
  ray_d = c(
    cospi(sun_altitude / 180) * cospi(sun_angle / 180),
    sinpi(sun_altitude / 180),
    cospi(sun_altitude / 180) * sinpi(sun_angle / 180)
  )
  ray_d[1] = ray_d[1] / aspect$scale[["x"]]
  ray_d[3] = ray_d[3] / aspect$scale[["z"]]
  scale_x = scale_x / aspect$scale[["x"]]
  scale_y = scale_y / aspect$scale[["z"]]
  xyz = as.matrix(expand.grid(
    x = 1:nrow - offset_x,
    y = 0,
    z = 1:ncol + offset_y
  ))
  alpha_layer = scales::rescale(
    gen_fractal_perlin(
      ray_d = ray_d,
      xyz = xyz,
      nrow = nrow,
      ncol = ncol,
      time = time,
      altitude = start_altitude,
      levels = levels,
      inc = 0,
      seed = seed,
      freq = freq,
      scale_x = scale_x,
      scale_y = scale_y,
      scale_z = scale_z
    ),
    to = c(alpha_coef, 1.0)
  )
  alpha_layer[alpha_layer < 0] = 0

  if (ray_d[2] > 0) {
    step = 1 / ray_d[2]
  } else {
    stop("Zero/negative sun altitudes are not valid")
  }

  atten = matrix(1, nrow, ncol)
  altitude = start_altitude
  inc = 1

  while (altitude < end_altitude) {
    trans_mat = scales::rescale(
      gen_fractal_perlin(
        ray_d = ray_d,
        xyz = xyz,
        nrow = nrow,
        ncol = ncol,
        time = time,
        altitude = start_altitude,
        levels = levels,
        inc = inc,
        seed = seed,
        freq = freq,
        scale_x = scale_x,
        scale_y = scale_y,
        scale_z = scale_z
      ),
      to = c(alpha_coef, 1.0)
    )
    trans_mat[trans_mat < 0] = 0
    atten = atten * (1 - coef * trans_mat)
    altitude = start_altitude + inc
    inc = inc + 1
  }
  atten[atten < 0] = 0
  full_layer = array(1, dim = c(nrow, ncol, 4))
  full_layer[,, 1] = atten
  full_layer[,, 2] = atten
  full_layer[,, 3] = atten
  full_layer[,, 4] = alpha_layer
  return(aperm(full_layer, c(2, 1, 3)))
}

#'@title Render Clouds
#'
#'@description Render a 3D floating cloud layer of the map.
#'
#'Cache fallback messages are disabled by default. Set `options(rayshader.verbose_scene_cache = TRUE)` to print when cached metadata is reused.
#'
#'Note: Underlying layers with transparency can cause rendering issues in rgl.
#'
#'@param start_altitude Default `1000`. The bottom of the cloud layer.
#'@param end_altitude Default `2000`. The top of the cloud layer.
#'@param sun_altitude Default `10`. The angle, in degrees (as measured from the horizon) from which the light originates.
#'@param sun_angle Default `315` (NW). The angle, in degrees, around the matrix from which the light originates. Zero degrees is North, increasing clockwise
#'@param time Default `0`. Advance this to make the clouds evolve and change in shape.
#'@param cloud_cover Default `0.5`. The percentage of cloud cover.
#'@param layers Default `10`. The number of layers to render the cloud layer.
#'The default is `layers/(start_altitude - end_altitude)`.
#'@param offset_x Default `0`. Change this to move the cloud layer sideways.
#'@param offset_y Default `0`. Change this to move the cloud layer backwards and forwards.
#'@param scale_x Default `1`. Scale the fractal pattern in the x direction.
#'@param scale_y Default `1`. Scale the fractal pattern in the y direction.
#'@param scale_z Default `1`. Scale the fractal pattern in the z (vertical) direction. (automatically calculated). Scale the fractal pattern in the z (vertical) direction.
#'@param frequency Default `0.005`. The base frequency of the noise used to calculate the fractal cloud structure.
#'@param fractal_levels Default `16`. The fractal dimension used to calculate the noise. Higher values give more fine structure, but take longer to calculate.
#'@param attenuation_coef Default `1`. Amount of attenuation in the cloud (higher numbers give darker shadows).  This value is automatically scaled to account for increasing the number of layers.
#'@param seed Default `1`. Random seed used to generate clouds.
#'@param clear_clouds Default `FALSE`. Clears all existing floating layers on the visualization.
#'@param zscale Default `1`. The ratio between the x and y spacing (which are assumed to be equal) and the z axis. For example, if the elevation levels are in units
#'of 1 meter and the grid values are separated by 10 meters, `zscale` would be 10.
#'@param vertical_exaggeration Default `1`. Multiplier applied to the effective visual relief. If omitted, rayshader uses the cached scene value from [plot_3d()] or [plot_gg()] when available; pass explicitly to override for this call.
#'@param heightmap Default `NULL`. Height matrix whose existing `NA` cells mask
#'the cloud layers. If omitted, this is taken from the cached scene set by
#'[plot_3d()] or [plot_gg()]. Pass explicitly to override the cached value.
#'@param datetime Default `NULL`. Supply one POSIXct/POSIXlt instant or an ISO
#' date-time string to use observed GOES cloud cover. Strings without an offset
#' use UTC. A single date-time can also be supplied as the first argument.
#' @param cloud_source Default `NULL`. Optional single-band georeferenced raster
#' or raster file path supplying finer cloud cover for `datetime`. Supply a
#' scene from near the requested time. Its CRS and extent can differ from the terrain.
#' @param cloud_source_type Default `"fraction"`. Use `"fraction"` for a binary
#' mask or fractional cover from 0 (clear) to 1 (cloudy), with `NA` for unknown.
#' Use `"sen2cor"` for a Sentinel-2 Scene Classification Layer (SCL).
#' @param billow_texture Default `"uniform"`. Horizontal distribution of cloud-top
#' relief in satellite mode. Use `"clustered"` to group smooth and rough areas
#' with a seeded multi-scale field, or pass a texture map returned by
#' [estimate_cloud_texture()] (or its three-band raster file) to place them
#' using matched satellite imagery. `"uniform"` uses the original two noise scales.
#'@return Satellite mode invisibly returns the satellite, product, scan interval,
#' requested time, cached NetCDF paths, billow texture mode, and fraction of cloudy render columns
#' with measured optical depth. With an additional source, `cloud_source`
#' records its type, backing file(s) if available, and `coverage_fraction`, the
#' fraction of the active terrain covered by valid source observations.
#' Procedural mode adds layers invisibly.
#'@export
#'@details With `datetime`, the active scene must have a georeferenced extent
#' and CRS. Rayshader selects the operational GOES-East or GOES-West satellite
#' with the better view, and compares regional and full-disk ABI clear sky mask
#' scans by midpoint in the [NOAA GOES archive](https://registry.opendata.aws/noaa-goes/).
#' It prefers the earlier midpoint on a tie. Archived
#' files are reused from `tools::R_user_dir("rayshader", "cache")`; override
#' the GOES cache directory with `options(rayshader.goes_cache = path)`.
#' Good-quality cloudy pixels guide illustrative puffs with up to 2 km of
#' horizontal edge noise. A good optical-depth retrieval from the same scan
#' sets the opacity of a cloudy column. Other cloudy columns use a nominal
#' optical depth of 6. Missing cloud-mask observations remain transparent.
#'
#' The optional source controls the cloud footprint wherever it has data.
#' Clear pixels remove GOES clouds and cloudy pixels can add puffs in GOES-clear
#' areas. Within each render cell, cover is averaged by area and GOES supplies
#' the uncovered fraction. Areas missing in both sources stay transparent.
#' GOES horizontal edge noise applies only to the GOES contribution. The render
#' grid samples finer sources down to their pixel spacing, up to 512 cells on
#' its longest side. The extra source supplies horizontal cover only.
#'
#' The Sen2Cor puff mask uses classes 8 and 9 (medium- and high-probability
#' cloud). Classes 0, 1, and 7 (no data, defective, and unclassified) fall back
#' to GOES. The remaining classes, including thin cirrus (10) and snow/ice
#' (11), are clear for this puff layer. To include cirrus or use another
#' classification, recode the desired classes to a binary raster, keeping unknowns
#' as `NA`, and use `cloud_source_type = "fraction"`.
#' Billow texture changes the depth of each cloudy column while preserving its
#' integrated optical depth and footprint. The clustered preset uses rounded
#' texture quantiles from three matched Sentinel scenes in Arkansas, Missouri,
#' and Illinois. A measured map controls local contrast, correlation distance,
#' and fine-scale roughness. At gaps and outer tile edges the estimates blend
#' into the clustered preset.
#' The conversion from brightness contrast to vertical relief is illustrative.
#'
#' In satellite mode `start_altitude` and `end_altitude` are nominal heights
#' in metres above terrain or sea level, whichever is higher. Terrain elevations
#' should be in metres. `layers` sets the
#' number of vertical slices and `seed` controls billow texture. Lighting in
#' [render_highquality()] acts on the resulting scattering volume. The other
#' procedural noise and shading controls apply to procedural mode.
#'@examplesIf interactive() || identical(Sys.getenv("IN_PKGDOWN"), "true")
#'#Render a cloud layer over Monterey Bay
#'montereybay_spatial  |>
#'  sphere_shade(vertical_exaggeration = 10)  |>
#'  plot_3d(background="brown", vertical_exaggeration = 4)
#'
#'if (interactive()) {
#'  # Use the closest archived scan over the active Monterey Bay map.
#'  scan = render_clouds(datetime = "2024-06-01T17:03:00Z")
#'  # Group billows into smooth and rough regions from the same scan.
#'  render_clouds(scan$requested, billow_texture = "clustered", clear_clouds = TRUE)
#'  # Refine the footprint if a matching local Sentinel-2 SCL tile is available.
#'  if (file.exists("SCL.tif")) {
#'    scan = render_clouds(scan$requested, cloud_source = "SCL.tif",
#'                         cloud_source_type = "sen2cor", clear_clouds = TRUE)
#'  }
#'  render_highquality()
#'  render_floating_overlay(clear_layers = TRUE)
#'}
#'#Render some clouds
#'render_clouds()
#'render_snapshot()
#'#Change the seed for a different set of clouds and add cloud shadows on the ground
#'montereybay_spatial  |>
#'  sphere_shade(vertical_exaggeration = 10)  |>
#'  add_shadow(cloud_shade(vertical_exaggeration = 4, seed = 2), 0.0) |>
#'  plot_3d(background="brown", vertical_exaggeration = 4)
#'render_camera(theta=-65, phi = 25, zoom = 0.45, fov = 80)
#'render_clouds(seed=2, clear_clouds = T)
#'render_snapshot()
#'
#'montereybay_spatial  |>
#'  sphere_shade(vertical_exaggeration = 10)  |>
#'  plot_3d(background="brown", vertical_exaggeration = 4)
#'
#'#Lower the frequency for larger, smoother clouds
#'render_clouds(frequency = 0.001, clear_clouds = T)
#'render_snapshot()
#'#Increase the frequency for more broken clouds
#'render_clouds(frequency = 0.05, clear_clouds = T)
#'render_snapshot()
#'#Increase the fractal level for fluffier, bumpier clouds
#'render_clouds(fractal_levels = 32, clear_clouds = T)
#'render_snapshot()
#'#Decrease the fractal level for more smoother, continuous clouds
#'render_clouds(fractal_levels = 4, clear_clouds = T)
#'render_snapshot()
#'#Increase the cloud cover
#'render_clouds(cloud_cover=0.8, clear_clouds = T)
#'render_snapshot()
#'#Decrease the cloud cover
#'render_clouds(cloud_cover=0.2, clear_clouds = T)
#'render_snapshot()
#'#Change the altitude range of the clouds
#'render_clouds(start_altitude=2000,end_altitude = 4000, clear_clouds = T)
#'render_snapshot()
#'#Increase the number of layers
#'render_clouds(start_altitude=2000,end_altitude = 4000, layers = 20,
#'              clear_clouds = T)
#'render_snapshot()
#'#Change the sun angle and altitude, and increase the attenuation for darker clouds
#'render_clouds(sun_angle=45, sun_altitude= 5, attenuation_coef = 5,
#'              clear_clouds = T)
#'render_snapshot()
#'#The cloud layers automatically follow the shaped heightmap's NA mask
#'montereybay_spatial  |>
#'  sphere_shade(vertical_exaggeration = 10)  |>
#'  plot_3d(background="darkred", vertical_exaggeration = 4, base_shape="hex")
#'render_clouds(seed=3, clear_clouds = T)
#'render_camera(zoom=0.65)
#'render_snapshot()
render_clouds = function(
  start_altitude = 1000,
  end_altitude = 2000,
  sun_altitude = 10,
  sun_angle = 315,
  time = 0,
  cloud_cover = 0.5,
  layers = 10,
  offset_x = 0,
  offset_y = 0,
  scale_x = 1,
  scale_y = 1,
  scale_z = 1,
  frequency = 0.005,
  fractal_levels = 16,
  attenuation_coef = 1,
  seed = 1,
  clear_clouds = FALSE,
  zscale = 1,
  vertical_exaggeration = 1,
  heightmap = NULL,
  datetime = NULL,
  cloud_source = NULL,
  cloud_source_type = "fraction",
  billow_texture = "uniform"
) {
  if (
    is.null(datetime) &&
      (inherits(start_altitude, "POSIXt") || is.character(start_altitude))
  ) {
    datetime = start_altitude
    start_altitude = 1000
  }
  if (!is.null(cloud_source) && is.null(datetime)) {
    stop(
      "Supply `datetime` with `cloud_source` to refine GOES clouds.",
      call. = FALSE
    )
  }
  if (is.null(datetime) && !identical(billow_texture, "uniform")) {
    stop("Supply `datetime` to use satellite billow textures.", call. = FALSE)
  }
  cloud_source_type = match.arg(cloud_source_type, c("fraction", "sen2cor"))
  sun_angle_missing = missing(sun_angle)
  if (all(length(find.package("ambient", quiet = TRUE)) == 0)) {
    stop("`render_clouds()` requires the `ambient` package to be installed")
  }
  validate_cloud_parameters(
    start_altitude = start_altitude,
    end_altitude = end_altitude,
    layers = layers,
    sun_altitude = if (is.null(datetime)) sun_altitude
  )
  if (start_altitude > end_altitude) {
    temp_alt = start_altitude
    start_altitude = end_altitude
    end_altitude = temp_alt
  }
  if (clear_clouds && is.null(datetime)) {
    if (length(get_scene_context_value("goes_cloud_volumes"))) {
      assign("goes_cloud_volumes", NULL, envir = ray_cache_scene_envir)
      cache_scene_cache(NULL)
      clear_scene_zaxis_data("cloud")
    }
    rgl::pop3d(tag = c("floating_overlay", "floating_overlay_tris"))
    if (missing(heightmap) && is.null(get_scene_heightmap(default = NULL))) {
      return(invisible())
    }
  }
  zscale = resolve_scene_render_effective_zscale(
    zscale = zscale,
    zscale_missing = missing(zscale),
    vertical_exaggeration = vertical_exaggeration,
    vertical_exaggeration_missing = missing(vertical_exaggeration),
    caller = "render_clouds"
  )
  heightmap = resolve_scene_render_heightmap(
    heightmap,
    caller = "render_clouds"
  )
  if (is.null(heightmap)) {
    stop(
      "No heightmap found. Call `plot_3d()` or `plot_gg()` first, or pass `heightmap` explicitly."
    )
  }
  if (!is.null(datetime)) {
    return(invisible(render_goes_clouds(
      datetime,
      heightmap,
      zscale,
      start_altitude,
      end_altitude,
      layers[1],
      seed,
      clear_clouds,
      cloud_source,
      cloud_source_type,
      billow_texture
    )))
  }
  time = -time
  sun_angle = sun_angle + 180
  scale_layers = layers / (end_altitude - start_altitude)
  scene_aspect = get_scene_geographic_aspect()
  if (
    isTRUE(sun_angle_missing) &&
      isTRUE(scene_aspect$active) &&
      is.finite(scene_aspect$north_rotation)
  ) {
    sun_angle = sun_angle + scene_aspect$north_rotation
  }
  if (cloud_cover < 0 || cloud_cover > 1) {
    stop("`cloud_cover` must be between zero and one.")
  }
  alpha_coef = 1 - 1 / cloud_cover
  layers = layers[1]

  # Use layer boundaries; render at the UPPER boundary so the final quad is at end_altitude
  altitudes = seq(start_altitude, end_altitude, length.out = layers + 1)
  cache_altitude_zaxis_data(
    source = "cloud",
    altitude = altitudes,
    scene_altitude = altitudes,
    label = "cloud"
  )
  attenuation_coef = attenuation_coef / layers

  if (sun_altitude != 90) {
    scaled_angle = zscale * tanpi(sun_altitude / 180)
    sun_altitude = atan(scaled_angle) * 180 / pi
  }

  for (i in seq_len(layers)) {
    local_start = (altitudes[i] - start_altitude) * scale_layers
    # For the top slice: no shading above → end == start and coef == 0
    is_top = (i == layers)
    local_end = if (is_top) {
      local_start
    } else {
      (end_altitude - start_altitude) * scale_layers
    }
    local_coef = if (is_top) 0 else attenuation_coef

    render_floating_overlay(
      generate_cloud_layer(
        heightmap,
        coef = local_coef,
        start_altitude = local_start,
        end_altitude = local_end,
        time = time,
        sun_altitude = sun_altitude,
        alpha_coef = alpha_coef,
        sun_angle = sun_angle,
        levels = fractal_levels,
        offset_x = offset_x,
        offset_y = offset_y,
        scale_x = scale_x,
        scale_y = scale_y,
        scale_z = scale_z,
        seed = seed,
        freq = frequency,
        geographic_aspect = scene_aspect
      ),
      # Render at the upper boundary so the last slice sits at the true top
      altitudes[i + 1],
      heightmap = heightmap,
      zscale = zscale,
      vertical_exaggeration = 1
    )
  }
}


#' Calculate a single raymarched cloud layer (top-aligned with render_clouds)
#'
#' @return image array
#' @keywords internal
raymarch_cloud_layer = function(
  heightmap,
  sun_altitude = 90,
  sun_angle = 315,
  levels = 8,
  start_noise = 0,
  end_noise = 10,
  start_altitude_real = 0,
  end_altitude_real = 0,
  time = 0,
  alpha_coef = 0.8,
  layers = 10,
  offset_x = 0,
  offset_y = 0,
  scale_x = 1,
  scale_y = 1,
  scale_z = 1,
  step = 100,
  freq = 0.01 / 2,
  coef = 0.05,
  seed = 1,
  geographic_aspect = identity_geographic_aspect()
) {
  aspect = normalize_geographic_aspect(geographic_aspect)
  ray_d = c(
    cospi(sun_altitude / 180) * cospi(sun_angle / 180),
    sinpi(sun_altitude / 180),
    cospi(sun_altitude / 180) * sinpi(sun_angle / 180)
  )
  ray_d[1] = ray_d[1] / aspect$scale[["x"]]
  ray_d[3] = ray_d[3] / aspect$scale[["z"]]
  scale_x = scale_x / aspect$scale[["x"]]
  scale_y = scale_y / aspect$scale[["z"]]
  nrow = nrow(heightmap)
  ncol = ncol(heightmap)
  xyz = as.matrix(expand.grid(
    x = 1:nrow - offset_x,
    y = 0,
    z = 1:ncol + offset_y
  ))

  if (ray_d[2] <= 0) {
    stop("Zero/negative sun altitudes are not valid")
  }
  real_step = 1 / ray_d[2]

  # Per-pixel entry altitude into the cloud column (clamped into [base, top])
  local_start = pmin(pmax(start_altitude_real, heightmap), end_altitude_real)

  # Map physical thickness (above local_start) to discrete noise steps.
  # Use floor() to match the render loop's exclusive upper bound, and clamp to global budget.
  total_budget_global = max(0L, as.integer(round(end_noise - start_noise)))
  denom = (end_altitude_real - start_altitude_real)
  scale_layers_local = if (denom > 0) (end_noise - start_noise) / denom else 1

  thickness = pmax(end_altitude_real - local_start, 0)
  thickness_steps = thickness * scale_layers_local

  # Critical: floor() (not ceiling) + clamp to the global budget
  max_steps_mat = pmin(
    total_budget_global,
    pmax(0L, as.integer(floor(thickness_steps + 1e-12)))
  )

  # Marching parameter to lift positions up to local_start along the ray
  t_mat = (local_start - heightmap) / ray_d[2]

  # Offset x/z to the local start plane
  xyz[, 1] = xyz[, 1] + ray_d[1] * t_mat
  xyz[, 2] = 0
  xyz[, 3] = xyz[, 3] - ray_d[3] * t_mat

  atten = matrix(1, nrow, ncol)
  noise_height = start_noise
  inc = 0

  while (noise_height < end_noise) {
    active_mask = (inc < max_steps_mat)
    if (!any(active_mask)) {
      break
    }

    trans_mat = scales::rescale(
      gen_fractal_perlin(
        ray_d = ray_d,
        xyz = xyz,
        t_mat = t_mat,
        altitude = noise_height,
        levels = levels,
        inc = inc,
        seed = seed,
        freq = freq,
        time = time,
        scale_x = scale_x,
        scale_y = scale_y,
        scale_z = scale_z
      ),
      to = c(alpha_coef, 1.0)
    )

    trans_mat[!active_mask] = 0
    trans_mat[is.na(trans_mat)] = 0
    trans_mat[trans_mat < 0] = 0

    atten = atten * (1 - coef * trans_mat)

    noise_height = noise_height + 1
    t_mat = t_mat + real_step
    inc = inc + 1
    if (step == 0) break
  }

  atten[atten < 0] = 0
  return(atten)
}


#'@title Cloud Shade
#'
#'@description Render shadows from the 3D floating cloud layer on the ground. Use this function
#'to add shadows to the map with the [add_shadow()] function.
#'
#'For realistic results, argument should match those passed to [render_clouds()]. The exception to this
#'is `attenuation_coef`, which can be used to adjust the darkness of the resulting shadows.
#'
#'@param heightmap A two-dimensional matrix, where each entry in the matrix is the elevation at that point. This is used by [render_clouds()] to
#'calculate the regions the clouds should be rendered in.
#'@param start_altitude Default `1000`. The bottom of the cloud layer.
#'@param end_altitude Default `2000`. The top of the cloud layer.
#'@param sun_altitude Default `10`. The angle, in degrees (as measured from the horizon) from which the light originates.
#'@param sun_angle Default `315` (NW). The angle, in degrees, around the matrix from which the light originates. Zero degrees is North, increasing clockwise
#'@param time Default `0`. Advance this to make the clouds evolve and change in shape.
#'@param cloud_cover Default `0.5`. The percentage of cloud cover.
#'@param layers Default `90`. The number of layers to render the cloud layer.
#'@param offset_x Default `0`. Change this to move the cloud layer sideways.
#'@param offset_y Default `0`. Change this to move the cloud layer backwards and forward
#'@param scale_x Default `1`. Scale the fractal pattern in the x direction.
#'@param scale_y Default `1`. Scale the fractal pattern in the y direction.
#'@param scale_z Default `1`. Scale the fractal pattern in the z (altitude) direction. (automatically calculated). Scale the fractal pattern in the z (vertical) direction. s.
#'@param frequency Default `0.005`. The base frequency of the noise used to calculate the fractal cloud structure.
#'@param fractal_levels Default `16`. The fractal dimension used to calculate the noise. Higher values give more fine structure, but take longer to calculate.
#'@param attenuation_coef Default `1`. Amount of attenuation in the cloud (higher numbers give darker shadows). This value is automatically scaled to account for increasing the number of layers.
#'@param seed Default `1`. Random seed used to generate clouds.
#'@param zscale Default `1`. The ratio between the x and y spacing (which are assumed to be equal) and the z axis. For example, if the elevation levels are in units
#'of 1 meter and the grid values are separated by 10 meters, `zscale` would be 10.
#'@param vertical_exaggeration Default `1`. One-off multiplier applied to the
#'effective visual relief for this call. Values greater than `1` increase
#'apparent relief and values between `0` and `1` flatten it. This does not
#'update cached `zscale` metadata.
#'@param geographic_aspect Default `TRUE`. Correct unequal metric x/y cell
#'spacing in the cloud noise and shadow ray march.
#'@param extent Default `NULL`. Spatial extent for a matrix heightmap.
#'@param crs Default `NULL`. CRS to assign to the input before calculating
#'metric cell spacing.
#'@return A 2D shadow matrix.
#'@export
#'@examplesIf interactive() || identical(Sys.getenv("IN_PKGDOWN"), "true")
#'#Render clouds with cloud shadows on the ground
#'montereybay_spatial  |>
#'  sphere_shade(vertical_exaggeration = 20)  |>
#'  add_shadow(cloud_shade(vertical_exaggeration = 4), 0.0) |>
#'  plot_3d(background="darkred", vertical_exaggeration = 4)
#'render_camera(theta=-65, phi = 25, zoom = 0.45, fov = 80)
#'render_clouds()
#'render_snapshot()
#'#Adjust the light direction for shadows and increase the attenuation for darker clouds
#'montereybay_spatial  |>
#'  sphere_shade(vertical_exaggeration = 20)  |>
#'  add_shadow(cloud_shade(vertical_exaggeration = 4, sun_altitude=20, attenuation_coef = 3), 0.0) |>
#'  plot_3d(background="darkred", vertical_exaggeration = 4)
#'render_camera(theta=-65, phi = 25, zoom = 0.45, fov = 80)
#'render_clouds()
#'render_snapshot()
cloud_shade = function(
  heightmap,
  start_altitude = 1000,
  end_altitude = 2000,
  sun_altitude = 90,
  sun_angle = 315,
  time = 0,
  cloud_cover = 0.5,
  layers = 10,
  offset_x = 0,
  offset_y = 0,
  scale_x = 1,
  scale_y = 1,
  scale_z = 1,
  frequency = 0.005,
  fractal_levels = 16,
  attenuation_coef = 1,
  seed = 1,
  zscale = 1,
  vertical_exaggeration = 1,
  geographic_aspect = TRUE,
  extent = NULL,
  crs = NULL
) {
  sun_angle_missing = missing(sun_angle)
  validate_cloud_parameters(
    start_altitude = start_altitude,
    end_altitude = end_altitude,
    layers = layers,
    sun_altitude = sun_altitude
  )
  heightmap_missing = missing(heightmap)
  extent_missing = missing(extent)
  crs_missing = missing(crs)
  heightmap_cache_label = format_scene_cache_label(deparse(substitute(
    heightmap
  )))
  zscale_cache_input_label = format_scene_cache_label(deparse(substitute(
    zscale
  )))
  heightmap_auto_zscale = NA_real_
  if (heightmap_missing) {
    resolved_heightmap = resolve_hillshade_heightmap(
      heightmap_missing = TRUE,
      caller = "cloud_shade"
    )
    heightmap = resolved_heightmap$heightmap
    allow_scene_zscale_cache = identical(resolved_heightmap$source, "scene")
    if (extent_missing) {
      extent = if (identical(resolved_heightmap$source, "scene")) {
        get_scene_extent(default = NULL)
      } else {
        get_hillshade_extent(default = NULL)
      }
    }
    if (crs_missing) {
      crs = if (identical(resolved_heightmap$source, "scene")) {
        get_scene_crs(default = NULL)
      } else {
        get_hillshade_crs(default = NULL)
      }
    }
  } else {
    allow_scene_zscale_cache = FALSE
  }
  heightmap_info = coerce_plot_3d_heightmap(
    heightmap,
    extent = extent,
    crs = crs,
    geographic_aspect = geographic_aspect
  )
  heightmap = heightmap_info$heightmap
  heightmap_auto_zscale = heightmap_info$zscale
  if (heightmap_missing) {
    heightmap_info$geographic_aspect = resolve_cached_geographic_aspect(
      source = resolved_heightmap$source,
      geographic_aspect = geographic_aspect,
      fallback = heightmap_info$geographic_aspect
    )
    if (is.finite(heightmap_info$geographic_aspect$mean_cell_meters)) {
      heightmap_auto_zscale = heightmap_info$geographic_aspect$mean_cell_meters
    }
  } else {
    cache_hillshade_input_context(heightmap_info, label = heightmap_cache_label)
  }
  attr(heightmap, "rayshader_geographic_aspect") =
    heightmap_info$geographic_aspect
  if (!is.matrix(heightmap)) {
    stop("`heightmap` must be a matrix.", call. = FALSE)
  }
  resolved_zscale = resolve_hillshade_zscale(
    zscale = zscale,
    zscale_missing = missing(zscale),
    caller = "cloud_shade",
    auto_zscale = heightmap_auto_zscale,
    allow_hillshade_cache = heightmap_missing,
    allow_scene_cache = allow_scene_zscale_cache
  )
  zscale = resolved_zscale$zscale
  zscale_cache_label = switch(
    resolved_zscale$source,
    explicit = zscale_cache_input_label,
    auto = format_scene_cache_label(sprintf(
      "%s_auto_zscale",
      heightmap_cache_label
    )),
    hillshade = resolved_zscale$label,
    scene = resolved_zscale$label,
    NULL
  )
  cache_hillshade_zscale(zscale, label = zscale_cache_label)
  zscale = apply_vertical_exaggeration(
    zscale = zscale,
    vertical_exaggeration = vertical_exaggeration,
    caller = "cloud_shade"
  )
  if (
    isTRUE(sun_angle_missing) &&
      isTRUE(heightmap_info$geographic_aspect$active) &&
      is.finite(heightmap_info$geographic_aspect$north_rotation)
  ) {
    sun_angle = sun_angle + heightmap_info$geographic_aspect$north_rotation
  }
  time = -time
  if (start_altitude > end_altitude) {
    temp_alt = start_altitude
    start_altitude = end_altitude
    end_altitude = temp_alt
  }
  if (end_altitude != start_altitude) {
    scale_layers = layers / (end_altitude - start_altitude)
  } else {
    scale_layers = 1
    layers = 1
  }
  if (all(length(find.package("ambient", quiet = TRUE)) == 0)) {
    stop("`render_clouds()` requires the `ambient` package to be installed")
  }
  if (cloud_cover < 0 || cloud_cover > 1) {
    stop("`cloud_cover` must be between zero and one.")
  }
  sun_angle = sun_angle + 180
  alpha_coef = 1 - 1 / cloud_cover
  layers = layers[1]

  attenuation_coef = attenuation_coef / layers
  if (layers == 1) {
    end_altitude = start_altitude
  }
  if (sun_altitude != 90) {
    scaled_angle = zscale * tanpi(sun_altitude / 180)
    sun_altitude = atan(scaled_angle) * 180 / pi
  }

  # IMPORTANT: keep units consistent with heightmap/zscale
  start_altitude_scaled = start_altitude / zscale
  end_altitude_scaled = end_altitude / zscale

  return(t(raymarch_cloud_layer(
    heightmap = heightmap / zscale,
    coef = attenuation_coef,
    start_noise = 0,
    end_noise = (end_altitude - start_altitude) * scale_layers,
    start_altitude_real = start_altitude_scaled,
    end_altitude_real = end_altitude_scaled,
    time = time,
    sun_altitude = sun_altitude,
    alpha_coef = alpha_coef,
    sun_angle = sun_angle,
    levels = fractal_levels,
    layers = layers,
    offset_x = offset_x,
    offset_y = offset_y,
    scale_x = scale_x,
    scale_y = scale_y,
    scale_z = scale_z,
    seed = seed,
    freq = frequency,
    geographic_aspect = heightmap_info$geographic_aspect
  )))
}
#'@param vertical_exaggeration Default `1`. Multiplier applied to the effective visual relief. If omitted, rayshader uses the cached scene value from [plot_3d()] or [plot_gg()] when available; pass explicitly to override for this call.
