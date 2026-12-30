#' @param footprint Cloud fractions in raster order, with NA for missing data.
#' @param grid Horizontal sampling grid.
#' @param spacing Physical x and y cell spacing in metres.
#' @param width Exterior rim e-folding distance in metres.
#' @param red Default `NULL`. Fine co-registered daylight reflectance.
#' @return Adjusted footprint, distance from the exterior, taper and count of softened cells.
#' @keywords internal
#' @noRd
cloud_footprint_edges = function(footprint, grid, spacing, width, red = NULL) {
  # Distances in an auxiliary metric grid also work for geographic terrain.
  spacing = rep_len(spacing, 2L)
  metric = terra::rast(
    ncols = ncol(grid),
    nrows = nrow(grid),
    xmin = 0,
    ymin = 0,
    xmax = ncol(grid) * spacing[1],
    ymax = nrow(grid) * spacing[2],
    crs = "local"
  )
  values_at = function(r) terra::values(r, mat = FALSE)
  raster_of = function(v) terra::setValues(metric, v)
  known = is.finite(footprint)
  cloud = known & footprint >= .5
  low = known & !cloud
  initial = footprint
  clear = known & footprint <= 0
  short = rep(FALSE, length(known))
  if (any(low) && any(cloud)) {
    # Eight-connected low-cover components touching the frame or unknown data
    # are exterior. An enclosed opening under 0.25 km² gets a shorter rim.
    patch = values_at(terra::patches(
      raster_of(ifelse(low, 1, NA)),
      directions = 8
    ))
    border = matrix(FALSE, nrow(grid), ncol(grid))
    border[c(1, nrow(grid)), ] = TRUE
    border[, c(1, ncol(grid))] = TRUE
    touches = as.vector(t(border))
    if (any(!known)) {
      touches = touches |
        values_at(terra::focal(
          raster_of(!known),
          3,
          fun = "max",
          fillvalue = 0
        )) >
          0
    }
    counts = tabulate(as.integer(patch[low]))
    small = setdiff(
      which(counts > 0 & counts * prod(spacing) <= 250000),
      unique(patch[touches & low])
    )
    short = low & patch %in% small
    if (any(short) && !is.null(red)) {
      # A bright hole must resemble its immediate cloudy surroundings AND be
      # appreciably brighter than the clear background. Coarse ABI red cannot
      # resolve a pinhole, so only use an independently supplied fine band.
      background = stats::median(red[clear & !short], na.rm = TRUE)
      if (is.finite(background)) {
        ring = values_at(terra::focal(
          raster_of(ifelse(cloud, red, NA_real_)),
          5,
          fun = "mean",
          na.rm = TRUE
        ))
        observed = which(
          short & is.finite(red) & is.finite(ring) & ring > background + .05
        )
        confidence = pmin(
          1,
          pmax(
            0,
            ((red[observed] - background) /
              (ring[observed] - background) -
              .55) /
              .35
          )
        )
        footprint[observed] = pmax(footprint[observed], .95 * confidence)
      }
    }
  }
  distance_to = function(cells) {
    if (!any(cells)) {
      return(rep(Inf, length(cells)))
    }
    pmax(
      0,
      values_at(terra::distance(
        raster_of(ifelse(cells, 1, NA_real_)),
        unit = "m"
      )) -
        min(spacing) / 2
    )
  }
  outside = distance_to(clear & !short)
  # Apply the exterior distance separately, so an internal gap cannot cut a
  # several-hundred-metre depression into an otherwise thick cloud bank.
  inside = distance_to(short & footprint < .5)
  active = known & footprint > 0
  gain = numeric(length(known))
  if (any(active)) {
    patches = values_at(terra::patches(
      raster_of(ifelse(active, 1, NA)),
      directions = 8
    ))[active]
    d = pmax(min(spacing) / 2 * footprint[active], outside[active])
    radii = tapply(d, patches, max)
    local = pmin(width, unname(radii[as.character(patches)]) / 3)
    ext_gain = pmin(1, -expm1(-d / local) / -expm1(-3))
    int_gain = pmin(
      1,
      -expm1(
        -pmax(min(spacing) / 2 * footprint[active], inside[active]) /
          min(width, max(min(spacing), width / 5))
      ) /
        -expm1(-3)
    )
    gain[active] = ext_gain * int_gain
  }
  list(
    footprint = footprint,
    gain = gain,
    distance_m = outside,
    softened = sum(footprint > initial, na.rm = TRUE)
  )
}

#' @param cover Sen2Cor class 10 area in each render cell.
#' @param grid Scene template and horizontal grid spacing in metres.
#' @param red Matched fine reflectance on the render grid, or NULL.
#' @return Relative extinction within the thin layer and whether reflectance contributed.
#' @keywords internal
#' @noRd
cloud_cirrus_profile = function(cover, grid, red) {
  profile = list(weight = cover, guided = FALSE)
  if (!any(cover > 0)) {
    return(profile)
  }
  # Soften the boundary inside the observed footprint. The connected-cloud
  # taper shortens for narrow wisps and does not treat the image edge as sky.
  rim = cloud_footprint_edges(cover, grid$template, grid$spacing_xy, 375)
  profile$weight = cover * rim$gain
  if (is.null(red)) {
    return(profile)
  }
  # Estimate relative contrast only from fully classified cirrus, avoiding
  # bright neighbouring cumulus in mixed pixels. Brightness is a visual cue.
  interior = red[cover >= .999 & is.finite(red)]
  if (length(interior) < 64L) {
    return(profile)
  }
  limits = stats::quantile(interior, c(.05, .95), names = FALSE)
  if (diff(limits) < .005) {
    return(profile)
  }
  use = which(cover > 0 & is.finite(red))
  signal = pmin(1, pmax(0, (red[use] - limits[1]) / diff(limits)))
  profile$weight[use] = profile$weight[use] * (.3 + .7 * signal)
  profile$guided = TRUE
  profile
}

#' @param footprint Cloud fraction on the reconstruction grid.
#' @param grid Terrain raster defining cloud connectivity.
#' @param native Native optical-depth pixel ID for each column.
#' @param opacity Native optical depth and flags indicating which columns have a retrieval.
#' @param core Same-scan red brightness relative to the clear background.
#' @return Estimated depths for unmeasured cloudy columns, with NA elsewhere.
#' @keywords internal
#' @noRd
cloud_depth_from_red = function(footprint, grid, native, opacity, core) {
  inferred = rep(NA_real_, length(footprint))
  cloud = is.finite(footprint) & footprint > 0
  donors = which(cloud & is.finite(core) & opacity$measured & is.finite(native))
  gaps = which(cloud & is.finite(core) & !opacity$measured)
  if (!length(gaps) || length(unique(native[donors])) < 12L) {
    return(inferred)
  }

  patches = terra::values(
    terra::patches(
      terra::setValues(grid, ifelse(cloud, 1, NA_real_)),
      directions = 8
    ),
    mat = FALSE
  )
  for (id in intersect(unique(patches[gaps]), unique(patches[donors]))) {
    d = donors[patches[donors] == id]
    # Each independent depth pixel gets one vote even where the render grid
    # oversamples the ABI product. Compare median red with its retrieved depth.
    pixels = split(d, native[d])
    if (length(pixels) < 12L) {
      next
    }
    red = vapply(pixels, function(i) stats::median(core[i]), numeric(1))
    depth = opacity$tau[vapply(pixels, "[", integer(1), 1L)]
    # A monotone brightness proxy needs both contrast and a positive relation
    # within this cloud. Retain nominal depth for ambiguous or separate decks.
    if (
      diff(range(red)) < .05 ||
        diff(range(depth)) == 0 ||
        stats::cor(red, depth, method = "spearman") < .5
    ) {
      next
    }
    order_red = order(red)
    fit = stats::isoreg(red[order_red], depth[order_red])
    use = gaps[patches[gaps] == id]
    # Clamp to the fitted end values outside observed reflectance support.
    inferred[use] = stats::approx(
      fit$x,
      fit$yf,
      core[use],
      rule = 2,
      ties = mean
    )$y
  }
  inferred
}

#' @param footprint Fine cloud fraction in terrain raster order.
#' @param grid Terrain grid defining cloud connectivity.
#' @param observed ABI geometry, native pixel IDs and navigated coordinates.
#' @param opacity Native in-cloud optical depth and retrieval availability.
#' @return Smooth depth within each connected cloud, NA away from measured support.
#' @keywords internal
#' @noRd
cloud_native_depth = function(footprint, grid, observed, opacity) {
  measured = which(footprint > 0 & opacity$measured & is.finite(observed$cells))
  result = rep(NA_real_, length(footprint))
  if (!length(measured)) {
    return(result)
  }
  patch = terra::values(
    terra::patches(
      terra::setValues(
        grid,
        ifelse(is.finite(footprint) & footprint > 0, 1, NA_real_)
      ),
      directions = 8
    ),
    mat = FALSE
  )[measured]
  native = observed$geometry
  cell = observed$cells[measured]
  stride = terra::ncell(native) + 1
  keys = patch * stride + cell
  first = !duplicated(keys)
  keys = keys[first]
  depth = opacity$tau[measured[first]]
  center = terra::xyFromCell(native, cell)
  offset = sweep(
    observed$xy[measured, , drop = FALSE] - center,
    2,
    terra::res(native),
    "/"
  )
  rc = terra::rowColFromCell(native, cell)
  total = weights = numeric(length(cell))
  for (row in -2:2) {
    for (col in -2:2) {
      # Compact radial weights give a smooth surface between ABI cell centres.
      # Only native pixels observed in this same cloud can influence its surface.
      radius = sqrt((offset[, 1] - col)^2 + (offset[, 2] + row)^2) / 1.65
      neighbor = terra::cellFromRowCol(native, rc[, 1] + row, rc[, 2] + col)
      idx = match(patch * stride + neighbor, keys)
      use = which(radius < 1 & !is.na(idx))
      r = radius[use]
      w = (1 - r)^4 * (1 + 4 * r)
      total[use] = total[use] + w * depth[idx[use]]
      weights[use] = weights[use] + w
    }
  }
  result[measured] = ifelse(weights > 0, total / weights, opacity$tau[measured])
  result
}

#' @param grid Terrain and geographic scene grid.
#' @param footprint Fractional satellite cover after enclosed-gap treatment.
#' @param edge Edge taper and distance to the exterior clear area.
#' @param opacity In-cloud optical depths and retrieval flags.
#' @param native ABI optical-depth cell indices.
#' @param core Normalized same-scan red signal, NA where unusable.
#' @param height Quality-screened cloud-top height above sea level in metres.
#' @param model HRRR slab optical depths and ranges, or NULL.
#' @param base Nominal base above terrain.
#' @param top Nominal top above terrain.
#' @param zscale Metres per vertical scene unit.
#' @param layers Number of output slabs.
#' @param seed Billow seed.
#' @param texture Fine relief distribution.
#' @param amplitude Relative fine relief amplitude.
#' @param cirrus_tau Default `NULL`. Area-weighted Sen2Cor upper-layer optical depths.
#' @return Combined scattering volume, or NULL for a clear scene.
#' @keywords internal
#' @noRd
reconstruct_cloud_volume = function(
  grid,
  footprint,
  edge,
  opacity,
  native,
  core,
  height,
  model,
  base,
  top,
  zscale,
  layers,
  seed,
  texture,
  amplitude,
  cirrus_tau = NULL
) {
  n = length(footprint)
  support = ifelse(is.finite(footprint) & is.finite(grid$ground), footprint, 0)
  model_tau = if (is.null(model)) numeric(n) else model$tau
  nominal = top - base
  # Keep the model condensate budget. Add only the residual
  # optical depth, preserving native measured totals where the model permits.
  target = opacity$tau * support
  weight = support * edge$gain^2
  smooth = is.finite(opacity$smooth)
  weight[smooth] = weight[smooth] * pmax(.015, opacity$smooth[smooth])
  bright = is.finite(core)
  weight[bright] = weight[bright] * (.015 + core[bright]^3)
  added = pmax(0, target - model_tau) * edge$gain^2
  measured = which(opacity$measured & support > 0 & is.finite(native))
  if (length(measured)) {
    id = native[measured]
    totals = rowsum(
      cbind(
        budget = target[measured] - model_tau[measured],
        weight = weight[measured]
      ),
      id
    )
    gains = pmax(0, totals[, "budget"]) / pmax(1e-30, totals[, "weight"])
    added[measured] = weight[measured] * gains[match(id, rownames(totals))]
  }
  active = which(added > 0)
  slabs = model$slabs
  bounds = model$bounds
  if (length(cirrus_tau) && any(cirrus_tau > 0)) {
    # SCL provides neither ice mass nor height. Only add the missing upper
    # cloud budget. Keep low clouds and the model's original heights intact.
    for (k in which(bounds[, 1] >= 6000)) {
      cirrus_tau = pmax(0, cirrus_tau - slabs[[k]])
    }
    cirrus_tau[!is.finite(grid$ground) | grid$source_ground >= 10000] = 0
    if (any(cirrus_tau > 0)) {
      slabs[[length(slabs) + 1L]] = cirrus_tau
      bounds = rbind(bounds, c(9000, 10000))
    }
  }
  if (!length(active) && !length(slabs)) {
    return(NULL)
  }
  # HRRR supplies the vertical prior. Match the satellite cap in physical
  # ASL before applying scene curvature, exaggeration, or fine displacement.
  bottom = grid$ground + base
  if (!is.null(model)) {
    use = which(model_tau > .15)
    bottom[use] = grid$ground[use] +
      pmax(60, model$mean_asl[use] - grid$source_ground[use] - nominal / 2)
  }
  # Estimate the lower boundary in physical metres before binning, so the
  # same correction applies to the model and any added satellite extinction.
  floor_fit = cloud_floor_fit(grid, model, height, added)
  if (length(floor_fit$use)) {
    use = floor_fit$use
    lower = grid$ground[use] + grid$floor_agl[use]
    # A higher, separate satellite layer can sit well above the lowest deck.
    bottom[use] = ifelse(model_tau[use] > .15, pmax(bottom[use], lower), lower)
  }
  broad = rep(nominal, n)
  anchored = which(is.finite(height) & height > grid$source_ground)
  if (length(anchored)) {
    observed_thickness = pmax(
      100,
      height[anchored] -
        grid$source_ground[anchored] +
        grid$ground[anchored] -
        bottom[anchored]
    )
    # A partial ABI height stencil blends continuously into the height
    # this column would have without a retrieval. An abrupt switch at the
    # edge of a 10 km ACHA pixel makes a false vertical wall and shadow.
    weight = if (is.null(grid$height_weight)) {
      1
    } else {
      grid$height_weight[anchored]
    }
    broad[anchored] = nominal + weight * (observed_thickness - nominal)
  }
  # The broad anomaly varies within a connected cloud at the native COD scale.
  # Apply the km-scale shoulder only where a measured gradient supports it.
  broad[smooth] = pmax(
    100,
    broad[smooth] +
      850 * tanh(log(pmax(1, opacity$smooth[smooth]) / 13.2)) -
      350 * exp(-edge$distance_m[smooth] / 2200)
  )
  # A single red channel provides a bounded visual prior below the top-height
  # retrieval resolution. The scale of fine displacement stays in metres.
  broad[bright] = pmax(
    .1 * nominal,
    broad[bright] + min(700, .7 * nominal) * (2 * core[bright] - 1)
  )
  depth = numeric(n)
  if (length(active)) {
    xy = grid$metres[active, , drop = FALSE]
    t = if (is.matrix(texture)) texture[active, , drop = FALSE] else texture
    fine = cloud_billow_multiplier(xy, grid$spacing_m, seed, t)
    if (grid$spacing_m < 120) {
      mod = .55 +
        .45 *
          tanh(
            4 *
              ambient::gen_perlin(
                xy[, 1],
                xy[, 2],
                frequency = 1 / 1250,
                seed = seed + 880L
              )
          )
      fine = fine *
        (1 +
          .7 *
            mod *
            ambient::gen_perlin(
              xy[, 1],
              xy[, 2],
              frequency = 1 / 240,
              seed = seed + 240L
            ))
    }
    relief = amplitude * nominal * (fine - 1)
    depth[active] = sqrt(support[active]) *
      edge$gain[active] *
      (broad[active] + pmax(relief, -.8 * broad[active]))
  }
  extent = c(bottom[active], bottom[active] + depth[active])
  shift = grid$ground - grid$source_ground
  for (k in seq_along(slabs)) {
    use = slabs[[k]] > 0
    extent = c(
      extent,
      min(pmax(grid$source_ground[use], bounds[k, 1]) + shift[use]),
      max(bounds[k, 2] + shift[use])
    )
  }
  limits = range(extent, finite = TRUE)
  levels = seq(limits[1], limits[2], length.out = layers + 1L)
  dz = diff(limits) / layers / zscale
  density = array(0, c(grid$nx, layers, grid$nz))
  # The cubic CDF integrates the satellite puff exactly, even at low layer
  # counts. Accumulate HRRR bins by overlap rather than sampling their centers.
  prev = numeric(length(active))
  for (j in seq_len(layers)) {
    u = pmin(1, pmax(0, (levels[j + 1] - bottom[active]) / depth[active]))
    cumulative = u * u * (3 - 2 * u)
    col = numeric(n)
    col[active] = added[active] * (cumulative - prev)
    density[, j, ] = col / dz
    prev = cumulative
  }
  for (k in seq_along(slabs)) {
    use = which(slabs[[k]] > 0)
    lo = pmax(bounds[k, 1], grid$source_ground[use]) + shift[use]
    hi = bounds[k, 2] + shift[use]
    if (length(floor_fit$use) && k <= length(model$slabs)) {
      # Affinely compress only the first continuous deck toward its own
      # top. The overlap fractions below still integrate to one per slab.
      cap = floor_fit$cap[use]
      move = which(hi <= cap & floor_fit$scale[use] < 1)
      scale = floor_fit$scale[use[move]]
      lo[move] = cap[move] - (cap[move] - lo[move]) * scale
      hi[move] = cap[move] - (cap[move] - hi[move]) * scale
    }
    rows = (use - 1L) %% grid$nx + 1L
    cols = (use - 1L) %/% grid$nx + 1L
    for (j in which(
      utils::head(levels, -1) < max(hi) & utils::tail(levels, -1) > min(lo)
    )) {
      fraction = pmax(0, pmin(hi, levels[j + 1]) - pmax(lo, levels[j])) /
        (hi - lo)
      index = cbind(rows, j, cols)
      density[index] = density[index] + slabs[[k]][use] * fraction / dz
    }
  }
  if (length(floor_fit$use) && layers > 1) {
    # rayrender interpolates between cell centres. Clear both samples
    # bracketing the ground, including on slopes where the second sample
    # may be in the cell above the one containing the diagnosed floor.
    use = floor_fit$use
    step = dz * zscale
    ground = (grid$ground[use] - limits[1]) / step
    base_cell = ground + grid$floor_agl[use] / step
    first = floor(base_cell) + 1L
    empty = floor(base_cell + .5)
    inside = which(ground >= 0)
    empty[inside] = pmax(empty[inside], ceiling(ground[inside] + .5))
    # At most two partially supported cells can be affected. Reassign their
    # integral to the next sample, keeping the last cell in a coarse grid.
    for (j in 0:1) {
      move = which(first + j <= empty & first + j < layers & first >= 1L)
      if (!length(move)) {
        next
      }
      index = cbind(
        (use[move] - 1L) %% grid$nx + 1L,
        first[move] + j,
        (use[move] - 1L) %/% grid$nx + 1L
      )
      above = index
      above[, 2] = above[, 2] + 1L
      density[above] = density[above] + density[index]
      density[index] = 0
    }
  }
  size = c(grid$width[1], diff(limits) / zscale, grid$width[2])
  cloudy = model_tau > 0 | added > 0
  if (length(cirrus_tau)) {
    cloudy = cloudy | cirrus_tau > 0
  }
  list(
    density = density,
    size = size,
    center = c(0, mean(limits) / zscale, 0),
    altitude = limits,
    floor_fraction = length(floor_fit$use) / max(1, sum(cloudy)),
    phase_g = .85,
    measured_relief_used = is.matrix(texture) &&
      amplitude > 0 &&
      any(texture[active, 4:6, drop = FALSE] > 0)
  )
}

#' @param grid Scene terrain and optional HRRR clearance in metres.
#' @param model HRRR extinction profile or NULL.
#' @param height GOES cloud-top height in metres ASL.
#' @param added Satellite optical depth remaining after the model contribution.
#' @return Supported columns and the vertical compression of the lowest model deck.
#' @keywords internal
#' @noRd
cloud_floor_fit = function(grid, model, height, added) {
  agl = grid$floor_agl
  if (is.null(agl)) {
    return(NULL)
  }
  top_agl = height - grid$source_ground
  valid = is.finite(agl) &
    agl > 0 &
    is.finite(grid$ground) &
    (!is.finite(top_agl) | top_agl <= 0 | agl < top_agl)
  # Stop at the first clear gap. A column mean can lie between two decks.
  n = length(agl)
  low = cap = rep(NA_real_, n)
  for (k in seq_along(model$slabs)) {
    lo = model$bounds[k, 1]
    hi = model$bounds[k, 2]
    wet = valid & model$slabs[[k]] > 0
    first = which(wet & is.na(low))
    low[first] = pmax(grid$source_ground[first], lo)
    contiguous = which(wet & (is.na(cap) | cap == lo))
    cap[contiguous] = hi
  }
  # A proposed floor above the first deck may refer to a higher cloud.
  # Retain the original vertical profile in that case, even with a high ABI top.
  floor_asl = grid$source_ground + agl
  supported = ifelse(is.finite(cap), floor_asl < cap, added > 0)
  use = which(valid & supported)
  scale = rep(1, n)
  lift = use[which(low[use] < floor_asl[use])]
  scale[lift] = (cap[lift] - floor_asl[lift]) / (cap[lift] - low[lift])
  list(use = use, cap = cap + (grid$ground - grid$source_ground), scale = scale)
}

#' @param ll Longitude and latitude of the scene centre in degrees.
#' @param time Scan midpoint in UTC.
#' @param satellite_lon ABI projection origin in degrees.
#' @param orbit_height Satellite height above the equator in metres.
#' @param rotation Grid bearing of true north in degrees.
#' @return Solar angles and the scene-space direction toward the nominal GOES satellite.
#' @keywords internal
#' @noRd
cloud_acquisition_geometry = function(
  ll,
  time,
  satellite_lon,
  orbit_height,
  rotation
) {
  rad = pi / 180
  # Apparent solar ecliptic longitude and local sidereal hour angle, relative
  # to J2000. Azimuth is clockwise from true north.
  days = as.numeric(time) / 86400 - 10957.5
  anomaly = (357.529 + .98560028 * days) * rad
  lambda = (280.459 +
    .98564736 * days +
    1.915 * sin(anomaly) +
    .020 * sin(2 * anomaly)) *
    rad
  oblique = (23.439 - .00000036 * days) * rad
  dec = asin(sin(oblique) * sin(lambda))
  hour = (280.46061837 + 360.98564736629 * days + ll[1]) *
    rad -
    atan2(cos(oblique) * sin(lambda), cos(lambda))
  lat = ll[2] * rad
  east = -cos(dec) * sin(hour)
  north = sin(dec) * cos(lat) - cos(dec) * sin(lat) * cos(hour)
  elevation = asin(pmin(
    1,
    pmax(-1, sin(dec) * sin(lat) + cos(dec) * cos(lat) * cos(hour))
  )) /
    rad
  sun = (atan2(east, north) / rad + 360) %% 360
  if (is.null(satellite_lon)) {
    return(list(
      sun_azimuth = sun,
      sun_elevation = elevation,
      sun_direction = (sun + rotation) %% 360
    ))
  }
  # Direction to the nominal equatorial satellite from the WGS84 ellipsoid.
  delta = (satellite_lon - ll[1]) * rad
  a = 6378137
  e2 = .00669437999014
  normal = a / sqrt(1 - e2 * sin(lat)^2)
  orbital = a + orbit_height
  enu = c(
    orbital * sin(delta),
    -orbital * cos(delta) * sin(lat) + normal * e2 * sin(lat) * cos(lat),
    orbital * cos(delta) * cos(lat) - normal * (1 - e2 * sin(lat)^2)
  )
  view = (atan2(enu[1], enu[2]) / rad + 360) %% 360
  zenith = atan2(sqrt(sum(enu[1:2]^2)), enu[3]) / rad
  angle = (view + rotation) * rad
  list(
    sun_azimuth = sun,
    sun_elevation = elevation,
    sun_direction = (sun + rotation) %% 360,
    satellite_azimuth = view,
    satellite_zenith = zenith,
    toward = c(
      -sin(angle) * sin(zenith * rad),
      cos(zenith * rad),
      cos(angle) * sin(zenith * rad)
    )
  )
}
