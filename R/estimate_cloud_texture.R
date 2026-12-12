#' Estimate the spatial texture of cloudy satellite pixels
#'
#' Measure how strongly brightness varies within clouds and how that variation
#' changes with distance. Pass the resulting map to [render_clouds()] to place
#' smooth and billowy regions in the same parts of the scene as the image.
#'
#' @param reflectance Single-band georeferenced raster or file path containing
#' linear positive reflectance. Supply a cloud mask or set ground, clear sky,
#' cloud edges and invalid retrievals to `NA` before analysis. Use a projected CRS with
#' square pixels. Reflectance and reflectance multiplied by a constant give the
#' same estimates.
#' @param window_size Default `3000`. Approximate width of each square analysis
#' window in metres. Each window needs at least 12 pixels per side. Very fine
#' imagery is averaged to at most about 128 pixels per window.
#' @param cloud_mask Default `NULL`. Optional single-band georeferenced binary
#' cloud mask or file path. A value of 1 or TRUE identifies cloud. The mask is
#' aligned to reflectance by area and a one-pixel cloud-edge margin is removed.
#' For Sen2Cor use `scl == 8 | scl == 9` to select medium- and high-probability cloud.
#' @return A georeferenced three-band `SpatRaster`. `contrast` is the standard
#' deviation of detrended reflectance divided by mean reflectance. `range_m` is
#' the first estimated 1/e decorrelation distance in metres. `hurst` is half
#' the log-log slope of squared brightness increments at short lags. A missing
#' band value indicates that its statistic could not be estimated in that window.
#' @export
#' @details Each window needs at least 64 cloudy pixels covering at least 10%
#' of its area. After removing a brightness plane, horizontal and vertical
#' pairs contribute to the semivariogram only if the entire segment is cloudy.
#' Lags extend to one third of the shorter window side and need at least 32
#' pairs. The range requires a resolved crossing of the local variance times
#' `1 - exp(-1)`. The exponent requires at least three lags below that range
#' and a log-log fit with R-squared of at least 0.8. These are statistics of
#' image texture. Illumination and optical thickness also affect brightness.
#' @examples
#' # A projected reflectance image with clear areas already masked.
#' if (file.exists("cloudy_red.tif")) {
#'   texture = estimate_cloud_texture("cloudy_red.tif")
#'   print(terra::global(texture, "mean", na.rm = TRUE))
#' }
estimate_cloud_texture = function(
  reflectance,
  window_size = 3000,
  cloud_mask = NULL
) {
  if (is.character(reflectance) && length(reflectance) == 1L) {
    reflectance = terra::rast(reflectance, guessCRS = FALSE)
  }
  if (
    !inherits(reflectance, "SpatRaster") ||
      terra::nlyr(reflectance) != 1L ||
      !terra::hasValues(reflectance) ||
      !nzchar(terra::crs(reflectance)) ||
      terra::is.lonlat(reflectance)
  ) {
    stop(
      "Supply one projected reflectance raster with cloud-free pixels masked.",
      call. = FALSE
    )
  }
  metres = terra::res(reflectance) * terra::linearUnits(reflectance)
  if (
    any(!is.finite(metres)) ||
      min(metres) <= 0 ||
      max(metres) / min(metres) > 1.01
  ) {
    stop("Use square projected pixels with known linear units.", call. = FALSE)
  }
  if (
    !is.numeric(window_size) ||
      length(window_size) != 1L ||
      !is.finite(window_size) ||
      window_size < 12 * mean(metres)
  ) {
    stop(
      "Supply a finite window_size spanning at least 12 pixels.",
      call. = FALSE
    )
  }
  # Limit pair counts and keep partial cloud/clear blocks out of the analysis.
  window_pixels = min(
    window_size / mean(metres),
    max(nrow(reflectance), ncol(reflectance))
  )
  if (!is.null(cloud_mask)) {
    if (is.character(cloud_mask) && length(cloud_mask) == 1L) {
      cloud_mask = terra::rast(cloud_mask, guessCRS = FALSE)
    }
    if (
      !inherits(cloud_mask, "SpatRaster") ||
        terra::nlyr(cloud_mask) != 1L ||
        !nzchar(terra::crs(cloud_mask)) ||
        !terra::hasValues(cloud_mask)
    ) {
      stop("Supply one georeferenced binary cloud_mask.", call. = FALSE)
    }
    cloudy = terra::ifel(is.na(cloud_mask), 0, cloud_mask == 1)
    fraction = if (terra::same.crs(cloudy, reflectance)) {
      terra::resample(cloudy, reflectance, method = "average")
    } else {
      terra::project(cloudy, reflectance, method = "average")
    }
    interior = terra::focal(fraction, w = 3, fun = "min", fillvalue = 0)
    reflectance = terra::ifel(interior >= .9999, reflectance, NA)
  }
  factor = max(1, ceiling(window_pixels / 128))
  if (factor > 1) {
    reflectance = terra::aggregate(
      reflectance,
      fact = factor,
      fun = "mean",
      na.rm = FALSE
    )
  }
  pixel = mean(metres) * factor
  width = max(1L, round(window_pixels / factor))
  nr = nrow(reflectance)
  nc = ncol(reflectance)
  result = terra::rast(
    nrow = ceiling(nr / width),
    ncol = ceiling(nc / width),
    xmin = terra::xmin(reflectance),
    ymax = terra::ymax(reflectance),
    xmax = terra::xmin(reflectance) +
      ceiling(nc / width) * width * terra::res(reflectance)[1],
    ymin = terra::ymax(reflectance) -
      ceiling(nr / width) * width * terra::res(reflectance)[2],
    crs = terra::crs(reflectance),
    nlyrs = 3
  )
  estimates = matrix(NA_real_, terra::ncell(result), 3)
  terra::readStart(reflectance)
  on.exit(terra::readStop(reflectance))
  for (i in seq_len(nrow(estimates))) {
    row = ((i - 1) %/% ncol(result)) * width + 1
    col = ((i - 1) %% ncol(result)) * width + 1
    rows = min(width, nr - row + 1)
    cols = min(width, nc - col + 1)
    if (min(rows, cols) < 12) {
      next
    }
    v = terra::readValues(
      reflectance,
      row = row,
      nrows = rows,
      col = col,
      ncols = cols
    )
    estimates[i, ] = cloud_window_variogram(
      matrix(v, rows, cols, byrow = TRUE),
      pixel
    )
  }
  terra::values(result) = estimates
  names(result) = c("contrast", "range_m", "hurst")
  result
}

#' @param image Single window of cloud-masked linear reflectance.
#' @param pixel Pixel spacing in metres.
#' @return Relative contrast, e-folding distance and finite-scale Hurst exponent.
#' @keywords internal
#' @noRd
cloud_window_variogram = function(image, pixel) {
  out = rep(NA_real_, 3)
  good = is.finite(image) & image > 0
  if (sum(good) < max(64, .1 * length(image))) {
    return(out)
  }
  values = image[good]
  pos = which(good, arr.ind = TRUE)
  trend = stats::lm.fit(cbind(1, pos), values)
  residual = image
  residual[!good] = NA_real_
  residual[good] = trend$residuals
  sill = mean(trend$residuals^2)
  out[1] = sqrt(sill) / mean(values)
  if (out[1] < 1e-10) {
    return(c(0, NA_real_, NA_real_))
  }

  # Cumulative missing counts are constant across each uninterrupted cloudy
  # run. Matching counts excludes pairs across gaps, even if both ends are bright.
  nr = nrow(image)
  nc = ncol(image)
  row_gaps = t(apply(!good, 1, cumsum))
  col_gaps = apply(!good, 2, cumsum)
  lags = c(1:4, 6, 8, 12, 16, 24, 32, 40)
  lags = lags[lags <= min(nr, nc) / 3]
  gamma = vapply(
    lags,
    function(k) {
      x = seq_len(nc - k)
      y = seq_len(nr - k)
      dx = residual[, x + k] - residual[, x]
      dy = residual[y + k, ] - residual[y, ]
      pairs = c(
        dx[row_gaps[, x + k] == row_gaps[, x]],
        dy[col_gaps[y + k, ] == col_gaps[y, ]]
      )
      pairs = pairs[is.finite(pairs)]
      if (length(pairs) < 32) {
        return(NA_real_)
      }
      mean(pairs^2) / 2
    },
    numeric(1)
  )
  target = sill * (1 - exp(-1))
  cross = which(is.finite(gamma) & gamma >= target)[1]
  if (is.na(cross) || cross == 1L || !is.finite(gamma[cross - 1])) {
    return(out)
  }
  k = cross - 1L
  out[2] = pixel *
    (lags[k] +
      (lags[cross] - lags[k]) * (target - gamma[k]) / (gamma[cross] - gamma[k]))
  use = is.finite(gamma) & gamma > 0 & lags * pixel < out[2]
  if (sum(use) >= 3) {
    log_gamma = log(gamma[use])
    fit = stats::lm.fit(cbind(1, log(lags[use])), log_gamma)
    h = fit$coefficients[2] / 2
    total = sum((log_gamma - mean(log_gamma))^2)
    if (total > 0 && h > 0 && h < 1 && sum(fit$residuals^2) <= .2 * total) {
      out[3] = h
    }
  }
  out
}

#' @param texture Preset name, measured texture raster, or path to a saved map.
#' @param template Render grid geometry.
#' @return Preset name or six columns of weighted statistics and support in raster order.
#' @keywords internal
#' @noRd
cloud_billow_on_grid = function(texture, template) {
  if (is.character(texture) && length(texture) == 1L && !is.na(texture)) {
    if (texture %in% c("uniform", "clustered")) {
      return(texture)
    }
    if (file.exists(texture)) texture = terra::rast(texture, guessCRS = FALSE)
  }
  if (
    !inherits(texture, "SpatRaster") ||
      !identical(names(texture), c("contrast", "range_m", "hurst")) ||
      !terra::hasValues(texture) ||
      !nzchar(terra::crs(texture))
  ) {
    stop(
      "Use 'uniform', 'clustered', or a georeferenced map from estimate_cloud_texture() for billow_texture.",
      call. = FALSE
    )
  }
  # Interpolate each statistic with its own support. A window can have well
  # measured contrast but unresolved range. Beyond the tile use the seeded prior.
  limits = terra::global(texture, c("min", "max"), na.rm = TRUE)
  if (
    any(
      c(
        limits$min[1] < 0,
        limits$min[2] <= 0,
        limits$min[3] <= 0,
        limits$max[3] >= 1
      ),
      na.rm = TRUE
    )
  ) {
    stop(
      "Texture maps need nonnegative contrast, positive range_m, and hurst between 0 and 1.",
      call. = FALSE
    )
  }
  valid = is.finite(texture)
  weighted = c(terra::ifel(valid, texture, 0), valid)
  padded = terra::extend(weighted, 1, fill = 0)
  aligned = if (terra::same.crs(texture, template)) {
    terra::resample(padded, template, method = "bilinear")
  } else {
    terra::project(padded, template, method = "bilinear")
  }
  v = terra::values(aligned)
  v[!is.finite(v)] = 0
  if (!any(v[, 4] > 0)) {
    stop(
      "The billow texture has no measured contrast on this map.",
      call. = FALSE
    )
  }
  v
}

#' @param xy Render column centres in planar metres.
#' @param spacing Physical render-cell spacing in metres.
#' @param seed Deterministic noise seed.
#' @param texture Preset name or six aligned columns from cloud_billow_on_grid().
#' @return Positive dimensionless multiplier of each column's nominal thickness.
#' @keywords internal
#' @noRd
cloud_billow_multiplier = function(xy, spacing, seed, texture) {
  noise = function(wavelength, offset) {
    ambient::gen_perlin(
      xy[, 1],
      xy[, 2],
      frequency = 1 / wavelength,
      seed = seed + offset
    )
  }
  if (identical(texture, "uniform")) {
    relief = 1.5 * noise(1250, 72) + .8 * noise(480, 36)
    return(1 + .8 * pmax(-.8, pmin(.8, relief)))
  }

  # Round the pooled 10/25/50/75/90th percentiles from the Ozarks, St Louis
  # and Illinois analysis windows. Coherent fields place them in broad regions.
  # A 12 km Perlin lattice gives kilometre-scale patches of high/low contrast.
  prior = function(offset, quantiles) {
    probability = stats::pnorm(noise(12000, offset) / .245)
    stats::approx(
      c(.1, .25, .5, .75, .9),
      quantiles,
      xout = probability,
      rule = 2
    )$y
  }
  contrast = prior(110, c(.063, .108, .223, .403, .591))
  range_m = prior(220, c(200, 289, 371, 466, 598))
  hurst = prior(330, c(.551, .598, .637, .682, .714))
  if (is.matrix(texture)) {
    contrast = texture[, 1] + (1 - texture[, 4]) * contrast
    range_m = texture[, 2] + (1 - texture[, 5]) * range_m
    hurst = texture[, 3] + (1 - texture[, 6]) * hurst
  }

  # Blend globally continuous octaves. Vary weights instead of spatial
  # coordinates so adjacent regions join smoothly. Above the local outer
  # scale power rolls off; below it amplitude scales as wavelength^H.
  # The 1/e correlation length is shorter than the dominant lattice spacing.
  outer = 5 * pmax(range_m, 1)
  wavelengths = 2^seq(
    floor(log2(min(outer))) - 6,
    ceiling(log2(max(outer))) + 2
  )
  field = power = numeric(nrow(xy))
  for (w in wavelengths) {
    ratio = w / outer
    weight = pmin(ratio^hurst, ratio^-3)
    power = power + weight^2
    # Taper near the grid's Nyquist limit. Unresolved power stays unresolved.
    resolved = min(1, max(0, w / (2 * spacing) - 1))
    if (resolved > 0) {
      field = field + resolved * weight * noise(w, 500 + round(log2(w)))
    }
  }
  field = field / (.245 * sqrt(power))
  # This gain maps fractional brightness contrast onto illustrative vertical
  # relief. Saturation keeps the layer thickness positive even for dark scenes.
  1 + .80 * tanh(2 * contrast * field)
}
