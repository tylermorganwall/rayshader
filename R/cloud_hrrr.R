#' @param hrrr Automatic selection, a supplied pressure-level raster, or NULL.
#' @param time UTC analysis reference time.
#' @param grid Cloud sampling grid.
#' @param cache GOES cache directory containing the default HRRR cache.
#' @return Model contribution, acquisition information and a description of availability.
#' @keywords internal
#' @noRd
cloud_model_source = function(hrrr, time, grid, cache) {
  source = list(
    model = NULL,
    cycle = NULL,
    files = character(),
    available = FALSE,
    supplied = !is.null(hrrr) &&
      !identical(hrrr, FALSE) &&
      !identical(hrrr, "auto"),
    status = "skipped",
    detail = "disabled by caller"
  )
  if (is.null(hrrr) || identical(hrrr, FALSE)) {
    return(source)
  }
  automatic = identical(hrrr, "auto")
  if (automatic) {
    source$status = "unavailable"
    attempt = tryCatch(
      cloud_hrrr_analysis(
        time,
        grid,
        getOption("rayshader.hrrr_cache", file.path(cache, "hrrr"))
      ),
      error = identity
    )
    if (inherits(attempt, "error")) {
      source$detail = conditionMessage(attempt)
      warning("HRRR analysis unavailable: ", source$detail, call. = FALSE)
      return(source)
    }
    if (is.null(attempt)) {
      source$detail = "outside CONUS coverage or no matching pressure levels"
      return(source)
    }
    hrrr = attempt$weather
    source$cycle = attempt$cycle
  } else if (!inherits(hrrr, "SpatRaster")) {
    hrrr = terra::rast(hrrr)
  }
  files = terra::sources(hrrr)
  source$files = unique(files[nzchar(files)])
  profile = if (automatic) {
    tryCatch(cloud_model_profile(hrrr, grid), error = identity)
  } else {
    cloud_model_profile(hrrr, grid)
  }
  if (inherits(profile, "error")) {
    source$detail = conditionMessage(profile)
    warning("HRRR profile unavailable: ", source$detail, call. = FALSE)
    return(source)
  }
  if (is.null(profile)) {
    source$status = "unavailable"
    source$detail = "no usable pressure profile over the map"
    return(source)
  }
  source$available = TRUE
  if (length(profile$slabs)) {
    source$model = profile
    source$status = "used"
    source$detail = "cloud liquid and ice supply the vertical structure"
  } else {
    source$status = "clear"
    source$detail = "profile sampled with no above-ground cloud condensate"
  }
  source
}

#' @param instant Matched ABI scan midpoint.
#' @param grid Scene sampling grid.
#' @param cache Model cache directory.
#' @return Named HRRR pressure-level raster or NULL outside the CONUS archive.
#' @keywords internal
#' @noRd
cloud_hrrr_analysis = function(instant, grid, cache) {
  ll = grid$ll[is.finite(grid$ground), , drop = FALSE]
  if (!any(ll[, 1] >= -136 & ll[, 1] <= -60 & ll[, 2] >= 20 & ll[, 2] <= 56)) {
    return(NULL)
  }
  cycle = as.POSIXct(
    floor((as.numeric(instant) + 1800) / 3600) * 3600,
    origin = "1970-01-01",
    tz = "UTC"
  )
  date = format(cycle, "%Y%m%d", tz = "UTC")
  hour = format(cycle, "%H", tz = "UTC")
  directory = file.path(cache, paste0(date, "-", hour))
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  name = paste0("hrrr.t", hour, "z.wrfprsf00.grib2")
  url = paste0(
    "https://noaa-hrrr-bdp-pds.s3.amazonaws.com/hrrr.",
    date,
    "/conus/",
    name
  )
  index = file.path(directory, paste0(name, ".idx"))
  tmp = tempfile(tmpdir = directory)
  on.exit(unlink(tmp))
  new_index = !file.exists(index)
  if (new_index) {
    utils::download.file(paste0(url, ".idx"), tmp, quiet = TRUE, mode = "wb")
  }
  tab = utils::read.table(
    if (new_index) tmp else index,
    sep = ":",
    fill = TRUE,
    comment.char = "",
    quote = "",
    stringsAsFactors = FALSE
  )
  if (
    ncol(tab) < 5L ||
      nrow(tab) < 2L ||
      !is.numeric(tab$V2) ||
      anyNA(tab$V2) ||
      any(diff(tab$V2) <= 0) ||
      !any(tab$V4 == "HGT")
  ) {
    stop("Invalid HRRR inventory.")
  }
  if (new_index && !file.rename(tmp, index) && !file.exists(index)) {
    stop("Cannot cache the HRRR inventory.")
  }
  liquid = if ("CLMR" %in% tab$V4) "CLMR" else "CLWMR"
  levels = seq(1000, 100, -25)
  cols = lapply(c("HGT", liquid, "CIMIXR"), function(var) {
    match(paste(var, levels, "mb"), paste(tab$V4, tab$V5))
  })
  keep = Reduce("&", lapply(cols, function(x) !is.na(x) & x < nrow(tab)))
  if (sum(keep) < 2) {
    return(NULL)
  }
  records = unlist(lapply(cols, function(x) x[keep]), use.names = FALSE)
  paths = file.path(directory, paste0(records, ".grib2"))
  for (i in seq_along(paths)) {
    row = records[i]
    size = tab$V2[row + 1] - tab$V2[row]
    if (file.exists(paths[i]) && file.size(paths[i]) == size) {
      next
    }
    utils::download.file(
      url,
      tmp,
      method = "libcurl",
      headers = c(
        Range = sprintf("bytes=%.0f-%.0f", tab$V2[row], tab$V2[row + 1] - 1)
      ),
      quiet = TRUE,
      mode = "wb"
    )
    if (file.size(tmp) != size) {
      stop("Incomplete HRRR range response.")
    }
    if (!file.rename(tmp, paths[i]) && !file.exists(paths[i])) {
      stop("Cannot cache HRRR record.")
    }
  }
  r = terra::rast(paths)
  names(r) = unlist(lapply(c("height", "liquid", "ice"), function(n) {
    paste(n, levels[keep], sep = "_")
  }))
  list(weather = r, cycle = cycle)
}

#' @param weather Supplied pressure-level raster or its path.
#' @param grid Scene grid and terrain.
#' @return Column optical depth and its altitude distribution, empty slabs for clear profiles, or NULL without usable data.
#' @keywords internal
#' @noRd
cloud_model_profile = function(weather, grid) {
  if (!inherits(weather, "SpatRaster")) {
    weather = terra::rast(weather)
  }
  levels = sub(
    "^height_",
    "",
    grep("^height_[0-9]+$", names(weather), value = TRUE)
  )
  levels = sort(as.numeric(levels), decreasing = TRUE)
  bands = unlist(lapply(c("height", "liquid", "ice"), function(var) {
    paste(var, levels, sep = "_")
  }))
  if (
    length(levels) < 2 ||
      !all(bands %in% names(weather)) ||
      !nzchar(terra::crs(weather))
  ) {
    stop(
      "Supply HRRR bands named height_<hPa>, liquid_<hPa> and ice_<hPa> on a georeferenced grid.",
      call. = FALSE
    )
  }
  # Keep the pressure-level intermediate on a bounded grid. Accumulate each
  # trapezoid conservatively into output altitude slabs after horizontal sampling.
  at = terra::project(grid$ll, "EPSG:4326", terra::crs(weather))
  valid = which(
    is.finite(grid$ground) & is.finite(terra::cellFromXY(weather, at))
  )
  if (!length(valid)) {
    return(NULL)
  }
  padded = terra::ext(
    range(at[valid, 1]) + c(-1, 1) * max(terra::res(weather)) * 2,
    range(at[valid, 2]) + c(-1, 1) * max(terra::res(weather)) * 2
  )
  weather = terra::crop(weather[[bands]], padded)
  # Bound the intermediate pressure stack on large maps. The model can be
  # coarser than the output grid, so small crops retain every native pixel.
  factor = ceiling(max(ncol(weather) / 512, nrow(weather) / 512))
  if (factor > 1L) {
    weather = terra::aggregate(
      weather,
      fact = factor,
      fun = "mean",
      na.rm = TRUE
    )
  }
  # Use fixed-height bins on the model grid before horizontal interpolation.
  # This preserves separated cloud decks in columns with sloping pressure levels.
  z = terra::values(weather[[seq_along(levels)]], mat = TRUE)
  m = length(levels)
  q = terra::values(weather[[m + seq_len(m)]], mat = TRUE) +
    terra::values(weather[[2 * m + seq_len(m)]], mat = TRUE)
  positive = which(is.finite(q) & q > 0 & is.finite(z), arr.ind = TRUE)
  high = 0
  if (nrow(positive)) {
    high = min(
      22000,
      max(
        z[cbind(positive[, 1], pmin(m, positive[, 2] + 1))],
        z[positive],
        na.rm = TRUE
      ) +
        100
    )
  }
  bounds = seq(0, max(0, ceiling(high / 200)) * 200, by = 200)
  n = nrow(grid$ll)
  tau = numeric(n)
  moment = numeric(n)
  slabs = list()
  ranges = list()
  for (j in seq_len(length(bounds) - 1L)) {
    lo = bounds[j]
    hi = bounds[j + 1]
    # Integrate a piecewise-linear mixing ratio over the part of each pressure
    # interval intersecting this slab. Conversion uses the H09 visual calibration:
    # 1 g/kg over 1 km contributes 32 units of optical depth.
    amount = numeric(nrow(z))
    for (k in seq_len(m - 1L)) {
      z1 = z[, k]
      z2 = z[, k + 1]
      a = pmax(lo, z1)
      b = pmin(hi, z2)
      ok = which(b > a & is.finite(q[, k]) & is.finite(q[, k + 1]))
      if (!length(ok)) {
        next
      }
      fraction = ((a[ok] + b[ok]) / 2 - z1[ok]) / (z2[ok] - z1[ok])
      mixing = q[ok, k] + fraction * (q[ok, k + 1] - q[ok, k])
      amount[ok] = amount[ok] + 32 * pmax(0, mixing) * (b[ok] - a[ok])
    }
    if (!any(amount > 0)) {
      next
    }
    band = terra::setValues(weather[[1]], amount)
    col = numeric(n)
    col[valid] = terra::extract(
      band,
      at[valid, , drop = FALSE],
      method = "bilinear"
    )[[1]]
    col[!is.finite(col)] = 0
    # The model uses physical ASL. Clip at the actual terrain before casting
    # into the scene's vertical datum.
    bottom = pmax(lo, grid$source_ground)
    bottom[!is.finite(bottom)] = hi
    col = col * pmax(0, hi - bottom) / (hi - lo)
    if (!any(col > 0)) {
      next
    }
    slabs[[length(slabs) + 1L]] = col
    ranges[[length(ranges) + 1L]] = c(lo, hi)
    tau = tau + col
    moment = moment + col * (bottom + hi) / 2
  }
  if (!length(slabs)) {
    # A clear model analysis is usable even without a satellite scan. Require
    # at least one measured pressure interval above the terrain on this map.
    highest = rep(-Inf, nrow(z))
    for (k in seq_len(m - 1L)) {
      good = which(
        is.finite(q[, k]) & is.finite(q[, k + 1]) & z[, k + 1] > z[, k]
      )
      highest[good] = pmax(highest[good], z[good, k + 1])
    }
    highest[!is.finite(highest)] = NA_real_
    cap = terra::extract(
      terra::setValues(weather[[1]], highest),
      at[valid, , drop = FALSE]
    )[[1]]
    if (!any(cap > grid$source_ground[valid], na.rm = TRUE)) return(NULL)
  }
  list(
    slabs = slabs,
    bounds = do.call(rbind, ranges),
    tau = tau,
    mean_asl = moment / pmax(tau, 1e-30)
  )
}
