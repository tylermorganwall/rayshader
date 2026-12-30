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
  diagnostics = NULL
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
    diagnostics = attempt$diagnostics
    source$cycle = attempt$cycle
  } else if (!inherits(hrrr, "SpatRaster")) {
    hrrr = terra::rast(hrrr)
  }
  files = terra::sources(hrrr)
  if (!automatic && "surface_height" %in% names(hrrr)) {
    diagnostics = hrrr
  }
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
  if (!is.null(diagnostics)) {
    source$floor_agl = tryCatch(
      cloud_floor_grid(diagnostics, grid),
      error = function(e) {
        warning(
          "HRRR cloud heights unavailable: ",
          conditionMessage(e),
          call. = FALSE
        )
        NULL
      }
    )
    if (!is.null(source$floor_agl)) {
      files = c(files, terra::sources(diagnostics))
      source$files = unique(files[nzchar(files)])
      source$floor_fields = intersect(
        c("cloud_base", "cloud_ceiling", "visibility"),
        names(diagnostics)
      )
    }
  }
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
#' @return Pressure profiles, optional surface diagnostics and cycle, or NULL outside coverage.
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
  # Keep diagnostics separate. A missing optional record must never discard
  # a usable pressure stack, including a previously cached offline analysis.
  fetch = function(row) {
    path = file.path(directory, paste0(row, ".grib2"))
    size = tab$V2[row + 1] - tab$V2[row]
    if (file.exists(path) && file.size(path) == size) {
      return(path)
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
    if (!file.rename(tmp, path) && !file.exists(path)) {
      stop("Cannot cache HRRR record.")
    }
    path
  }
  r = terra::rast(vapply(records, fetch, character(1)))
  names(r) = unlist(lapply(c("height", "liquid", "ice"), function(n) {
    paste(n, levels[keep], sep = "_")
  }))
  fields = c(
    surface_height = "HGT surface",
    cloud_base = "HGT cloud base",
    cloud_ceiling = "HGT cloud ceiling",
    visibility = "VIS surface"
  )
  rows = match(fields, paste(tab$V4, tab$V5))
  available = !is.na(rows) & rows < nrow(tab)
  diagnostics = NULL
  if (available[1] && any(available[2:3])) {
    for (i in which(available)) {
      band = tryCatch(
        {
          layer = terra::rast(fetch(rows[i]))
          names(layer) = names(fields)[i]
          if (!terra::compareGeom(r, layer, stopOnError = FALSE)) {
            stop("grid differs from the pressure levels")
          }
          layer
        },
        error = function(e) {
          warning(
            "HRRR ",
            fields[i],
            " unavailable: ",
            conditionMessage(e),
            call. = FALSE
          )
          NULL
        }
      )
      if (!is.null(band)) {
        diagnostics = if (is.null(diagnostics)) band else c(diagnostics, band)
      } else if (i == 1L) {
        break
      }
    }
  }
  list(weather = r, cycle = cycle, diagnostics = diagnostics)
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
  }
  # Numerical ice traces aloft can stretch a shallow scene across the whole
  # atmosphere. Trim only a contiguous tail whose total optical depth is
  # bounded by 1e-6 in every column, including over a genuinely clear scene.
  if (length(slabs)) {
    tail_depth = cumsum(rev(vapply(slabs, max, numeric(1))))
    drop = sum(tail_depth <= 1e-6)
    if (drop > 0) {
      keep = seq_len(length(slabs) - drop)
      slabs = slabs[keep]
      ranges = ranges[keep]
    }
  }
  for (k in seq_along(slabs)) {
    bottom = pmax(ranges[[k]][1], grid$source_ground)
    bottom[!is.finite(bottom)] = ranges[[k]][2]
    tau = tau + slabs[[k]]
    moment = moment + slabs[[k]] * (bottom + ranges[[k]][2]) / 2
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

#' @param diagnostics HRRR surface and cloud heights in metres ASL, optionally visibility in metres.
#' @param grid Scene sampling grid with geographic coordinates.
#' @return Estimated cloud clearance in metres, NA outside support, or NULL without the required bands.
#' @keywords internal
#' @noRd
cloud_floor_grid = function(diagnostics, grid) {
  fields = intersect(
    c("surface_height", "cloud_base", "cloud_ceiling", "visibility"),
    names(diagnostics)
  )
  if (
    !"surface_height" %in% fields ||
      !any(c("cloud_base", "cloud_ceiling") %in% fields)
  ) {
    return(NULL)
  }
  xy = terra::project(grid$ll, "EPSG:4326", terra::crs(diagnostics))
  valid = which(
    is.finite(grid$ground) & is.finite(terra::cellFromXY(diagnostics, xy))
  )
  if (!length(valid)) {
    return(NULL)
  }
  xy = xy[valid, , drop = FALSE]
  pad = 2 * terra::res(diagnostics)
  local = terra::crop(
    diagnostics[[fields]],
    terra::ext(
      range(xy[, 1]) + c(-1, 1) * pad[1],
      range(xy[, 2]) + c(-1, 1) * pad[2]
    )
  )
  # Diagnose on the native grid. Subtracting the scene DEM instead of the
  # model terrain would create gaps or bury clouds on slopes and coasts.
  values = terra::values(local, mat = TRUE)
  agl = function(name) {
    if (!name %in% fields) {
      return(rep(NA_real_, nrow(values)))
    }
    clearance = values[, name] - values[, "surface_height"]
    clearance[
      !is.finite(clearance) | clearance < 0 | clearance > 22000
    ] = NA_real_
    clearance
  }
  base = agl("cloud_base")
  ceiling = agl("cloud_ceiling")
  visibility = if ("visibility" %in% fields) {
    values[, "visibility"]
  } else {
    NA_real_
  }
  estimate = cloud_floor_estimate(base, ceiling, visibility)
  # Bilinear interpolation is useful within the cloud, but terra can also
  # extrapolate across missing cells. Retain the native support and fog veto.
  field = terra::setValues(local[[1]], estimate)
  nearest = estimate[terra::cellFromXY(field, xy)]
  sampled = terra::extract(field, xy, method = "bilinear")[[1]]
  sampled[!is.finite(nearest)] = NA_real_
  sampled[which(nearest == 0)] = 0
  result = rep(NA_real_, length(grid$ground))
  result[valid] = sampled
  result
}

#' @param base Model cloud base above ground in metres.
#' @param ceiling Independent model ceiling above ground in metres.
#' @param visibility Surface visibility in metres, or NA.
#' @return Estimated lower boundary in metres above ground, with NA where unsupported.
#' @keywords internal
#' @noRd
cloud_floor_estimate = function(base, ceiling, visibility) {
  # HRRRv4 uses different diagnostics for these two estimates of cloud
  # underside (NOAA Technical Memorandum, Diag-vars, pp. 31-32). A broken
  # deck's ceiling may be far above the lowest scattered cloud. Correct a
  # low bias only within about one to two low-level 25 hPa intervals.
  result = base
  result[!is.finite(base)] = ceiling[!is.finite(base)]
  gap = ceiling - base
  use = which(is.finite(gap) & base > 0 & gap > 0 & gap < 600)
  result[use] = base[use] + gap[use] * pmin(1, (600 - gap[use]) / 300)
  # Ceiling can deliberately omit shallow surface fog. Poor visibility
  # vetoes lifting existing density, but cannot create cloud by itself.
  obscured = is.finite(visibility) & visibility >= 0 & visibility <= 1000
  result[obscured & is.finite(result)] = 0
  result
}
