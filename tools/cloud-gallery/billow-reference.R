#' @param case Matched-cover scene metadata.
#' @param fine Gallery render grid.
#' @param cache Local archive cache directory.
#' @param gallery Path to the cloud gallery.
#' @return Matched reflectance and cloud mask for estimate_cloud_texture().
#' @keywords internal
gallery_billow_reference = function(case, fine, cache, gallery) {
  assets = read.csv(file.path(gallery, "texture-assets.csv"))
  assets = assets[
    assets$example == case$asset_scene & assets$product %in% c("scl", "red"),
  ]
  paths = vapply(
    seq_len(nrow(assets)),
    function(i) {
      a = assets[i, ]
      fetch_texture_asset(
        a$url,
        file.path(cache, a$directory, a$filename),
        a$bytes,
        a$product == "red"
      )
    },
    character(1)
  )
  names(paths) = assets$product
  red = terra::rast(paths["red"])
  aoi = terra::project(
    terra::as.polygons(terra::ext(fine), crs = terra::crs(fine)),
    terra::crs(red)
  )
  red = terra::crop(red, aoi)
  scl = terra::crop(terra::rast(paths["scl"]), terra::ext(red) + 120)
  list(
    reflectance = terra::mask(red, aoi),
    cloud_mask = scl == 8 | scl == 9
  )
}

#' @param reference Cloud mask and HLS red reflectance for one gallery scene.
#' @return Coordinates (native projected metres), relative prominence and observed
#' mean half-prominence width across two axes for each selected brightness crest.
#' @keywords internal
gallery_bright_crests = function(reference) {
  # Work at 60 m. Identify a bright cap relative to its local cloud background.
  red = terra::aggregate(
    reference$reflectance,
    fact = 2,
    fun = "mean",
    na.rm = FALSE
  )
  cloud = terra::resample(reference$cloud_mask, red, method = "average")
  red = terra::ifel(cloud >= .9999 & red > 0, red, NA)
  foreground = terra::focal(red, w = 3, fun = "mean", na.rm = FALSE)
  background = terra::focal(red, w = 11, fun = "mean", na.rm = TRUE)
  coverage = terra::focal(!is.na(red), w = 11, fun = "mean", fillvalue = 0)
  signal = terra::ifel(coverage >= .7, foreground / background - 1, NA)
  peaks = signal >= .15 &
    signal == terra::focal(signal, w = 5, fun = "max", na.rm = TRUE)
  cells = which(terra::values(peaks, mat = FALSE) == 1)
  rc = terra::rowColFromCell(red, cells)
  signal = terra::as.matrix(signal, wide = TRUE)
  # A width requires the half-prominence contour on all four cardinal rays.
  # Stop at the first missing observation instead of crossing a cloud edge.
  width = vapply(
    seq_along(cells),
    function(i) {
      half = signal[rc[i, 1], rc[i, 2]] / 2
      distance = function(dr, dc) {
        offsets = 0:12
        r = rc[i, 1] + dr * offsets
        c = rc[i, 2] + dc * offsets
        inside = r >= 1 & r <= nrow(signal) & c >= 1 & c <= ncol(signal)
        v = signal[cbind(r[inside], c[inside])]
        end = which(!is.finite(v) | v <= half)[1L]
        if (is.na(end) || !is.finite(v[end])) {
          return(NA_real_)
        }
        (end - 2 + (v[end - 1] - half) / (v[end - 1] - v[end])) *
          terra::res(red)[1]
      }
      (distance(-1, 0) + distance(1, 0) + distance(0, -1) + distance(0, 1)) / 2
    },
    numeric(1)
  )
  coords = terra::xyFromCell(red, cells)
  data.frame(
    x_m = coords[, 1],
    y_m = coords[, 2],
    prominence = signal[rc],
    width_m = width
  )
}
