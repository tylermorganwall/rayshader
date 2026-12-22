#' @param file Archived ABI NetCDF.
#' @param band BCM mask or CMI reflectance.
#' @param frame North-up ground grid for the review.
#' @param path Destination PNG.
#' @return Destination of the comparison image.
#' @keywords internal
write_abi_reference = function(file, band, frame, path) {
  ground_xy = terra::xyFromCell(frame, seq_len(terra::ncell(frame)))
  vals = goes_abi_read({
    ds = sds(file)
    r = ds[band]
    q = ds["DQF"]
    if (max(res(r)) < .001) {
      meta = metags(r)
      height = as.numeric(meta$value[
        meta$name == "goes_imager_projection#perspective_point_height"
      ])
      ext(r) = ext(as.vector(ext(r)) * height)
      ext(q) = ext(r)
    }
    xy = project(ground_xy, crs(frame), crs(r))
    v = extract(r, xy)[[1]]
    quality = extract(q, xy)[[1]]
    v[!quality %in% (if (band == "CMI") c(0, 2) else 0)] = NA_real_
    v
  })
  write_cloud_reference(
    vals,
    frame,
    c("#131e24", "#fbfaf6"),
    path
  )
}

#' @param values Observed raster values in north-up, row-major order.
#' @param frame Target ground grid.
#' @param palette Ordered colors for values scaled to the unit interval.
#' @param path Image destination. Unknown measurements appear in muted ochre.
#' @return Destination of the comparison image.
#' @keywords internal
write_cloud_reference = function(values, frame, palette, path) {
  stops = grDevices::col2rgb(c(
    grDevices::colorRampPalette(palette)(256),
    "#b98253"
  )) /
    255
  index = ifelse(
    is.finite(values),
    1L + round(255 * pmax(0, pmin(1, values))),
    257L
  )
  image = array(0, c(nrow(frame), ncol(frame), 3))
  for (k in 1:3) {
    image[,, k] = matrix(stops[k, index], nrow(frame), byrow = TRUE)
  }
  png::writePNG(image, path)
}

#' @param fields List of red, near-infrared and blue ABI reflectance vectors in raster order.
#' @param frame North-up grid shared by the bands.
#' @return RGB array using the gallery's fixed visible-color scale.
#' @keywords internal
abi_visible_rgb = function(fields, frame) {
  # Unidata's ABI true-color recipe gamma-corrects red, near-IR and blue
  # reflectance (2.2), then approximates green (45% red, 10% near-IR, 45% blue).
  daylight = lapply(fields, function(x) pmin(1, pmax(0, x))^(1 / 2.2))
  channels = list(
    daylight[[1]],
    .45 * daylight[[1]] + .10 * daylight[[2]] + .45 * daylight[[3]],
    daylight[[3]]
  )
  known = Reduce("&", lapply(channels, is.finite))
  stopifnot(any(known))
  rgb = array(0, c(nrow(frame), ncol(frame), 3))
  for (k in 1:3) {
    v = channels[[k]]
    v[!known] = c(185, 130, 83)[k] / 255
    rgb[,, k] = matrix(v, nrow(frame), byrow = TRUE)
  }
  rgb
}
