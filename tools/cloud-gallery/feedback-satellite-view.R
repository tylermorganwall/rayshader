#' @param path Temporary rayrender PNG in the camera plane.
#' @param camera Satellite camera geometry and ground pixel positions.
#' @param output Destination of the north-up, ground-referenced image.
#' @return Output path after resampling the ray-traced image into the map frame.
#' @keywords internal
map_satellite_render = function(path, camera, output) {
  im = png::readPNG(path)
  x = camera$uv[, 1] / camera$spacing + ncol(im) / 2 + .5
  y = nrow(im) / 2 + .5 - camera$uv[, 2] / camera$spacing
  j = floor(x)
  i = floor(y)
  dx = x - j
  dy = y - i
  stopifnot(all(i >= 1 & i < nrow(im)), all(j >= 1 & j < ncol(im)))
  out = array(0, c(camera$shape, 3))
  for (k in 1:3) {
    band = im[,, k]
    v = (1 - dy) *
      ((1 - dx) * band[cbind(i, j)] + dx * band[cbind(i, j + 1)]) +
      dy * ((1 - dx) * band[cbind(i + 1, j)] + dx * band[cbind(i + 1, j + 1)])
    out[,, k] = matrix(v, nrow = camera$shape[1], byrow = TRUE)
  }
  png::writePNG(out, output)
  invisible(output)
}
