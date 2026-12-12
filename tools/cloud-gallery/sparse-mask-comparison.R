# Called by sparse-cumulus.R --goes-mask with the matched masks and the render.
library(grid)
as_frame = function(v) {
  as.matrix(crop(setValues(rast(sample_grid), v), frame), wide = TRUE)
}
m = as_frame(brightness)
luma = pmin(1, pmax(0, (m - ocean + .02) / .35))^.7
# A translucent teal mask shows the decision while preserving visible texture.
overlay = function(mask) {
  a = .60 * as_frame(as.numeric(mask))
  ans = rgb(luma * (1 - a), luma * (1 - a) + .65 * a, luma * (1 - a) + .70 * a)
  matrix(ans, nrow(m), ncol(m))
}
pics = list(
  png::readPNG(file.path(out, "goes.png")),
  overlay(old),
  overlay(cloud_flag),
  png::readPNG(file.path(out, "billows.png"))
)
heads = c(
  "GOES red observation",
  "Brightness and temperature rule",
  "NOAA operational mask",
  "HRRR + GOES optical depth"
)
caps = c(
  "42 × 28 km offshore frame",
  sprintf("%.1f%% of valid area selected", 100 * mean(old[valid])),
  sprintf("%.1f%% of valid area selected", 100 * mean(cloud_flag[valid])),
  "22.5 km oblique close-up · nominal 800 m cloud base"
)
ragg::agg_png(
  file.path(out, "comparison.png"),
  width = 1040,
  height = 865,
  res = 72,
  background = "white"
)
grid.newpage()
pushViewport(viewport(xscale = c(0, 1040), yscale = c(865, 0)))
word = function(x, y, lab, size, bold = FALSE) {
  grid.text(
    lab,
    x,
    y,
    just = c("left", "top"),
    default.units = "native",
    gp = gpar(
      fontsize = size,
      col = "#213A46",
      fontface = if (bold) "bold" else "plain"
    )
  )
}
word(22, 16, "Small clouds east of Daytona Beach", 31, TRUE)
word(
  22,
  60,
  "GOES-16   ·   1 September 2019 at 18:01 UTC   ·   teal marks the detected footprint",
  17
)
for (i in seq_along(pics)) {
  x = 22 + ((i - 1) %% 2) * 508
  y = 103 + ((i - 1) %/% 2) * 379
  word(x, y, heads[i], 20, TRUE)
  grid.raster(
    pics[[i]],
    unit(x, "native"),
    unit(y + 30, "native"),
    width = unit(480 / 72, "inches"),
    height = unit(320 / 72, "inches"),
    just = c("left", "top"),
    interpolate = FALSE
  )
  word(x, y + 355, caps[i], 15)
}
invisible(dev.off())
