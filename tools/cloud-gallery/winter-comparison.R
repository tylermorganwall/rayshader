# Co-registered spectral and classification maps. Sizes below are display
# sizes only. All counts and station matches come from the underlying data.
library(grid)
ragg::agg_png(
  file.path(out, "snow-and-cloud.png"),
  width = 1260,
  height = 1000,
  res = 72,
  background = "white"
)
grid.newpage()
pushViewport(viewport(xscale = c(0, 1260), yscale = c(1000, 0)))
ink = "#172F3B"
muted = "#49616C"
label = function(x, y, words, size, bold = FALSE, color = ink) {
  grid.text(
    words,
    x,
    y,
    default.units = "native",
    just = c("left", "top"),
    gp = gpar(
      fontsize = size,
      col = color,
      fontface = if (bold) "bold" else "plain"
    )
  )
}
grayscale = function(m, limits) {
  vals = (m - limits[1]) / diff(limits)
  vals[!is.finite(vals)] = 0
  matrix(gray(pmin(1, pmax(0, vals))), nrow(m), ncol(m))
}
px = c(25, 438, 851)
pw = 385
draw_panel = function(pic, j, y, h) {
  grid.raster(
    pic,
    unit(px[j], "native"),
    unit(y, "native"),
    width = unit(pw / 72, "inches"),
    height = unit(h / 72, "inches"),
    just = c("left", "top"),
    interpolate = FALSE
  )
}
mark = function(x, y, id) {
  grid.points(
    x = unit(x, "native"),
    y = unit(y, "native"),
    pch = 21,
    size = unit(11, "points"),
    gp = gpar(fill = "white", col = "#172F3B", lwd = 1.5)
  )
  # Give station names a light backing so they remain legible over dark SWIR pixels.
  dx = if (id == "ATY") -22 else 24
  grid.rect(
    unit(x + dx, "native"),
    unit(y, "native"),
    width = unit(31, "points"),
    height = unit(14, "points"),
    gp = gpar(fill = "#FFFFFFDB", col = NA)
  )
  grid.text(
    id,
    x = unit(x + dx, "native"),
    y = unit(y, "native"),
    gp = gpar(fontsize = 10, col = ink, fontface = "bold")
  )
}
key = function(x, y, words, shade) {
  grid.rect(
    x = unit(x, "native"),
    y = unit(y + 2, "native"),
    width = unit(13, "points"),
    height = unit(13, "points"),
    just = c("left", "top"),
    gp = gpar(fill = shade, col = "#67777C", lwd = .5)
  )
  label(x + 19, y, words, 15)
}
label(25, 17, "Snow and cloud in two winter satellite passes", 35, TRUE)
label(
  25,
  66,
  "The red and shortwave-infrared images show the same footprint in each row. Each band has its own display stretch.",
  18,
  color = muted
)
label(25, 114, "Northern Plains", 23, TRUE)
label(
  220,
  119,
  "GOES-16   ·   6 January 2023, 19:01 UTC   ·   480 × 360 km",
  18,
  color = muted
)
headings = c(
  "Red  ·  0.64 µm",
  "Shortwave infrared  ·  1.61 µm",
  "NOAA cloud mask"
)
for (j in 1:3) {
  label(px[j], 155, headings[j], 19, TRUE)
}
# Full maps give context. The metrics use only quality-matched snowy land.
plate = function(v) matrix(v, nrow(grid), ncol(grid), byrow = TRUE)
mask_colors = c("#C9E1EA", "#83AFBD", "#D1A56E", "#854424")
mask = matrix(mask_colors[bands$mask + 1], nrow(grid), ncol(grid), byrow = TRUE)
mask[is.na(mask)] = "#888888"
pics = list(
  grayscale(plate(bands$red), c(.12, .37)),
  grayscale(plate(bands$swir), c(.03, .30)),
  mask
)
points = subset(obs, station %in% c("BIS", "ATY"))
coords = crds(project(
  vect(points, geom = c("lon", "lat"), crs = "EPSG:4326"),
  crs(grid)
))
for (j in 1:3) {
  draw_panel(pics[[j]], j, 186, pw * 3 / 4)
  for (i in seq_len(nrow(points))) {
    mark(
      px[j] + pw * (coords[i, 1] - xmin(grid)) / (xmax(grid) - xmin(grid)),
      186 +
        pw * 3 / 4 * (ymax(grid) - coords[i, 2]) / (ymax(grid) - ymin(grid)),
      points$station[i]
    )
  }
}
label(25, 488, "BIS   Bismarck, overcast", 16, TRUE)
label(25, 513, "ATY   Watertown, clear", 16, TRUE)
label(438, 488, "Red reflectance was 0.276 vs 0.267.", 16)
label(438, 513, "At 1.61 µm it was 0.244 vs 0.058.", 16)
key(851, 488, "Clear", mask_colors[1])
key(1010, 488, "Probably clear", mask_colors[2])
key(851, 513, "Probably cloudy", mask_colors[3])
key(1010, 513, "Cloudy", mask_colors[4])

label(25, 576, "Utqiaġvik, Alaska", 23, TRUE)
label(
  241,
  581,
  "Sentinel-2A   ·   24 February 2023, 22:35 UTC   ·   42 × 28 km   ·   sun elevation 9°",
  18,
  color = muted
)
headings = c(
  "Red  ·  0.665 µm",
  "Shortwave infrared  ·  1.61 µm",
  "Copernicus 20 m scene classification"
)
for (j in 1:3) {
  label(px[j], 617, headings[j], 19, TRUE)
}
scl_colors = c(
  "#92999B",
  "#92999B",
  "#92999B",
  "#92999B",
  "#92999B",
  "#92999B",
  "#243B47",
  "#92999B",
  "#DCAD74",
  "#88512C",
  "#A58BBA",
  "#C9E1EA"
)
for (j in 1:3) {
  m = arctic_panels[[j]]
  if (j < 3) {
    pic = grayscale(m, quantile(m, c(.02, .98), na.rm = TRUE))
  } else {
    pic = matrix(scl_colors[m + 1], nrow(m), ncol(m))
    pic[is.na(pic)] = "#92999B"
  }
  draw_panel(pic, j, 648, pw * 2 / 3)
  mark(px[j] + pw / 2, 648 + pw / 3, "PABR")
}
label(25, 920, "PABR   Utqiaġvik airport", 16, TRUE)
label(25, 946, "Blowing snow and broken cloud 15 min later.", 15, color = muted)
key(430, 920, "Snow/ice", scl_colors[12])
key(550, 920, "Medium-probability cloud", scl_colors[9])
key(792, 920, "High-probability cloud", scl_colors[10])
key(1025, 920, "Thin cirrus", scl_colors[11])
label(
  461,
  946,
  "Other surfaces occupy less than 0.1% of the Arctic cutout.",
  15,
  color = muted
)
invisible(dev.off())
