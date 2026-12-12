# Assemble the comparison after the default and --billows sparse-cumulus runs.
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
out = file.path(dirname(normalizePath(script)), "sparse-cumulus")
panels = c("goes", "hrrr", "fused", "billows")
headings = c(
  "GOES-16 visible observation",
  "HRRR alone",
  "HRRR with satellite footprints",
  "Oblique close-up with illustrative billows"
)
captions = c(
  "Visible red band · nominal 500 m sampling",
  "Model liquid water and ice · 3 km grid",
  "Same 42 × 28 km frame and daylight as HRRR alone",
  "22.5 km across · same footprints and column optical depths"
)
ragg::agg_png(
  file.path(out, "comparison.png"),
  width = 1200,
  height = 1014,
  res = 72,
  background = "white"
)
grid::grid.newpage()
grid::pushViewport(grid::viewport(xscale = c(0, 1200), yscale = c(0, 1014)))
for (i in seq_along(panels)) {
  x = 32 + ((i - 1) %% 2) * 576
  y = 110 + ((i - 1) %/% 2) * 443
  grid::grid.text(
    headings[i],
    x,
    1014 - y,
    just = c("left", "top"),
    default.units = "native",
    gp = grid::gpar(fontsize = 23, fontface = "bold", col = "#18303C")
  )
  grid::grid.raster(
    png::readPNG(file.path(out, paste0(panels[i], ".png"))),
    x,
    1014 - y - 35,
    width = 560,
    height = 560 * 2 / 3,
    just = c("left", "top"),
    default.units = "native"
  )
  grid::grid.text(
    captions[i],
    x,
    1014 - y - 416,
    just = c("left", "top"),
    default.units = "native",
    gp = grid::gpar(fontsize = 17, col = "#465963")
  )
  if (i == 1) {
    # One native HRRR grid spacing, at the scale of the observation panel.
    grid::grid.segments(
      x + 469,
      1014 - y - 424,
      x + 509,
      1014 - y - 424,
      default.units = "native",
      gp = grid::gpar(lwd = 3, col = "#18303C", lineend = "butt")
    )
    grid::grid.text(
      "3 km",
      x + 516,
      1014 - y - 424,
      just = "left",
      default.units = "native",
      gp = grid::gpar(fontsize = 16, col = "#18303C")
    )
  }
}
grid::grid.text(
  "Small cumulus off Daytona Beach",
  32,
  990,
  just = c("left", "top"),
  default.units = "native",
  gp = grid::gpar(fontsize = 39, fontface = "bold", col = "#18303C")
)
grid::grid.text(
  "Western Atlantic · 1 September 2019 · HRRR at 18:00 UTC · GOES-16 at 18:01–18:03 UTC",
  32,
  940,
  just = c("left", "top"),
  default.units = "native",
  gp = grid::gpar(fontsize = 20, col = "#465963")
)
invisible(grDevices::dev.off())
