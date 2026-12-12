#' @param cases Gallery scenes in display order.
#' @param paths Paths to their full-resolution renders.
#' @param filename Output PNG.
#' @param sunset Default `FALSE`. Label the scenes with their local sunset lighting.
#' @keywords internal
draw_cloud_gallery = function(cases, paths, filename, sunset = FALSE) {
  width = 1720
  height = 1610
  margin = 46
  gutter = 25
  panel_width = (width - 2 * margin - 2 * gutter) / 3
  panel_height = panel_width * 2 / 3
  ragg::agg_png(
    filename,
    width = width,
    height = height,
    res = 72,
    background = "#FFFFFF"
  )
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(
    xscale = c(0, width),
    yscale = c(0, height)
  ))

  # All positions here are pixels measured from the top-left of the page.
  label = function(value, x, y, size, bold = FALSE, color = "#18303C") {
    grid::grid.text(
      value,
      x,
      height - y,
      just = c("left", "top"),
      default.units = "native",
      gp = grid::gpar(
        fontfamily = "sans",
        fontsize = size,
        col = color,
        fontface = if (bold) "bold" else "plain"
      )
    )
  }
  title = if (sunset) {
    "The same clouds at sunset"
  } else {
    "Rendering cloud data across scales"
  }
  label(title, margin, 26, 42, TRUE)
  label(
    if (sunset) {
      "1 June 2024 · HRRR 18:00 UTC and GOES-16 18:01–18:04 UTC · Local evening sky, Sun 0.5° above the horizon"
    } else {
      "NOAA HRRR analysis · 1 June 2024, 18:00 UTC     /     GOES-16 scan · 18:01–18:04 UTC"
    },
    margin,
    84,
    21,
    color = "#465963"
  )
  headings = c(
    "Monterey Bay  /  The same low clouds at three map sizes",
    "Gulf Coast  /  Three inputs over the same area",
    "From one local cloud to a Great Lakes weather system"
  )
  for (i in seq_len(nrow(cases))) {
    column = (i - 1L) %% 3L
    row = (i - 1L) %/% 3L
    x = margin + column * (panel_width + gutter)
    y = 148 + row * 482
    if (column == 0) {
      label(headings[row + 1L], margin, y, 24, TRUE)
    }
    image_y = y + 39
    grid::grid.raster(
      png::readPNG(paths[i]),
      x,
      height - image_y,
      width = panel_width,
      height = panel_height,
      just = c("left", "top"),
      default.units = "native"
    )
    label(
      sprintf(
        "%s  ·  %d × %d km",
        cases$title[i],
        cases$width_km[i],
        cases$depth_km[i]
      ),
      x,
      image_y + panel_height + 9,
      21,
      TRUE
    )
    label(
      cases$caption[i],
      x,
      image_y + panel_height + 38,
      18,
      color = "#465963"
    )
  }
  label(
    "Vertical exaggeration is 4× for California weather and the Great Lakes, 2× for the Gulf Coast and 1× for Big Sur.",
    margin,
    height - 43,
    18,
    color = "#465963"
  )
}

#' @param sections Matrices of render density across the middle row of the three Gulf scenes.
#' @param altitude Altitudes of vertical cell centers in metres.
#' @param ground Terrain elevations along the transect in metres.
#' @param width_km Width of the transect in projected kilometres.
#' @param filename Output PNG.
#' @keywords internal
draw_gulf_sections = function(sections, altitude, ground, width_km, filename) {
  ragg::agg_png(
    filename,
    width = 1440,
    height = 960,
    res = 145,
    background = "white"
  )
  on.exit(grDevices::dev.off())
  layout(matrix(1:4), heights = c(1, 1, 1.2, 0.23))
  par(
    oma = c(1, 1, 4.3, 1),
    family = "sans",
    las = 1,
    col.axis = "#465963",
    col.lab = "#18303C",
    fg = "#18303C"
  )
  titles = c(
    "HRRR liquid and ice on 21 pressure levels",
    "HRRR at 700 hPa, with 1 km of assumed thickness",
    "GOES-16 cloud tops, with 1.5 km of assumed thickness"
  )
  colors = c("#F1F5F6", "#C8E6E5", "#8DCBC8", "#49A5A5", "#237D86", "#14526D")
  breaks = c(0, 0.001, 0.01, 0.04, 0.1, 0.2, max(1, max(unlist(sections))))
  x = (seq_along(ground) - 0.5) * width_km / length(ground)
  top_km = (max(altitude) + (altitude[2] - altitude[1]) / 2) / 1000
  ids = c("gulf-volume", "gulf-slice", "gulf-satellite")
  for (i in seq_along(ids)) {
    par(mar = c(if (i == 3) 3.2 else 0.7, 3.7, 1.6, 1))
    image(
      x,
      altitude / 1000,
      sections[[ids[i]]],
      breaks = breaks,
      col = colors,
      xlim = c(0, width_km),
      ylim = c(0, top_km),
      xaxs = "i",
      yaxs = "i",
      axes = FALSE,
      xlab = "",
      ylab = "km ASL",
      useRaster = TRUE
    )
    polygon(
      c(0, x, width_km, width_km, 0),
      c(ground[1], ground, tail(ground, 1), 0, 0) / 1000,
      col = "#73776E",
      border = NA
    )
    axis(
      2,
      at = seq(0, top_km, length.out = 5),
      lwd = 0,
      lwd.ticks = 1,
      tck = -0.012,
      cex.axis = 0.8
    )
    if (i == 3) {
      axis(
        1,
        at = seq(0, width_km, length.out = 7),
        lwd = 0,
        lwd.ticks = 1,
        tck = -0.02,
        cex.axis = 0.85
      )
      mtext(
        "Distance from the western edge (km)",
        side = 1,
        line = 2.1,
        cex = 0.85
      )
    }
    mtext(titles[i], side = 3, line = 0.25, adj = 0, cex = 0.9, font = 2)
  }
  par(mar = c(0, 1, 0, 1))
  plot.new()
  legend(
    "center",
    c("<0.001", "0.001–0.01", "0.01–0.04", "0.04–0.1", "0.1–0.2", ">0.2"),
    fill = colors,
    horiz = TRUE,
    bty = "n",
    cex = 0.85,
    border = NA
  )
  mtext(
    "A vertical cut through the Gulf Coast clouds",
    side = 3,
    outer = TRUE,
    line = 2.45,
    adj = 0.035,
    cex = 1.55,
    font = 2
  )
  mtext(
    "Middle grid row across all three renders. Altitudes are above sea level.",
    side = 3,
    outer = TRUE,
    line = 1.05,
    adj = 0.035,
    cex = 0.85
  )
  mtext(
    "Color shows render density. HRRR uses liquid + ice in g/kg. GOES uses 0.04 inside the assumed layer.",
    side = 1,
    outer = TRUE,
    line = -0.1,
    cex = 0.75
  )
}
