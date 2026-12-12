# Assemble the comparison sheets from the two Dorian render runs.
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
out = file.path(dirname(normalizePath(script)), "dorian")
requested = commandArgs(TRUE)
studies = if (length(requested)) {
  match.arg(requested, c("opacity", "fusion"))
} else {
  c("opacity", "fusion")
}

for (study in studies) {
  opacity = study == "opacity"
  ids = if (opacity) {
    c("opacity-0.25x", "opacity-1x", "opacity-4x", "opacity-16x")
  } else {
    c("aligned-hrrr", "hrrr-goes", "goes-visible")
  }
  images = lapply(file.path(out, paste0(ids, ".png")), png::readPNG)
  stopifnot(all(vapply(
    images,
    function(x) identical(dim(x)[1:2], c(480L, 720L)),
    logical(1)
  )))
  columns = if (opacity) 2L else 3L
  panel_w = if (opacity) 540 else 480
  panel_h = panel_w * 2 / 3
  margin = 32
  gap = 16
  width = 2 * margin + columns * panel_w + (columns - 1) * gap
  height = 184 + 2 * panel_h + 72
  filename = file.path(out, paste0(study, "-comparison.png"))
  ragg::agg_png(filename, width, height, res = 72, background = "white")
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(
    xscale = c(0, width),
    yscale = c(0, height)
  ))
  label = function(value, x, y, size, bold = FALSE) {
    grid::grid.text(
      value,
      x,
      height - y,
      just = c("left", "top"),
      default.units = "native",
      gp = grid::gpar(
        fontfamily = "sans",
        fontsize = size,
        col = if (bold) "#18303C" else "#465963",
        fontface = if (bold) "bold" else "plain"
      )
    )
  }
  title = if (opacity) {
    "How cloud opacity changes Dorian’s eye"
  } else {
    "Dorian’s eye in the model and from space"
  }
  subtitle = if (opacity) {
    "HRRR · 1 September 2019, 18:00 UTC · Same cloud field, camera, illumination and exposure"
  } else {
    "Great Abaco, 1 September 2019 · HRRR at 18:00 UTC · GOES-16 scan at 18:01–18:03 UTC"
  }
  label(title, margin, 21, 37, TRUE)
  label(subtitle, margin, 72, 19)
  headings = if (opacity) {
    c(
      "0.25× extinction",
      "1×  ·  Original setting",
      "4× extinction",
      "16× extinction"
    )
  } else {
    c("HRRR alone", "HRRR + GOES", "GOES red-band observation")
  }
  for (row in 0:1) {
    y = 113 + row * (panel_h + 57)
    for (col in seq_len(columns)) {
      x = margin + (col - 1) * (panel_w + gap)
      i = if (opacity) row * columns + col else col
      img = images[[i]]
      caption = headings[i]
      if (!opacity && row == 1) {
        # Identical 240 x 160 pixel crop of each 375 km frame.
        img = if (length(dim(img)) == 2L) {
          img[165:324, 211:450]
        } else {
          img[165:324, 211:450, , drop = FALSE]
        }
        caption = if (col == 1L) "Eye and eyewall  ·  125 km across" else ""
      }
      label(caption, x, y, 21, TRUE)
      grid::grid.raster(
        img,
        x,
        height - (y + 30),
        width = panel_w,
        height = panel_h,
        just = c("left", "top"),
        default.units = "native"
      )
    }
  }
  footnote = if (opacity) {
    "Each view spans 375 km. Multipliers scale the optical depth along every ray through the volume."
  } else {
    "Top row spans 375 km. Both renders use the same daylight. The observation shows reflected sunlight in a single band."
  }
  label(footnote, margin, height - 37, 17)
  invisible(grDevices::dev.off())
}
