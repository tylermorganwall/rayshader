# Rscript tools/cloud-gallery/sparse-thresholds.R
# Change one detection setting at a time in the archived Daytona scene.
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
gallery_dir = dirname(normalizePath(script))
out = file.path(gallery_dir, "sparse-cumulus")
work = tempfile("daytona-thresholds-")
dir.create(work)
cases = data.frame(
  id = c("baseline", "low", "high", "warm", "one", "ten"),
  red_contrast = c(.055, .025, .11, .055, .055, .055),
  min_kelvin = c(283, 283, 283, 294, 283, 283),
  min_cells = c(3, 3, 3, 3, 1, 10)
)
metrics = vector("list", nrow(cases))
for (i in seq_len(nrow(cases))) {
  case = cases[i, ]
  directory = file.path(work, case$id)
  status = system2(
    file.path(R.home("bin"), "Rscript"),
    c(
      shQuote(file.path(gallery_dir, "sparse-cumulus.R")),
      "--threshold-case",
      case$red_contrast,
      case$min_kelvin,
      case$min_cells,
      shQuote(directory)
    )
  )
  stopifnot(status == 0)
  metrics[[i]] = read.csv(file.path(directory, "metrics.csv"))
  message("Finished ", case$id)
}
metrics = data.frame(case = cases$id, do.call(rbind, metrics))
write.csv(metrics, file.path(out, "threshold-summary.csv"), row.names = FALSE)

#' @param ids Case identifiers in display order.
#' @param labels Column titles.
#' @param title Figure title.
#' @param note Settings held constant.
#' @param filename Output PNG path.
#' @param work Directory containing one mask, observation and render per case.
#' @param metrics Per-case counts and coverage.
#' @keywords internal
draw_threshold_comparison = function(
  ids,
  labels,
  title,
  note,
  filename,
  work,
  metrics
) {
  panel = if (length(ids) == 3) 485 else 403
  h = panel * 2 / 3
  width = length(ids) * (panel + 16) + 44
  height = ceiling(2 * h + 245)
  ragg::agg_png(filename, width, height, res = 72, background = "white")
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(
    xscale = c(0, width),
    yscale = c(0, height)
  ))
  label = function(text, x, y, size, bold = FALSE) {
    grid::grid.text(
      text,
      x,
      height - y,
      just = c("left", "top"),
      default.units = "native",
      gp = grid::gpar(
        fontfamily = "sans",
        fontsize = size,
        col = if (bold) "#18303C" else "#405965",
        fontface = if (bold) "bold" else "plain"
      )
    )
  }
  tile = function(img, x, y, interpolate = TRUE) {
    grid::grid.raster(
      img,
      x,
      height - y,
      width = panel,
      height = h,
      interpolate = interpolate,
      just = c("left", "top"),
      default.units = "native"
    )
  }
  label(title, 30, 17, 35, TRUE)
  label(note, 30, 64, 19)
  label(
    "Overhead observation · teal marks the detected footprint across 42 × 28 km",
    30,
    101,
    18
  )
  observed = png::readPNG(file.path(work, "baseline", "goes.png"))
  for (i in seq_along(ids)) {
    x = 30 + (i - 1) * (panel + 16)
    directory = file.path(work, ids[i])
    row = metrics[metrics$case == ids[i], ]
    mask = png::readPNG(file.path(directory, "mask.png"))
    stopifnot(
      identical(dim(mask), dim(observed)),
      all(mask %in% 0:1),
      abs(100 * mean(mask) - row$coverage_percent) < 1e-6
    )
    overlay = array(observed, c(dim(observed), 3))
    teal = c(.04, .82, .72)
    for (ch in 1:3) {
      overlay[,, ch] = observed * (1 - .54 * mask) + teal[ch] * .54 * mask
    }
    label(labels[i], x, 133, 22, TRUE)
    tile(overlay, x, 162, FALSE)
    label(
      sprintf(
        "%.1f%% covered   ·   %d complete puffs",
        row$coverage_percent,
        row$complete_objects
      ),
      x,
      168 + h,
      17
    )
    tile(png::readPNG(file.path(directory, "billows.png")), x, 218 + h)
  }
  label(
    "Oblique close-up · 22.5 km across · same camera, daylight, exposure and billow seeds",
    30,
    191 + h,
    18
  )
}
draw_threshold_comparison(
  c("low", "baseline", "high"),
  c(
    "+0.025  ·  Lower contrast",
    "+0.055  ·  Gallery setting",
    "+0.110  ·  Higher contrast"
  ),
  "Which puffs clear the visible threshold?",
  "Daytona Beach · GOES-16, 1 September 2019 · IR ≥ 283 K · minimum 3 connected cells",
  file.path(out, "visible-thresholds.png"),
  work,
  metrics
)
draw_threshold_comparison(
  c("baseline", "warm", "one", "ten"),
  c(
    "283 K  ·  3 cells  (gallery)",
    "294 K  ·  3 cells",
    "283 K  ·  1 cell",
    "283 K  ·  10 cells"
  ),
  "How temperature and minimum area change the clouds",
  "Daytona Beach · same GOES-16 scan · visible contrast fixed at +0.055 above ocean background",
  file.path(out, "temperature-size-thresholds.png"),
  work,
  metrics
)

#' @param channels Co-registered red reflectance, IR brightness temperature, and cloud mask matrices.
#' @param filename Output PNG path.
#' @keywords internal
draw_daytona_inputs = function(channels, filename) {
  width = 1284
  height = 440
  panel = 400
  ragg::agg_png(filename, width, height, res = 72, background = "white")
  on.exit(grDevices::dev.off())
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(
    xscale = c(0, width),
    yscale = c(0, height)
  ))
  text_at = function(value, x, y, size, bold = FALSE) {
    grid::grid.text(
      value,
      x,
      height - y,
      just = c("left", "top"),
      default.units = "native",
      gp = grid::gpar(
        fontsize = size,
        col = if (bold) "#18303C" else "#405965",
        fontface = if (bold) "bold" else "plain"
      )
    )
  }
  text_at("What GOES-16 saw off Daytona Beach", 26, 14, 32, TRUE)
  text_at(
    "Same 42 × 28 km frame · 1 September 2019, 18:01–18:03 UTC",
    26,
    58,
    18
  )
  titles = c(
    "C02  ·  Red reflectance",
    "C13  ·  IR brightness temperature",
    "ABI cloud mask  ·  Cross-check"
  )
  red_palette = grDevices::gray(seq(0, 1, length.out = 128))
  ir_palette = grDevices::hcl.colors(128, "Inferno")
  palettes = list(red_palette, ir_palette)
  limits = list(c(.03, .25), c(293, 296.2))
  for (i in 1:3) {
    x = 26 + (i - 1) * 416
    text_at(titles[i], x, 95, 19, TRUE)
    field = channels[[i]]
    if (i < 3) {
      z = pmin(pmax((field - limits[[i]][1]) / diff(limits[[i]]), 0), 1)
      colors = palettes[[i]][1 + round(127 * z)]
    } else {
      colors = ifelse(
        is.na(field),
        "#C2BAA0",
        ifelse(field, "#F0F2F0", "#294B60")
      )
    }
    grid::grid.raster(
      grDevices::as.raster(matrix(colors, nrow(field), ncol(field))),
      x,
      height - 125,
      width = panel,
      height = panel * 2 / 3,
      default.units = "native",
      just = c("left", "top"),
      interpolate = FALSE
    )
    if (i < 3) {
      grid::grid.raster(
        grDevices::as.raster(matrix(palettes[[i]], nrow = 1)),
        x + 82,
        height - 405,
        width = 218,
        height = 10,
        default.units = "native",
        just = c("left", "top")
      )
      text_at(if (i == 1) "≤ 0.03" else "293.0 K", x, 401, 15)
      text_at(if (i == 1) "≥ 0.25" else "296.2 K", x + 310, 401, 15)
    } else {
      grid::grid.rect(
        x + 8,
        height - 411,
        width = 13,
        height = 13,
        default.units = "native",
        gp = grid::gpar(fill = "#294B60", col = NA)
      )
      text_at("Clear", x + 22, 401, 16)
      grid::grid.rect(
        x + 113,
        height - 411,
        width = 13,
        height = 13,
        default.units = "native",
        gp = grid::gpar(fill = "#F0F2F0", col = "#A4AEB2")
      )
      text_at("Cloudy", x + 127, 401, 16)
      grid::grid.rect(
        x + 236,
        height - 411,
        width = 13,
        height = 13,
        default.units = "native",
        gp = grid::gpar(fill = "#C2BAA0", col = NA)
      )
      text_at("Unavailable", x + 250, 401, 16)
    }
  }
}
draw_daytona_inputs(
  readRDS(file.path(work, "baseline", "inputs.rds")),
  file.path(out, "detection-inputs.png")
)
