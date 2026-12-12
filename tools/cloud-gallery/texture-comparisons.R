# Assemble the matched rayrender images after running texture-examples.R.
library(grid)
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
gallery = dirname(normalizePath(script))
out = file.path(gallery, "texture-examples")
scenes = read.csv(file.path(gallery, "texture-scenes.csv"))
# All layout coordinates are pixels from the top left of a 72 dpi device.
start_sheet = function(name, width, height) {
  ragg::agg_png(
    file.path(out, paste0(name, ".png")),
    width,
    height,
    res = 72,
    background = "#FAFBF8"
  )
  grid.newpage()
  pushViewport(viewport(xscale = c(0, width), yscale = c(height, 0)))
}
label = function(x, y, words, size, bold = FALSE, color = "#19332D") {
  grid.text(
    words,
    unit(x, "native"),
    unit(y, "native"),
    just = c("left", "top"),
    gp = gpar(
      fontsize = size,
      fontface = if (bold) "bold" else "plain",
      col = color
    )
  )
}
panel = function(scene, id, x, y, w, h) {
  im = png::readPNG(file.path(out, scene, paste0(id, ".png")))
  scale = min(w / dim(im)[2], h / dim(im)[1])
  grid.raster(
    im,
    unit(x + (w - scale * dim(im)[2]) / 2, "native"),
    unit(y, "native"),
    width = unit(scale * dim(im)[2] / 72, "inches"),
    height = unit(scale * dim(im)[1] / 72, "inches"),
    just = c("left", "top")
  )
}
if ("--matched-cover" %in% commandArgs(TRUE)) {
  cases = read.csv(file.path(gallery, "matched-cover-scenes.csv"))
  rows = lapply(seq_len(nrow(cases)), function(i) {
    case = cases[i, ]
    metrics = read.csv(file.path(
      out,
      "matched-cover",
      case$example,
      "metrics.csv"
    ))
    stopifnot(identical(
      metrics$method,
      c("goes", "goes-edge-2000m", "sen2cor")
    ))
    native = metrics[1, ]
    warped = metrics[2, ]
    sentinel = metrics[3, ]
    stopifnot(
      abs(native$flagged_pct_of_valid - warped$flagged_pct_of_valid) < 1e-6
    )
    data.frame(
      case,
      read.csv(file.path(out, "matched-cover", case$example, "depth.csv")),
      common_valid_pct = sentinel$common_valid_pct,
      sen2cor_cover_pct = sentinel$common_cover_pct,
      goes_cover_pct = native$common_cover_pct,
      goes_2km_cover_pct = warped$common_cover_pct,
      sen2cor_edges = sentinel$common_edge_count,
      goes_edges = native$common_edge_count,
      goes_2km_edges = warped$common_edge_count,
      raw_agreement_pct = native$agreement_sen2cor_pct,
      noise_agreement_pct = warped$agreement_sen2cor_pct,
      mean_model_tau = native$mean_model_tau,
      mean_goes_2km_added_tau = warped$mean_added_tau,
      mean_sen2cor_added_tau = sentinel$mean_added_tau
    )
  })
  cover = do.call(rbind, rows)
  cover = cover[order(cover$sen2cor_cover_pct), ]
  write.csv(
    cover,
    file.path(out, "matched-cover", "summary.csv"),
    row.names = FALSE
  )
  # Show every pair together, with original GOES and red-band controls at full
  # resolution on the three cover-specific sheets below.
  start_sheet(
    file.path("matched-cover", "overview"),
    1190,
    140 + 276 * ceiling(nrow(cover) / 2)
  )
  label(22, 17, "How closely does 2 km GOES noise resemble Sen2Cor?", 29, TRUE)
  label(
    22,
    58,
    "Ten matched cloud fields sorted by Sen2Cor cover   ·   39 × 33 km per view   ·   Both renders use HRRR and added puffs",
    17
  )
  for (x in c(22, 614)) {
    label(x, 99, "GOES with 2 km noise", 17, TRUE)
    label(x + 277, 99, "Sen2Cor", 17, TRUE)
  }
  for (i in seq_len(nrow(cover))) {
    case = cover[i, ]
    x = 22 + ((i - 1) %% 2) * 592
    y = 142 + ((i - 1) %/% 2) * 276
    label(
      x,
      y,
      sprintf("%s   ·   %.1f%% cloud", case$title, case$sen2cor_cover_pct),
      18,
      TRUE
    )
    dir = file.path("matched-cover", case$example)
    panel(dir, "overhead-goes-edge-2000m-puffs", x, y + 29, 267, 226)
    panel(dir, "overhead-sen2cor-puffs", x + 277, y + 29, 267, 226)
  }
  invisible(dev.off())
  groups = split(
    seq_len(nrow(cover)),
    cut(cover$sen2cor_cover_pct, c(-Inf, 25, 70, Inf))
  )
  page_titles = c(
    "Sparse cloud cover",
    "Broken cloud cover",
    "Dense cloud cover"
  )
  products = c(
    "overhead-goes-puffs",
    "overhead-goes-edge-2000m-puffs",
    "overhead-sen2cor-puffs",
    "observed-red"
  )
  headings = c(
    "Original GOES + puffs",
    "GOES · 2 km noise + puffs",
    "Sen2Cor + puffs",
    "Observed Sentinel-2 red"
  )
  xs = 24 + 337 * (seq_along(products) - 1)
  for (i in seq_along(groups)) {
    start_sheet(
      file.path("matched-cover", paste0("comparison-", i)),
      1370,
      208 + 309 * length(groups[[i]])
    )
    label(24, 20, paste(page_titles[i], "with 2 km GOES edge noise"), 29, TRUE)
    label(
      24,
      63,
      "Matched overhead views   ·   39 × 33 km each   ·   125 m pixels   ·   Identical puff settings within each row",
      17
    )
    for (j in seq_along(products)) {
      label(xs[j], 107, headings[j], 19, TRUE)
    }
    for (k in seq_along(groups[[i]])) {
      case = cover[groups[[i]][k], ]
      row_y = 155 + 309 * (k - 1)
      label(24, row_y, case$title, 21, TRUE)
      label(
        390,
        row_y + 3,
        sprintf(
          "%s    ·    Sen2Cor %.1f%% cloudy    ·    Original GOES %.1f%% cloudy    ·    %.0f%% jointly valid    ·    Optical depth %s",
          format(as.Date(substr(case$sentinel_utc, 1, 10)), "%d %b %Y"),
          case$sen2cor_cover_pct,
          case$goes_cover_pct,
          case$common_valid_pct,
          if (case$optical_depth_pixels) {
            sprintf("%.1f", case$optical_depth_median)
          } else {
            "unavailable"
          }
        ),
        16
      )
      for (j in seq_along(products)) {
        panel(
          file.path("matched-cover", case$example),
          products[j],
          xs[j],
          row_y + 30,
          312,
          264
        )
      }
    }
    label(
      24,
      148 + 309 * length(groups[[i]]),
      "Cloud cover uses the area observed by both masks. All red-band panels use the same reflectance scale. Gray fills missing red-band data.",
      15
    )
    label(
      24,
      172 + 309 * length(groups[[i]]),
      "Optical depth is the median daytime GOES retrieval over qualifying native cloudy pixels. The renderings use the same illustrative puff opacity.",
      15
    )
    invisible(dev.off())
  }
  quit(save = "no")
}
if ("--goes-edges" %in% commandArgs(TRUE)) {
  scene = "midwest"
  ids = c(
    "goes-puffs",
    "goes-edge-0m-puffs",
    "goes-edge-1000m-puffs",
    "goes-edge-2000m-puffs"
  )
  titles = c(
    "Original GOES mask",
    "Rounded edges only",
    "Horizontal noise · up to 1 km",
    "Horizontal noise · up to 2 km"
  )
  stats = read.csv(file.path(out, scene, "goes-edge-footprints.csv"))
  cover = stats$flagged_pct_of_valid
  stopifnot(nrow(stats) == 4, all(is.finite(cover)), diff(range(cover)) < 1e-6)
  start_sheet("midwest-goes-edges", 1480, 1020)
  label(22, 16, "Breaking up the GOES cloud grid south of St. Louis", 30, TRUE)
  label(
    22,
    60,
    "1 June 2024    ·    HRRR 17:00 UTC    ·    GOES-16 17:01–17:04    ·    Sentinel-2B 17:03",
    17
  )
  for (i in 1:4) {
    x = 22 + ((i - 1) %% 2) * 483
    y = 110 + ((i - 1) %/% 2) * 440
    label(x, y, titles[i], 20, TRUE)
    panel(scene, paste0("overhead-", ids[i]), x, y + 35, 455, 385)
  }
  label(988, 110, "Observed Sentinel-2 red band", 20, TRUE)
  panel(scene, "observed-red", 988, 145, 455, 385)
  label(988, 550, "Sen2Cor with added puffs", 20, TRUE)
  panel(scene, "overhead-sen2cor-puffs", 988, 585, 455, 385)
  label(
    22,
    989,
    sprintf(
      "All four GOES renderings retain %.1f%% cloud footprint over this 39 × 33 km scene. Each uses the same added-puff model and lighting.",
      cover[1]
    ),
    16
  )
  invisible(dev.off())

  start_sheet("midwest-goes-edges-oblique", 1160, 837)
  label(22, 16, "The same GOES cloud fields in oblique view", 30, TRUE)
  label(22, 60, "South of St. Louis    ·    1 June 2024    ·    19 km view", 17)
  for (i in 1:4) {
    x = 22 + ((i - 1) %% 2) * 574
    y = 110 + ((i - 1) %/% 2) * 361
    label(x, y, titles[i], 20, TRUE)
    panel(scene, ids[i], x, y + 35, 540, 304)
  }
  invisible(dev.off())
  quit(save = "no")
}
if ("--overhead" %in% commandArgs(TRUE)) {
  # Use identical display dimensions for every image, including the reference.
  scene = "midwest"
  red = "observed-red"
  render_ids = c(
    "hrrr",
    "perlin",
    "goes",
    "fmask",
    "sen2cor",
    "goes-puffs",
    "fmask-puffs",
    "sen2cor-puffs"
  )
  ids = c(red, paste0("overhead-", render_ids))
  for (id in ids) {
    dims = dim(png::readPNG(file.path(out, scene, paste0(id, ".png"))))
    stopifnot(identical(dims[1:2], c(264L, 312L)))
  }
  start_sheet("midwest-overhead", 1472, 575)
  label(20, 14, "Low clouds south of St. Louis, seen from above", 32, TRUE)
  label(
    20,
    59,
    "1 June 2024    ·    HRRR 17:00 UTC    ·    Sentinel-2B 17:03 UTC",
    18
  )
  titles = c(
    "HRRR with Fmask-guided texture",
    "Observed Sentinel-2B red band",
    "HRRR with Fmask-guided texture and puffs"
  )
  for (i in 1:3) {
    x = 20 + (i - 1) * 482
    label(x, 101, titles[i], 20, TRUE)
    panel(
      scene,
      c("overhead-fmask", red, "overhead-fmask-puffs")[i],
      x,
      136,
      468,
      396
    )
  }
  label(
    20,
    548,
    "Grid north is up. Each panel covers the same 39 × 33 km at 125 m per source pixel.",
    16
  )
  invisible(dev.off())

  start_sheet("midwest-overhead-variants", 1222, 1248)
  label(20, 14, "St. Louis cloud inputs from directly overhead", 31, TRUE)
  label(
    20,
    58,
    "1 June 2024    ·    39 × 33 km    ·    125 m per source pixel    ·    Grid north up",
    17
  )
  titles = c(
    "Observed Sentinel-2B red band",
    "HRRR alone",
    "HRRR + Perlin",
    "GOES-guided texture",
    "Fmask-guided texture",
    "Sen2Cor-guided texture",
    "GOES with added puffs",
    "Fmask with added puffs",
    "Sen2Cor with added puffs"
  )
  for (i in seq_along(ids)) {
    x = 20 + ((i - 1) %% 3) * 400
    y = 104 + ((i - 1) %/% 3) * 380
    label(x, y, titles[i], 19, TRUE)
    panel(scene, ids[i], x, y + 34, 382, 382 * 264 / 312)
  }
  invisible(dev.off())
  quit(save = "no")
}
times = c(
  summer = "1 June 2024    ·    HRRR 17:00 UTC    ·    Sentinel-2B 17:05    ·    GOES-16 17:06–17:09",
  midwest = "1 June 2024    ·    HRRR 17:00 UTC    ·    Sentinel-2B 17:03    ·    GOES-16 17:01–17:04",
  snow = "6 January 2023    ·    HRRR 18:00 UTC    ·    Sentinel-2B 18:01    ·    GOES-16 18:01–18:04"
)
for (scene in names(times)) {
  start_sheet(scene, 1392, 1028)
  label(20, 14, scenes$title[scenes$example == scene], 32, TRUE)
  label(20, 56, times[[scene]], 16)
  starts = c(20, 478, 936)
  for (i in 1:3) {
    label(
      starts[i],
      96,
      c("HRRR alone", "HRRR + Perlin", "Observed Sentinel-2 red band")[i],
      19,
      TRUE
    )
    panel(
      scene,
      c("hrrr", "perlin", "observed-red")[i],
      starts[i],
      124,
      436,
      230
    )
  }
  label(
    20,
    378,
    "Redistribute the modeled cloud within each 3 km cell and altitude layer",
    22,
    TRUE
  )
  products = c(
    "GOES Enterprise  ·  2 km at nadir",
    "HLS Fmask  ·  30 m",
    "Sen2Cor  ·  20 m"
  )
  for (i in 1:3) {
    label(starts[i], 415, products[i], 17)
    panel(scene, c("goes", "fmask", "sen2cor")[i], starts[i], 441, 436, 230)
  }
  label(
    20,
    690,
    "Allow extra puffs where the satellite footprint exceeds the modeled cloud",
    22,
    TRUE
  )
  for (i in 1:3) {
    panel(
      scene,
      paste0(c("goes", "fmask", "sen2cor")[i], "-puffs"),
      starts[i],
      731,
      436,
      230
    )
  }
  label(
    20,
    987,
    "Each oblique view is 19 km wide with 125 m horizontal voxels. The overhead observation shows the full 39 × 33 km volume footprint.",
    15
  )
  invisible(dev.off())
}
start_sheet("polar-orbiters", 1536, 1016)
label(20, 14, "Landsat, VIIRS and MODIS with HRRR", 32, TRUE)
starts = c(20, 401, 782, 1163)
for (i in 1:4) {
  label(
    starts[i],
    64,
    c(
      "HRRR alone",
      "HRRR + Perlin",
      "Satellite-guided texture",
      "Allow extra satellite puffs"
    )[i],
    18,
    TRUE
  )
}
for (j in 1:3) {
  scene = c("landsat", "viirs", "modis")[j]
  y = 110 + (j - 1) * 299
  title = c(
    "Landsat 8 near Jacksboro, Texas    ·    1 June 2024    ·    HRRR 17:00 UTC    ·    Landsat 17:07",
    "NOAA-20 VIIRS near Port Arthur, Texas    ·    1 October 2026    ·    HRRR 19:00 UTC    ·    VIIRS 19:03",
    "Terra MODIS northeast of Houston    ·    1 June 2024    ·    HRRR 16:00 UTC    ·    MODIS 16:20–16:25"
  )[j]
  label(20, y, title, 18, TRUE)
  for (i in 1:4) {
    panel(
      scene,
      c("hrrr", "perlin", scene, paste0(scene, "-puffs"))[i],
      starts[i],
      y + 31,
      350,
      197
    )
  }
  label(
    20,
    y + 239,
    c(
      "Landsat 8 supplies an independent 30 m HLS L30 Fmask footprint. Small cloud patches fall inside individual HRRR cells.",
      "VIIRS supplies a 750 m cloud mask at nadir. The render uses the cloudy and probably cloudy classes with the highest-quality flag.",
      "MODIS supplies a 1 km liquid-water phase retrieval. Transparent pixels in the mapped product have no influence."
    )[j],
    15
  )
}
invisible(dev.off())

start_sheet("joint", 1392, 451)
label(20, 16, "Fine cloud footprints with GOES optical depth", 30, TRUE)
label(
  20,
  62,
  "East Texas    ·    1 June 2024    ·    17:00 UTC HRRR    ·    19 km oblique views with identical camera and light",
  17
)
for (i in 1:3) {
  x = c(20, 478, 936)[i]
  label(
    x,
    107,
    c(
      "GOES footprint",
      "Sentinel-2 footprint",
      "Sentinel-2 footprint + GOES depth"
    )[i],
    18,
    TRUE
  )
  panel(
    "summer",
    c("goes-puffs", "sen2cor-puffs", "joint-puffs")[i],
    x,
    140,
    436,
    245
  )
}
label(
  20,
  401,
  "Left and middle use a nominal optical depth of 6 in full footprints. Right uses good daytime GOES retrievals where both instruments detect cloud.",
  16
)
invisible(dev.off())

start_sheet("sky", 1374, 706)
label(20, 14, "Looking up at the East Texas clouds", 32, TRUE)
label(
  20,
  62,
  "The same midday cloud fields relit at 7:58 p.m. CDT. Camera, sunset sky and exposure match across all five views.",
  17
)
ids = c("hrrr", "goes-puffs", "fmask-puffs", "sen2cor-puffs", "joint-puffs")
titles = c(
  "HRRR alone",
  "GOES footprint",
  "HLS Fmask footprint",
  "Sen2Cor footprint",
  "Sen2Cor + GOES optical depth"
)
for (i in seq_along(ids)) {
  x = 20 + ((i - 1) %% 3) * 455
  y = 106 + ((i - 1) %/% 3) * 288
  label(x, y, titles[i], 18, TRUE)
  panel("summer", paste0("sky-", ids[i]), x, y + 32, 431, 242)
}
label(930, 394, "Observed red band · overhead at 17:05 UTC", 18, TRUE)
panel("summer", "observed-red", 930, 426, 431, 242)
invisible(dev.off())
