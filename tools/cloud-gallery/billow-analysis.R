# Run the Ozarks --matched-cover --billow-comparison gallery before this script.
# Measure the three reference scenes and compare regional relief on the exact
# grid used in the original Ozarks gallery. Quantiles summarize finite windows.
library(terra)
gallery = dirname(normalizePath(sub(
  "^--file=",
  "",
  grep("^--file=", commandArgs(), value = TRUE)
)))
pkgload::load_all(dirname(dirname(gallery)), quiet = TRUE)
source(file.path(gallery, "inputs.R"))
source(file.path(gallery, "texture-inputs.R"))
source(file.path(gallery, "billow-reference.R"))
cache = Sys.getenv(
  "RAYSHADER_CLOUD_CACHE",
  file.path(tools::R_user_dir("rayshader", "cache"), "cloud-gallery")
)
settings = read.csv(file.path(gallery, "matched-cover-scenes.csv"))
out = file.path(
  gallery,
  "texture-examples",
  "matched-cover",
  "ozarks",
  "billows"
)
regions = list()
for (id in c("ozarks", "midwest", "illinois")) {
  case = settings[settings$example == id, ]
  model = read_gallery_hrrr(cache, seq(1000, 400, -25), cycle = case$cycle)
  center = terra::project(
    matrix(c(case$lon, case$lat), 1),
    "EPSG:4326",
    crs(model)
  )
  center = xyFromCell(model, cellFromXY(model, center))
  scene = crop(
    rast(model[[1]]),
    ext(center[1] + c(-19500, 19500), center[2] + c(-16500, 16500))
  )
  reference = gallery_billow_reference(case, scene, cache, gallery)
  sample = do.call(rayshader:::estimate_cloud_texture, reference)
  v = values(sample)
  regions[[id]] = do.call(
    rbind,
    lapply(colnames(v), function(stat) {
      q = quantile(
        v[, stat],
        c(.1, .25, .5, .75, .9),
        na.rm = TRUE,
        names = FALSE
      )
      data.frame(
        scene = id,
        metric = stat,
        windows = sum(is.finite(v[, stat])),
        p10 = q[1],
        p25 = q[2],
        median = q[3],
        p75 = q[4],
        p90 = q[5]
      )
    })
  )
  if (id == "ozarks") {
    fine = disagg(scene, 24)
    xy = xyFromCell(fine, seq_len(ncell(fine)))
    bins = cellFromXY(sample, project(xy, crs(fine), crs(sample)))
    textures = list(
      uniform = "uniform",
      clustered = "clustered",
      matched = rayshader:::cloud_billow_on_grid(sample, fine)
    )
    modes = lapply(names(textures), function(mode) {
      height = rayshader:::cloud_billow_multiplier(
        xy,
        max(res(fine)),
        1,
        textures[[mode]]
      )
      # Each patch statistic uses the same horizontal sample positions. Exclude
      # slivers intersecting fewer than half of a full 3 km window.
      by_window = split(height, bins)
      sd_height = vapply(
        by_window,
        function(h) if (length(h) >= 288) sd(h) else NA_real_,
        numeric(1)
      )
      contrast = v[as.integer(names(sd_height)), "contrast"]
      valid = is.finite(sd_height) & is.finite(contrast)
      p = quantile(sd_height[valid], c(.1, .5, .9), names = FALSE)
      data.frame(
        mode = mode,
        windows = sum(valid),
        relief_sd_p10 = p[1],
        relief_sd_median = p[2],
        relief_sd_p90 = p[3],
        correlation_with_image_contrast = cor(
          sd_height[valid],
          contrast[valid],
          method = "spearman"
        )
      )
    })
    write.csv(
      do.call(rbind, modes),
      file.path(out, "relief-by-mode.csv"),
      row.names = FALSE
    )
    crests = gallery_bright_crests(reference)
    write.csv(crests, file.path(out, "bright-crests.csv"), row.names = FALSE)
    ozarks = sample
    ozarks_grid = fine
  }
}
write.csv(
  do.call(rbind, regions),
  file.path(out, "image-texture-ranges.csv"),
  row.names = FALSE
)

# Show the original camera frame at the same size in every panel.
labels = c(
  "Sentinel-2 red band",
  "Original GOES + puffs",
  "Clustered puffs",
  "Image-guided puffs"
)
captions = c(
  "Observed brightness",
  "Two fixed noise scales",
  "Seeded regions of smooth and rough relief",
  "Local texture from the matched Sentinel image"
)
files = c(
  "observed-red.png",
  "overhead-goes-puffs.png",
  "overhead-clustered-puffs.png",
  "overhead-matched-puffs.png"
)
images = lapply(file.path(out, files), png::readPNG)
ragg::agg_png(
  file.path(out, "comparison.png"),
  width = 924,
  height = 900,
  res = 110,
  background = "#ffffff"
)
grid::grid.newpage()
label = function(s, x, y, size, bold = FALSE) {
  grid::grid.text(
    s,
    x = x,
    y = y,
    just = c("left", "top"),
    gp = grid::gpar(
      fontsize = size,
      fontfamily = "Helvetica",
      fontface = if (bold) "bold" else "plain",
      col = "#252b32"
    )
  )
}
label("Arkansas Ozarks", .023, .987, 19, TRUE)
label("11 June 2024   ·   17:03 UTC   ·   39 × 33 km", .36, .978, 11)
for (i in seq_along(images)) {
  x = .023 + .49 * ((i - 1) %% 2)
  y = .935 - .467 * ((i - 1) %/% 2)
  label(labels[i], x, y, 13, TRUE)
  grid::grid.raster(
    images[[i]],
    x = x,
    y = y - .035,
    width = .46,
    height = .40,
    just = c("left", "top"),
    interpolate = TRUE
  )
  label(captions[i], x, y - .442, 9)
}
grDevices::dev.off()

# Use nearest-neighbour simply to show the actual 3 km measurement windows.
d = project(ozarks, ozarks_grid, method = "near")
units = c(
  "Relative contrast",
  "Correlation distance (m)",
  "Short-lag exponent H"
)
ragg::agg_png(
  file.path(out, "measured-windows.png"),
  width = 1170,
  height = 425,
  res = 105,
  background = "white"
)
par(mfrow = c(1, 3), mar = c(1, 1, 3, 3))
for (i in 1:3) {
  plot(
    d[[i]],
    axes = FALSE,
    col = hcl.colors(48, "Viridis"),
    colNA = "grey90",
    main = units[i],
    cex.main = 1.1
  )
}
grid::grid.text(
  "Each window is 3 km wide. Gray marks an unresolved estimate or insufficient cloudy pixels.",
  y = .06,
  gp = grid::gpar(fontfamily = "Helvetica", fontsize = 10, col = "#464e54")
)
grDevices::dev.off()
