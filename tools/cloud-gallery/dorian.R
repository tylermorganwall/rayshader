# Rscript tools/cloud-gallery/dorian.R
# Hurricane Dorian over Great Abaco, 1 September 2019 at 18 UTC.
options(rgl.useNULL = TRUE)
library(rayshader)
library(terra)
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
gallery_dir = dirname(normalizePath(script))
source(file.path(gallery_dir, "inputs.R"))
out = file.path(gallery_dir, "dorian")
dir.create(out, showWarnings = FALSE)
cache = Sys.getenv(
  "RAYSHADER_CLOUD_CACHE",
  file.path(tools::R_user_dir("rayshader", "cache"), "cloud-gallery")
)
mode = match.arg(
  if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else "original",
  c("original", "--opacity", "--fusion", "--review-storm", "--review-fusion")
)
study = mode != "original"
review = mode %in% c("--review-storm", "--review-fusion")
if (review) {
  out = file.path(gallery_dir, "feedback-gallery", "images")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  options(cores = as.integer(Sys.getenv("RAYSHADER_REVIEW_CORES", "4")))
}

levels = seq(1000, 100, -25)
weather = read_gallery_hrrr(cache, levels, cycle = "20190901-18")

# Start at the NHC eye fix, then find the circulation center independently of
# the cloud field using the lowest 850 hPa geopotential height within 75 km.
fix = vect(matrix(c(-77.1, 26.5), nrow = 1), crs = "EPSG:4326")
fix_xy = as.numeric(crds(project(fix, crs(weather))))
weather = crop(
  weather,
  ext(fix_xy[1] + c(-265500, 265500), fix_xy[2] + c(-205500, 205500))
)
xy = xyFromCell(weather, seq_len(ncell(weather)))
distance_to_fix = sqrt(rowSums(sweep(xy, 2, fix_xy)^2))
height_850 = values(weather[["height_850"]], mat = FALSE)
center_cell = which.min(ifelse(distance_to_fix <= 75000, height_850, Inf))
center = xy[center_cell, ]

# Keep the native 3 km horizontal grid and physical heights. The same liquid
# plus ice array drives both cameras and the vertical section.
cell_m = res(weather)[1]
dz = 400
altitude = seq(dz / 2, 18000 - dz / 2, dz)
profiles = interpolate_cloud_profiles(weather, levels, altitude)
density = aperm(
  array(profiles, c(ncol(weather), nrow(weather), length(altitude))),
  c(1, 3, 2)
)
offset_km = sweep(xy, 2, center) / 1000
radius_km = sqrt(rowSums(offset_km^2))
inner_core = radius_km <= 12
ring = radius_km >= 36 & radius_km <= 54
# Check that missing source records cannot account for the apparent opening.
source_fields = c(
  paste0("height_", levels),
  paste0("liquid_", levels),
  paste0("ice_", levels)
)
stopifnot(all(is.finite(values(weather[[source_fields]])[inner_core | ring, ])))
column_mean = rowMeans(profiles)
message(sprintf(
  "Median column-mean condensate: %.4f g/kg within 12 km, %.4f g/kg at 36–54 km. Model center %.1f km from NHC fix.",
  median(column_mean[inner_core]),
  median(column_mean[ring]),
  distance_to_fix[center_cell] / 1000
))

# Plot the native grid row through the model center. Each colored rectangle
# is a 3 km by 400 m cell; the color scale is shared across the entire slice.
if (!study) {
  section_cells = which(xy[, 2] == center[2] & abs(offset_km[, 1]) <= 108)
  breaks = c(
    0,
    0.001,
    0.01,
    0.05,
    0.2,
    0.5,
    max(1, max(profiles[section_cells, ])) + 0.01
  )
  colors = c("#F2F5F3", "#D0E4E2", "#87C4C4", "#3F929F", "#236076", "#13354D")
  ragg::agg_png(
    file.path(out, "eye-section.png"),
    width = 1260,
    height = 640,
    res = 120,
    background = "white"
  )
  par(
    mar = c(6.3, 4.3, 4.0, 1.4),
    mgp = c(2.4, 0.65, 0),
    las = 1,
    fg = "#354C54",
    family = "sans"
  )
  image(
    offset_km[section_cells, 1],
    altitude / 1000,
    profiles[section_cells, ],
    breaks = breaks,
    col = colors,
    xlab = "Distance from modeled center along the west–east grid row (km)",
    ylab = "km ASL",
    axes = FALSE,
    useRaster = TRUE,
    xaxs = "i",
    yaxs = "i"
  )
  axis(1, at = seq(-100, 100, 25))
  axis(2, at = seq(0, 18, 3))
  abline(v = 0, lty = 3, col = "#647881")
  title("A vertical cut through Hurricane Dorian’s eye", adj = 0, line = 2.1)
  mtext(
    "HRRR cloud liquid water + ice  ·  1 September 2019, 18 UTC",
    side = 3,
    line = 0.45,
    adj = 0
  )
  legend(
    "bottom",
    inset = c(0, -0.32),
    xpd = NA,
    horiz = TRUE,
    bty = "n",
    cex = 0.9,
    fill = colors,
    legend = c(
      "<0.001",
      "0.001–0.01",
      "0.01–0.05",
      "0.05–0.2",
      "0.2–0.5",
      ">0.5 g/kg"
    )
  )
  invisible(dev.off())
}

heightmap = raster_to_matrix(weather[["terrain"]])
water = raster_to_matrix(weather[["land"]]) < 0.5
height_shade(
  heightmap,
  texture = colorRampPalette(c("#4F6555", "#929881", "#A49B83"))(64)
) |>
  add_water(water, color = "#174963") |>
  plot_3d(heightmap, zscale = cell_m, solid = FALSE, shadow = FALSE)
origin_y = mean(rgl::par3d("bbox")[3:4])
size = c(ncol(weather), length(altitude) * dz / cell_m, nrow(weather))
# Pad the invisible box by one scene unit above and below the data. A lower
# face exactly at sea level can hide the ocean where the two surfaces coincide.
# The density bounds below still place the samples at their original altitudes.
box = rayrender::cube(
  y = mean(altitude) / cell_m - origin_y,
  xwidth = size[1],
  ywidth = size[2] + 2,
  zwidth = size[3]
)
# One extinction scale for the entire storm: optical depth 8 through 1 km at
# 1 g/kg. All clouds in the eye are included. Lighting is illustrative daylight.
extinction = 8 * cell_m / 1000
sky = tempfile(fileext = ".png")
png::writePNG(array(0.82, c(8, 16, 3)), sky)

# In rayshader's final camera coordinates, grid east points toward -X and
# grid north toward +Z. Center both cameras on the independently located eye.
scene_mid = c(
  mean(c(xmin(weather), xmax(weather))),
  mean(c(ymin(weather), ymax(weather)))
)
center_xz = c(-1, 1) * (center - scene_mid) / cell_m
views = switch(
  mode,
  original = c(overhead = 1, eyewall = 1),
  `--opacity` = c(
    "opacity-0.25x" = 0.25,
    "opacity-1x" = 1,
    "opacity-4x" = 4,
    "opacity-16x" = 16
  ),
  `--fusion` = c("aligned-hrrr" = 1, "hrrr-goes" = 1),
  `--review-storm` = c(D03 = 8),
  `--review-fusion` = c(D05 = 8, D06 = 4, D07 = 8, D08 = 16)
)
if (review) {
  ids = Sys.getenv("RAYSHADER_REVIEW_IDS", "")
  if (nzchar(ids)) {
    views = views[names(views) %in% strsplit(ids, ",", fixed = TRUE)[[1]]]
    stopifnot(length(views) > 0)
  }
}
if (mode == "--opacity") {
  in_frame = abs(offset_km[, 1]) <= 187.5 & abs(offset_km[, 2]) <= 125
  tau = rowSums(profiles[in_frame, , drop = FALSE]) * 8 * dz / 1000
  for (k in views) {
    message(sprintf(
      "%gx: %.1f%% of model columns block at least 95%% of direct overhead light.",
      k,
      100 * mean(k * tau >= -log(0.05))
    ))
  }
}
if (mode %in% c("--fusion", "--review-fusion")) {
  source(file.path(gallery_dir, "dorian-fusion.R"), local = TRUE)
  fusion = build_dorian_fusion(
    weather,
    profiles,
    altitude,
    center,
    fix_xy,
    cache,
    satellite_weight = 0.65,
    layer_depth_m = 1200
  )
  if (!review) {
    png::writePNG(fusion$reference, file.path(out, "goes-visible.png"))
    draw_dorian_fusion_section(
      fusion,
      weather[["terrain"]],
      fix_xy,
      altitude,
      file.path(out, "fusion-section.png")
    )
  }
}
for (view in names(views)) {
  overhead = view != "eyewall"
  field = switch(
    mode,
    `--fusion` = fusion[[view]],
    `--review-fusion` = fusion[[
      if (view == "D05") "aligned-hrrr" else "hrrr-goes"
    ]],
    density
  )
  cloud = rayrender::set_medium(
    box,
    rayrender::grid_medium(
      field,
      bounds = rbind(-size / 2, size / 2),
      density_scale = unname(views[view]),
      sigma_s = 0.999 * extinction,
      sigma_a = 0.001 * extinction,
      g = 0.65,
      haze = FALSE
    )
  )
  message("Rendering ", view)
  target = c(center_xz[1], if (overhead) 0 else 2, center_xz[2])
  camera_offset = if (overhead) c(0, 150, 0) else c(35, 82, -48)
  width_km = if (overhead) 375 else 180
  set.seed(20190901)
  render_highquality(
    filename = file.path(out, paste0(view, ".png")),
    scene_elements = cloud,
    camera_location = target + camera_offset,
    camera_lookat = target,
    camera_up = if (overhead) c(0, 0, 1) else c(0, 1, 0),
    fov = 0,
    ortho_dimensions = width_km * 1000 / cell_m * c(1, 2 / 3),
    width = if (mode == "--review-fusion") {
      432
    } else if (study) {
      720
    } else {
      900
    },
    height = if (mode == "--review-fusion") {
      288
    } else if (study) {
      480
    } else {
      600
    },
    samples = if (mode == "--review-fusion") {
      24
    } else if (study) {
      32
    } else {
      48
    },
    integrator_type = "nee",
    light_direction = 285,
    light_altitude = 30,
    light_intensity = 320,
    environment_light = sky,
    intensity_env = 0.68,
    iso = 110
  )
}
rgl::close3d()
