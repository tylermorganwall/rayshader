# Diagnostic maps and controlled 3D views for land-cumulus.R.
library(grid)
ink = "#193441"
muted = "#47616d"
open_sheet = function(filename, width, height) {
  ragg::agg_png(
    file.path(out, filename),
    width,
    height,
    res = 72,
    background = "white"
  )
  grid.newpage()
  pushViewport(viewport(xscale = c(0, width), yscale = c(height, 0)))
}
label = function(x, y, content, size, bold = FALSE, color = ink) {
  grid.text(
    content,
    x,
    y,
    just = c("left", "top"),
    default.units = "native",
    gp = gpar(
      fontsize = size,
      fontface = if (bold) "bold" else "plain",
      col = color
    )
  )
}
tile = function(x, y, image, width, height) {
  # Raster height is a length. Give it positive size on the inverted Y axis.
  grid.raster(
    image,
    x = unit(x, "native"),
    y = unit(y, "native"),
    width = unit(width / 72, "inches"),
    height = unit(height / 72, "inches"),
    just = c("left", "top"),
    interpolate = FALSE
  )
}

places = c("Nacogdoches", "Orlando", "White Sands", "Ocala National Forest")
captions = list(
  c("Nacogdoches", "East Texas"),
  c("Orlando", "Central Florida"),
  c("White Sands", "New Mexico"),
  c("Ocala Natl. Forest", "North Florida")
)
open_sheet("detection-comparison.png", 1220, 933)
label(25, 18, "Can a bright patch over land be called a cloud?", 32, TRUE)
label(
  26,
  62,
  "GOES-16  ·  1 September 2019, 18:01 UTC  ·  42 × 28 km per map  ·  north is up on the HRRR grid",
  18,
  color = muted
)
panel_x = 179 + (0:3) * 258
headers = c(
  "GOES visible",
  "NOAA cloud mask",
  "Original detector",
  "Clear-sky background"
)
for (j in 1:4) {
  label(panel_x[j], 105, headers[j], 19, TRUE)
}
label(panel_x[1], 130, "Red reflectance", 15, color = muted)
label(panel_x[2], 130, "Cloud in white, clear in navy", 15, color = muted)
label(panel_x[3], 130, "One background per scene", 15, color = muted)
label(panel_x[4], 130, "One background per pixel", 15, color = muted)
for (i in seq_along(places)) {
  place = places[i]
  m = maps[[place]]
  nr = nrow(m$red)
  nc = ncol(m$red)
  keep = m$valid == 1
  # Fix the red display stretch across sites and keep it separate from detection.
  level = pmax(0, pmin(1, (m$red - .02) / .77))^.72
  level[!is.finite(level)] = 0
  raw = matrix(gray(level), nr, nc)
  raw[!keep] = "#C7CBD0"
  mask = matrix(ifelse(m$reference == 1, "#F3F3ED", "#263C4C"), nr, nc)
  mask[!keep] = "#C7CBD0"
  overlay = function(det) {
    col = raw
    col[which(keep & det == 1 & m$reference == 1)] = "#007C7B"
    col[which(keep & det == 1 & m$reference == 0)] = "#DF702A"
    col
  }
  panels = list(raw, mask, overlay(m$plain), overlay(m$adjusted))
  y = 159 + (i - 1) * 177
  label(26, y + 4, captions[[i]][1], 17, TRUE)
  label(26, y + 29, captions[[i]][2], 15, color = muted)
  cover = results$detected_pct[results$site == place]
  label(26, y + 73, "Land flagged", 14, color = muted)
  label(26, y + 94, sprintf("%.0f%% → %.0f%%", cover[1], cover[2]), 19, TRUE)
  for (j in seq_along(panels)) {
    tile(panel_x[j], y, panels[[j]], 246, 164)
  }
}
label(26, 878, "Detector overlays", 16, TRUE)
label(179, 878, "●  Detected, NOAA cloudy", 16, TRUE, "#007C7B")
label(423, 878, "●  Detected, NOAA clear", 16, TRUE, "#BD5419")
label(
  665,
  878,
  "Grayscale = undetected     ·     Pale gray = excluded surface or missing data",
  15,
  color = muted
)
label(
  26,
  905,
  "The mask has nominal 2 km pixels at nadir. Its edges can cut through smaller clouds visible in the red band.",
  15,
  color = muted
)
invisible(dev.off())

# Only the added satellite layer is drawn, so the detector's contribution is visible.
# Both treatments use the same HRRR terrain, camera, illumination and Perlin fields.
library(rayshader)
sky = tempfile(fileext = ".png")
png::writePNG(array(.82, c(8, 16, 3)), sky)
renders = list()
for (place in names(render_sites)) {
  scene = render_sites[[place]]
  fine = disagg(rast(scene$terrain), fact = 20)
  ground_fine = values(
    resample(scene$terrain, fine, method = "bilinear"),
    mat = FALSE
  )
  hm = matrix(scene$ground, nrow = ncol(scene$grid), ncol = nrow(scene$grid))
  cell_m = res(scene$grid)[1]
  dz = 100
  edges = seq(
    floor(min(ground_fine) / dz) * dz,
    ceiling((max(ground_fine) + 3000) / dz) * dz,
    by = dz
  )
  altitude = head(edges, -1) + dz / 2
  surface_rgb = if (place != "White Sands") {
    c(.26, .33, .22)
  } else {
    c(.47, .39, .29)
  }
  texture = array(rep(surface_rgb, each = length(hm)), c(dim(hm), 3))
  plot_3d(texture, hm, zscale = cell_m, solid = FALSE, shadow = FALSE)
  origin = mean(rgl::par3d("bbox")[3:4])
  target = c(0, median(scene$ground) / cell_m - origin + 1.6, 0)
  size = c(ncol(scene$grid), length(altitude) * dz / cell_m, nrow(scene$grid))
  box = rayrender::cube(
    y = mean(altitude) / cell_m - origin,
    xwidth = size[1],
    ywidth = size[2] + 2,
    zwidth = size[3]
  )
  renders[[place]] = list()
  for (method in c("original", "corrected")) {
    cutoff = if (method == "original") {
      scene$scene_cutoff
    } else {
      scene$local_cutoff
    }
    puff = gallery_puff_layer(
      scene$red,
      cutoff,
      scene[[method]],
      scene$grid,
      fine,
      base = ground_fine + 800,
      billows = TRUE
    )
    density = array(0, c(ncol(fine), length(altitude), nrow(fine)))
    total = numeric(ncell(fine))
    for (k in seq_along(altitude)) {
      tau = puff$tau *
        (puff$fraction_below(edges[k + 1]) - puff$fraction_below(edges[k]))
      density[, k, ] = tau / (8 * dz / 1000)
      total = total + tau
    }
    stopifnot(
      all(is.finite(density)),
      min(density) >= 0,
      max(abs(total - puff$tau)) < 1e-6
    )
    cloud = rayrender::set_medium(
      box,
      rayrender::grid_medium(
        density,
        bounds = rbind(-size / 2, size / 2),
        sigma_s = .999 * 8 * cell_m / 1000,
        sigma_a = .001 * 8 * cell_m / 1000,
        g = .65,
        haze = FALSE
      )
    )
    img = tempfile(fileext = ".png")
    message("Rendering ", place, " / ", method)
    set.seed(20190901)
    render_highquality(
      filename = img,
      scene_elements = cloud,
      camera_location = target + c(0, 72, -35),
      camera_lookat = target,
      camera_up = c(0, 1, 0),
      fov = 0,
      ortho_dimensions = c(42000, 28000) / cell_m,
      width = 510,
      height = 340,
      samples = 24,
      integrator_type = "nee",
      light_direction = 285,
      light_altitude = 35,
      light_intensity = 400,
      environment_light = sky,
      intensity_env = .45,
      iso = 120
    )
    renders[[place]][[method]] = png::readPNG(img)
  }
  rgl::close3d()
}
open_sheet("land-renders.png", 1074, 1309)
label(24, 16, "What the detector adds to the 3D scene", 32, TRUE)
label(
  25,
  62,
  "Satellite puffs over HRRR terrain  ·  matched oblique views, 42 km across",
  18,
  color = muted
)
label(25, 110, "Original Daytona detector", 21, TRUE)
label(544, 110, "Using a local clear-sky background", 21, TRUE)
for (i in seq_along(renders)) {
  place = names(renders)[i]
  y = 147 + (i - 1) * 373
  label(25, y, place, 17, TRUE)
  tile(25, y + 26, renders[[place]]$original, 504, 336)
  tile(544, y + 26, renders[[place]]$corrected, 504, 336)
}
label(
  25,
  1273,
  "Nominal bases 800 m above terrain  ·  identical lighting and billow seeds  ·  ground colors are illustrative",
  16,
  color = muted
)
invisible(dev.off())
