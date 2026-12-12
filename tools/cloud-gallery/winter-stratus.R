# Matched views near Bismarck. Only the footprint changes between the scenes.
options(rgl.useNULL = TRUE)
library(rayshader)
center = crds(project(
  vect(
    subset(obs, station == "BIS"),
    geom = c("lon", "lat"),
    crs = "EPSG:4326"
  ),
  crs(grid)
))
window = ext(center[1] + c(-36000, 36000), center[2] + c(-27000, 27000))
terrain = crop(setValues(rast(grid), ground), window)
hm = matrix(
  values(terrain, mat = FALSE),
  nrow = ncol(terrain),
  ncol = nrow(terrain)
)
snow_depth = matrix(
  values(crop(setValues(rast(grid), snow), terrain), mat = FALSE),
  nrow = nrow(hm)
)
snow_amount = pmin(1, snow_depth / .08)
floor_color = c(.34, .30, .27)
snow_color = c(.82, .87, .90)
texture = array(0, c(dim(hm), 3))
for (ch in 1:3) {
  texture[,, ch] = floor_color[ch] +
    snow_amount * (snow_color[ch] - floor_color[ch])
}
cell_m = res(terrain)[1]
plot_3d(texture, hm, zscale = cell_m, solid = FALSE, shadow = FALSE)
origin = mean(rgl::par3d("bbox")[3:4])
target = c(0, median(hm) / cell_m - origin + .4, 0)
fine = disagg(rast(terrain), fact = 2)
surface = values(resample(terrain, fine, method = "bilinear"), mat = FALSE)
# A nominal shallow stratus layer consistent with the local ceiling and sounding.
# The operational height retrieval is much higher here. Feather the horizontal
# footprint over ~0.5 km and give a full detected column optical depth 6.
dz = 100
zedge = seq(
  floor(min(surface) / dz) * dz,
  ceiling((max(surface) + 650) / dz) * dz,
  by = dz
)
z = head(zedge, -1) + dz / 2
size = c(ncol(terrain), length(z) * dz / cell_m, nrow(terrain))
box = rayrender::cube(
  y = mean(z) / cell_m - origin,
  xwidth = size[1],
  ywidth = size[2] + 2,
  zwidth = size[3]
)
sky = tempfile(fileext = ".png")
png::writePNG(array(.85, c(8, 16, 3)), sky)
pictures = list()
for (method in c("Original warm-puff rule", "NOAA liquid-cloud footprint")) {
  flagged = if (method == "Original warm-puff rule") original else liquid
  mask = crop(setValues(rast(grid), as.numeric(flagged %in% TRUE)), terrain)
  weight = values(
    resample(
      focal(mask, w = matrix(1 / 9, 3, 3), fun = "sum", fillvalue = 0),
      fine,
      method = "bilinear"
    ),
    mat = FALSE
  )
  volume = NULL
  if (any(weight > 0)) {
    field = array(0, c(ncol(fine), length(z), nrow(fine)))
    integral = numeric(length(weight))
    for (k in seq_along(z)) {
      occupied = pmax(
        0,
        pmin(zedge[k + 1], surface + 650) - pmax(zedge[k], surface + 250)
      )
      tau = 6 * weight * occupied / 400
      field[, k, ] = tau / (dz / 1000)
      integral = integral + tau
    }
    stopifnot(
      all(is.finite(field)),
      min(field) >= 0,
      max(abs(integral - 6 * weight)) < 1e-6
    )
    volume = rayrender::set_medium(
      box,
      rayrender::grid_medium(
        field,
        bounds = rbind(-size / 2, size / 2),
        sigma_s = .999 * cell_m / 1000,
        sigma_a = .001 * cell_m / 1000,
        g = .65,
        haze = FALSE
      )
    )
  }
  image_path = tempfile(fileext = ".png")
  set.seed(20230106)
  render_highquality(
    filename = image_path,
    scene_elements = volume,
    camera_location = target + c(0, 55, -65),
    camera_lookat = target,
    camera_up = c(0, 1, 0),
    fov = 0,
    ortho_dimensions = c(42000, 24000) / cell_m,
    width = 560,
    height = 320,
    samples = 24,
    integrator_type = "nee",
    light_direction = 205,
    light_altitude = 17,
    light_intensity = 270,
    environment_light = sky,
    intensity_env = .45,
    iso = 100
  )
  pictures[[method]] = png::readPNG(image_path)
}
rgl::close3d()
ragg::agg_png(
  file.path(out, "winter-stratus.png"),
  width = 1180,
  height = 510,
  res = 72,
  background = "white"
)
grid::grid.newpage()
grid::pushViewport(grid::viewport(xscale = c(0, 1180), yscale = c(510, 0)))
label(25, 18, "Low stratus over the snow near Bismarck", 32, TRUE)
label(
  25,
  63,
  "6 January 2023   ·   matched 42 km oblique views   ·   HRRR terrain and snow depth",
  18,
  color = muted
)
for (j in 1:2) {
  x = 25 + (j - 1) * 575
  label(x, 112, names(pictures)[j], 19, TRUE)
  grid.raster(
    pictures[[j]],
    unit(x, "native"),
    unit(145, "native"),
    width = unit(555 / 72, "inches"),
    height = unit(317 / 72, "inches"),
    just = c("left", "top")
  )
}
label(
  25,
  480,
  "The rendered layer spans 250–650 m above terrain. Thickness and optical depth are illustrative.",
  16,
  color = muted
)
invisible(dev.off())
