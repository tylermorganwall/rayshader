# Low clouds over Monterey Bay in the NOAA HRRR analysis for 2024-06-01 18 UTC.
# Run from R with source("inst/examples/render_highquality_hrrr_clouds.R").
# Writes monterey-hrrr-clouds.png in the working directory.
library(rayshader)
library(terra)

# HRRR archives each analysis as a multiband GRIB2 file. Its .idx gives
# the starting byte of each field, so we can download individual messages.
archive = paste0(
  "https://noaa-hrrr-bdp-pds.s3.amazonaws.com/",
  "hrrr.20240601/conus/hrrr.t18z.wrfprsf00.grib2"
)
index = read.delim(paste0(archive, ".idx"), sep = ":", header = FALSE)
field_names = paste(index$V4, index$V5)
levels = paste(seq(1000, 800, by = -25), "mb")
# This archive uses CLMR for cloud liquid water. Newer inventories use CLWMR.
liquid_name = if ("CLMR 1000 mb" %in% field_names) "CLMR" else "CLWMR"
requested = c(
  "HGT surface",
  "LAND surface",
  paste("HGT", levels),
  paste(liquid_name, levels),
  paste("CIMIXR", levels)
)
records = match(requested, field_names)
stopifnot(!anyNA(records))
paths = character(length(records))
for (i in seq_along(records)) {
  record = records[i]
  first = index$V2[record]
  last = index$V2[record + 1] - 1
  handle = curl::new_handle(range = sprintf("%.0f-%.0f", first, last))
  response = curl::curl_fetch_memory(archive, handle)
  stopifnot(
    response$status_code == 206,
    length(response$content) == last - first + 1
  )
  paths[i] = tempfile(fileext = ".grib2")
  writeBin(response$content, paths[i])
}

# Crop all fields on the native 3 km Lambert grid. Using the model's terrain
# here gives cloud and terrain cells identical centers and elevation reference.
weather = rast(paths)
names(weather) = requested
bay = as.polygons(ext(-122.9, -121.0, 36.1, 37.5), crs = "EPSG:4326")
weather = crop(weather, project(bay, crs(weather)))
terrain = weather[["HGT surface"]]
heightmap = raster_to_matrix(terrain)
water = raster_to_matrix(weather[["LAND surface"]]) == 0

# Each pressure surface has a different height in each column. Interpolate
# cloud condensate onto 100 m altitude cells. Geopotential metres approximate
# metres above sea level at these heights. Unsupported altitudes stay clear
# in the image, including beneath the terrain and outside the sampled levels.
height_m = values(weather[[paste("HGT", levels)]])
liquid = values(weather[[paste(liquid_name, levels)]])
ice = values(weather[[paste("CIMIXR", levels)]])
ground_m = as.vector(values(terrain))
condensate = 1000 * (liquid + ice) # kg/kg to g/kg
condensate[height_m < ground_m] = NA_real_
dz = 100
altitude_m = seq(dz / 2, 2000 - dz / 2, by = dz)
profiles = matrix(0, nrow = ncell(terrain), ncol = length(altitude_m))
for (i in seq_len(nrow(profiles))) {
  if (
    !is.finite(ground_m[i]) ||
      any(!is.finite(height_m[i, ])) ||
      sum(is.finite(condensate[i, ])) < 2L
  ) {
    next
  }
  profile = approx(
    height_m[i, ],
    condensate[i, ],
    xout = altitude_m,
    na.rm = FALSE
  )$y
  usable = is.finite(profile) & altitude_m >= ground_m[i]
  profiles[i, usable] = pmax(profile[usable], 0)
}

# terra enumerates cells across each raster row, starting at the top left.
# Before render_highquality() rotates the scene, rayrender needs axes in
# order of increasing grid easting, altitude, and decreasing grid northing.
density = aperm(
  array(profiles, c(ncol(terrain), nrow(terrain), length(altitude_m))),
  c(1, 3, 2)
)
stopifnot(any(density > 0))

# Use the same vertical exaggeration for terrain and cloud altitudes.
zscale = res(terrain)[1] / 4
sphere_shade(heightmap, texture = "imhof4", zscale = zscale) |>
  add_water(water, color = "#235474") |>
  plot_3d(
    heightmap,
    zscale = zscale,
    solid = FALSE,
    shadow = FALSE,
    theta = -30,
    phi = 36
  )

# Cloud density is cell centered. Full cell widths place its outermost
# samples exactly over the outermost terrain vertices. For this unpanned
# scene, render_highquality() centers the terrain on its rgl bounding box.
size = c(ncol(terrain), length(altitude_m) * dz / zscale, nrow(terrain))
scene_center_y = mean(rgl::par3d("bbox")[3:4])
box = rayrender::cube(
  y = mean(altitude_m) / zscale - scene_center_y,
  xwidth = size[1],
  ywidth = size[2],
  zwidth = size[3]
)
# At the chosen visual calibration, a vertical kilometre of 1 g/kg cloud has
# optical depth 60. This uses mixing ratio as a proxy for visible-light extinction.
extinction = 60 * zscale / 1000
cloud = rayrender::set_medium(
  box,
  rayrender::grid_medium(
    density,
    bounds = rbind(-size / 2, size / 2),
    sigma_s = 0.999 * extinction,
    sigma_a = 0.001 * extinction,
    g = 0.65,
    haze = FALSE
  )
)
render_highquality(
  filename = "monterey-hrrr-clouds.png",
  scene_elements = cloud,
  width = 640,
  height = 480,
  ortho_dimensions = c(102, 76.5),
  samples = 32,
  light = FALSE,
  ambient_light = TRUE,
  backgroundhigh = "#DFEAF1",
  backgroundlow = "#EEF2F3",
  integrator_type = "nee"
)
