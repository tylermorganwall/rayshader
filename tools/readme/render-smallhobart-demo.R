# Run from the repository root. Optionally pass a local copy of dem_01.tif.
# The Prague sky uses the skymodelr dataset from the README's winter sky example.
options(rgl.useNULL = TRUE, cores = getOption("cores", 8L))
library(rayshader)

args = commandArgs(trailingOnly = TRUE)
if (length(args)) {
  dem = args[[1]]
} else {
  archive = tempfile(fileext = ".zip")
  download.file("https://tylermw.com/data/dem_01.tif.zip", archive, mode = "wb")
  dem = unzip(archive, "dem_01.tif", exdir = tempdir())
}
elmat = raster_to_matrix(terra::rast(dem), verbose = FALSE)

# Keep the land color independent of light direction. The estuary is at sea level.
sand = grDevices::colorRampPalette(c("#bbaa8f", "#ccbaa0", "#dfd1b8"))(256)
height_shade(elmat, texture = sand) |>
  add_water(elmat == 0, color = "desert") |>
  plot_3d(
    elmat,
    zscale = 10,
    theta = 135,
    phi = 45,
    fov = 0,
    zoom = 0.75,
    solid_line_color = NA,
    shadow = FALSE,
    window_size = c(500, 400)
  )

frame_dir = file.path("tools", "readme", "smallhobart-demo")
dir.create(frame_dir, showWarnings = FALSE, recursive = TRUE)
rotations = seq(0, 315, by = 45)
frames = file.path(frame_dir, sprintf("sky-%03d.png", rotations))
winter_noon = as.POSIXct("2025-06-21 12:00:00", tz = "Australia/Hobart")
for (i in seq_along(rotations)) {
  message(sprintf("Rendering frame %d of %d", i, length(frames)))
  set.seed(112)
  render_highquality(
    filename = frames[i],
    width = 500,
    height = 400,
    ortho_dimensions = c(840, 672),
    lat = -42.745792,
    long = 147.171103,
    datetime = winter_noon,
    sky_args = list(hosek = FALSE, rotation = rotations[i]),
    transparent_background = TRUE,
    bloom = FALSE,
    iso = 3.6,
    samples = 192,
    min_variance = 0,
    max_depth = 6,
    cache_scene = TRUE,
    preview = FALSE
  )
}
rgl::close3d()

gifski::gifski(
  frames,
  gif_file = file.path(frame_dir, "smallhobart-demo.gif"),
  width = 500,
  height = 400,
  delay = 0.56,
  loop = TRUE
)
