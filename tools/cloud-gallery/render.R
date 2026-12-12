# Append --sunset to use the local evening sky, or scene IDs to render a subset.
options(rgl.useNULL = TRUE)
library(rayshader)
library(terra)
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
gallery_dir = dirname(normalizePath(script))
source(file.path(gallery_dir, "inputs.R"), local = TRUE)
source(file.path(gallery_dir, "overview.R"), local = TRUE)
arguments = commandArgs(trailingOnly = TRUE)
sunset = "--sunset" %in% arguments
output_dir = file.path(gallery_dir, if (sunset) "sunset" else "renders")
cache_dir = Sys.getenv(
  "RAYSHADER_CLOUD_CACHE",
  unset = file.path(
    tools::R_user_dir("rayshader", "cache"),
    "cloud-gallery",
    "20240601-18"
  )
)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Width and depth are projected map distances. Top and dz are metres above
# sea level and vertical cell spacing, respectively. The paired scenes keep
# the same terrain, camera, vertical exaggeration, and lighting.
cases = read.csv(file.path(gallery_dir, "scenes.csv"))
selected = setdiff(arguments, "--sunset")
if (!length(selected)) {
  selected = cases$id
}
if (!all(selected %in% cases$id)) {
  stop("Choose a scene from: ", paste(cases$id, collapse = ", "))
}
chosen = cases[cases$id %in% selected, ]
lower_levels = seq(1000, 800, -25)
all_levels = c(lower_levels, seq(750, 200, -50))
if (any(chosen$input != "procedural")) {
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
  needed_levels = unique(c(
    if ("full" %in% chosen$pressure_set) all_levels,
    if ("low" %in% chosen$pressure_set) lower_levels,
    if ("700" %in% chosen$pressure_set) 700
  ))
  weather = read_gallery_hrrr(
    cache_dir,
    needed_levels,
    low_cover = "cover" %in% chosen$input
  )
}

# A neutral environment illuminates the shaded side of cloud volumes.
# A directional light gives their shape the same definition in every frame.
if (!sunset) {
  sky = tempfile(fileext = ".png")
  png::writePNG(array(0.78, dim = c(8, 16, 3)), sky)
}
gulf_sections = list()
for (i in seq_len(nrow(chosen))) {
  scene = chosen[i, ]
  point = vect(scene, geom = c("lon", "lat"), crs = "EPSG:4326")
  projection = if (scene$input == "procedural") "EPSG:32610" else crs(weather)
  center = crds(project(point, projection))
  extent = ext(
    center[1] + c(-0.5, 0.5) * scene$width_km * 1000,
    center[2] + c(-0.5, 0.5) * scene$depth_km * 1000
  )

  if (scene$input == "procedural") {
    # Use the package's Monterey Bay DEM for the smallest footprint. The
    # 150 m terrain grid and the procedural cloud have independent resolutions.
    template = rast(extent, res = 150, crs = projection)
    terrain = project(montereybay_spatial, template)
    heightmap = raster_to_matrix(terrain)
    water = heightmap < 0
    heightmap[water] = 0
  } else {
    levels = if (scene$pressure_set == "low") lower_levels else all_levels
    fields = switch(
      scene$input,
      profile = c(
        paste0("height_", levels),
        paste0("liquid_", levels),
        paste0("ice_", levels)
      ),
      slice = c("height_700", "liquid_700", "ice_700"),
      cover = "low_cover",
      satellite = character()
    )
    local_weather = crop(weather[[c("terrain", "land", fields)]], extent)
    if (scene$aggregate_factor > 1) {
      local_weather = aggregate(
        local_weather,
        fact = scene$aggregate_factor,
        fun = "mean"
      )
    }
    terrain = local_weather[["terrain"]]
    heightmap = raster_to_matrix(terrain)
    water = raster_to_matrix(local_weather[["land"]]) < 0.5
    ground = as.vector(values(terrain))
    altitude = seq(scene$dz / 2, scene$top_m - scene$dz / 2, by = scene$dz)
    profiles = switch(
      scene$input,
      profile = interpolate_cloud_profiles(local_weather, levels, altitude),
      slice = {
        # The model locates the 700 hPa surface. Its assumed 1 km thickness
        # makes this single field visible from the side.
        h = as.vector(values(local_weather[["height_700"]]))
        q = 1000 *
          as.vector(
            values(local_weather[["liquid_700"]]) +
              values(local_weather[["ice_700"]])
          )
        fill_cloud_layer(h - 500, h + 500, q, ground, altitude)
      },
      cover = {
        # Cloud cover is a percentage of area. For this illustration it
        # scales extinction in a fixed sea-level-referenced deck.
        fraction = as.vector(values(local_weather[["low_cover"]])) / 100
        fill_cloud_layer(300, 800, 0.12 * fraction, ground, altitude)
      },
      satellite = {
        scan = terra::sds(download_gallery_goes(cache_dir))
        ht = scan["HT"]
        # The file's scan spacing in radians times satellite height is ~10 km
        # at nadir. GDAL exposes the fixed grid in metres. Check before warping.
        stopifnot(all(abs(res(ht) - 0.00028 * 35786023) < 1))
        top = ifel(scan["DQF"] == 0, ht, NA)
        top = as.vector(values(project(top, terrain, method = "near")))
        # Missing or lower-quality retrievals are transparent. GOES measures
        # the top. We supply the thickness and density beneath it.
        fill_cloud_layer(
          top - 1500,
          top,
          rep(0.04, length(top)),
          ground,
          altitude
        )
      }
    )
    # terra cells are row-major from the northwest corner. The scene's local
    # x/y/z axes before rotation are grid east, up, and grid south.
    density = aperm(
      array(profiles, c(ncol(terrain), nrow(terrain), length(altitude))),
      c(1, 3, 2)
    )
    stopifnot(all(is.finite(density)), all(density >= 0), any(density > 0))
    if (!sunset && startsWith(scene$id, "gulf-")) {
      # Every Gulf scene samples the same west-to-east row of HRRR cells.
      middle = ceiling(nrow(terrain) / 2)
      gulf_sections[[scene$id]] = density[,, middle]
      gulf_ground = heightmap[, middle]
      gulf_altitude = altitude
      gulf_width_km = ncol(terrain) * res(terrain)[1] / 1000
    }
  }

  cell_m = res(terrain)[1]
  zscale = cell_m / scene$exaggeration
  terrain_color = if (scene$input == "procedural") {
    height_shade(
      heightmap,
      texture = grDevices::colorRampPalette(
        c("#21443E", "#45634F", "#82775F")
      )(128)
    ) |>
      add_shadow(lamb_shade(heightmap, zscale = zscale), max_darken = 0.35)
  } else {
    sphere_shade(heightmap, texture = "imhof4", zscale = zscale)
  }
  terrain_color |>
    add_water(water, color = "#20516C") |>
    plot_3d(
      heightmap,
      zscale = zscale,
      solid = FALSE,
      shadow = FALSE,
      theta = -28,
      phi = 34
    )
  origin_y = mean(rgl::par3d("bbox")[3:4])
  if (scene$input == "procedural") {
    cloud = rayrender::cloud(
      y = 1250 / zscale - origin_y,
      width = 3300 / cell_m,
      height = 1200 / zscale,
      depth = 2400 / cell_m,
      resolution = 72,
      seed = 11,
      coverage = 0.55,
      optical_depth = 7
    )
  } else {
    size = c(ncol(terrain), length(altitude) * scene$dz / zscale, nrow(terrain))
    box = rayrender::cube(
      y = mean(altitude) / zscale - origin_y,
      xwidth = size[1],
      ywidth = size[2],
      zwidth = size[3]
    )
    # As in the Monterey example, the vertical optical depth is 60 through
    # 1 km at 1 g/kg. This is a visual proxy for optical extinction.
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
  }
  camera_width = ncol(terrain) * 1.48
  message(
    scene$id,
    ": ",
    ncol(terrain),
    " × ",
    nrow(terrain),
    " terrain cells at ",
    cell_m,
    " m"
  )
  render_args = list(
    filename = file.path(output_dir, paste0(scene$id, ".png")),
    scene_elements = cloud,
    ortho_dimensions = camera_width * c(1, 2 / 3),
    width = 720,
    height = 480,
    samples = 32,
    integrator_type = "nee"
  )
  if (sunset) {
    # All four local evenings fall in this five-hour UTC window on 2 June.
    start = as.numeric(as.POSIXct("2024-06-02 00:00:00", tz = "UTC"))
    solar_elevation = function(seconds) {
      time = as.POSIXct(seconds, origin = "1970-01-01", tz = "UTC")
      skymodelr::get_prague_sky_metadata(
        time,
        scene$lat,
        scene$lon
      )$elevation_deg
    }
    dusk = uniroot(
      function(t) solar_elevation(t) - 0.5,
      c(start, start + 5 * 3600),
      tol = 0.1
    )$root
    # Rotate true north into the local projection. Scale the sky vertically
    # so an exaggerated cloud top is illuminated at its physical altitude.
    north = vect(
      matrix(c(scene$lon, scene$lat + 0.01), nrow = 1),
      crs = "EPSG:4326"
    )
    north_offset = crds(project(north, projection)) - center
    lighting = list(
      lat = scene$lat,
      long = scene$lon,
      datetime = as.POSIXct(dusk, origin = "1970-01-01", tz = "UTC"),
      light = FALSE,
      sky_query_altitude = TRUE,
      sky_haze = FALSE,
      sky_args = list(
        meters_per_unit = zscale,
        rotation = atan2(north_offset[1], north_offset[2]) * 180 / pi,
        visibility = 65,
        albedo = 0.25,
        moon = FALSE,
        sampling_resolution = 32,
        sun_resolution = 128
      ),
      iso = 26,
      tonemap = "uncharted",
      bloom = FALSE
    )
  } else {
    lighting = list(
      light_direction = 320,
      light_altitude = 40,
      light_intensity = 220,
      environment_light = sky,
      intensity_env = 0.8
    )
  }
  set.seed(20240601)
  do.call(render_highquality, c(render_args, lighting))
  if (sunset && scene$id == "great-lakes") {
    # Two northwest-facing views through the same 4x-exaggerated model.
    render_args$ortho_dimensions = NULL
    render_args$fov = 49
    render_args$width = 960
    render_args$height = 540
    render_args$samples = 80
    render_args$filename = file.path(output_dir, "great-lakes-horizon.png")
    render_args$camera_location = c(-14, 2.1 - origin_y, -9)
    render_args$camera_lookat = render_args$camera_location + c(26, 4.5, 10)
    set.seed(20240601)
    do.call(render_highquality, c(render_args, lighting))
    render_args$filename = file.path(output_dir, "great-lakes-cloud-tops.png")
    render_args$camera_location = c(4, 6.5 - origin_y, -28)
    render_args$camera_lookat = render_args$camera_location + c(26, -3.5, 10)
    set.seed(20240601)
    do.call(render_highquality, c(render_args, lighting))
  }
  rgl::close3d()
}

paths = file.path(output_dir, paste0(cases$id, ".png"))
if (all(file.exists(paths))) {
  chart_dir = if (sunset) output_dir else gallery_dir
  draw_cloud_gallery(cases, paths, file.path(chart_dir, "gallery.png"), sunset)
}
if (length(gulf_sections) == 3L) {
  draw_gulf_sections(
    gulf_sections,
    gulf_altitude,
    gulf_ground,
    gulf_width_km,
    file.path(gallery_dir, "gulf-cross-section.png")
  )
}
