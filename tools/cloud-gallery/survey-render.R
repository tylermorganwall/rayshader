# Render both views through the package API. Run from the rayshader root.
options(rgl.useNULL = TRUE, cores = 8, timeout = 360, warn = 1)
library(terra)
projNetwork(FALSE)
pkgload::load_all(".", quiet = TRUE)
gallery = "tools/cloud-gallery"
source(file.path(gallery, "validation-reference.R"))
source(file.path(gallery, "feedback-satellite-view.R"))
out = file.path(gallery, "sky-survey")
cache = Sys.getenv(
  "CLOUD_VALIDATION_CACHE",
  file.path(tools::R_user_dir("rayshader", "cache"), "dated-cloud-validation")
)
archive = file.path(cache, "archive")
options(rayshader.goes_cache = archive)
args = commandArgs(TRUE)
context = "--context" %in% args
sites = read.csv(file.path(out, "sites.csv"))
stopifnot(all(args %in% c(sites$id, "--redo", "--context")))
requested = intersect(sites$id, args)
if (length(requested)) {
  sites = sites[sites$id %in% requested, ]
}
if (context) {
  # Double the map about the same observer without changing the visible
  # ground footprint of the satellite camera or the weather call.
  stopifnot(nrow(sites) == 1)
  sites$width_km = 2 * sites$width_km
}
for (folder in c("images", "reports")) {
  dir.create(file.path(out, folder), showWarnings = FALSE)
}

#' @param site One generated observer, time, map width and camera.
#' @param prefix Image stem within the survey output.
#' @return Site record and the public cloud call's source report.
#' @keywords internal
#' @noRd
survey_render = function(site, prefix) {
  started = proc.time()[["elapsed"]]
  key = if (context) paste0(site$id, "-context") else site$id
  terrain = rast(file.path(cache, paste0(key, "-terrain.tif")))
  dem = terrain[[1]]
  land = values(terrain[[2]], mat = FALSE) > .5
  h = values(dem, mat = FALSE)
  # Verify that a cached map really belongs to this observer.
  ll = project(matrix(c(0, 0), 1), crs(dem), "EPSG:4326")
  stopifnot(
    max(abs(as.numeric(ll) - c(site$lon, site$lat))) < 1e-5,
    abs(xmax(dem) * 2 - site$width_km * 1000) < 1,
    all(is.finite(h))
  )
  colors = colorRampPalette(c(
    "#354c38",
    "#626d48",
    "#907f64",
    "#b7b5aa",
    "#deddd7"
  ))(256)
  rgb = col2rgb(ifelse(
    land,
    colors[1 + round(255 * pmin(1, h / 3500)^.65)],
    "#132f42"
  )) /
    255
  texture = array(0, c(nrow(dem), ncol(dem), 3))
  for (k in 1:3) {
    texture[,, k] = matrix(rgb[k, ], nrow(dem), byrow = TRUE)
  }
  plot_3d(
    texture,
    heightmap = dem,
    vertical_exaggeration = 1,
    solid = FALSE,
    shadow = FALSE
  )
  on.exit(rgl::close3d())
  # No masks, reflectance, HRRR, quality or texture overrides.
  before = proc.time()[["elapsed"]]
  obs = render_clouds(datetime = site$datetime)
  fetched = proc.time()[["elapsed"]]
  model_status = obs$sources$status[obs$sources$source == "HRRR"]
  stopifnot(
    !is.null(obs$file),
    file.exists(obs$file),
    length(obs$hrrr_files) > 0,
    model_status %in% c("clear", "used")
  )
  volume = get_scene_context_value("goes_cloud_volumes", list())
  stopifnot(length(volume) <= 1)
  if (length(volume)) {
    stopifnot(
      all(is.finite(volume[[1]]$density)),
      min(volume[[1]]$density) >= 0,
      max(volume[[1]]$density) > 0
    )
  }
  acq = obs$acquisition
  zscale = get_scene_effective_zscale()
  baseline = mean(rgl::par3d("bbox")[3:4])
  centre = (length(h) + 1) / 2
  # Ground view and satellite view share an acquisition, scene and sky.
  # Camera X points west, Z north and Y up in the renderer's coordinates.
  eye = c(0, (h[centre] + 2) / zscale - baseline, 0)
  bearing = site$bearing / 180
  pitch = site$pitch / 180
  forward = c(
    -sinpi(bearing) * cospi(pitch),
    sinpi(pitch),
    cospi(bearing) * cospi(pitch)
  )
  common = list(
    plot = FALSE,
    samples = 4L,
    min_variance = 0,
    lat = site$lat,
    long = site$lon,
    datetime = obs$midpoint,
    light = FALSE,
    sky_query_altitude = TRUE,
    sky_args = list(
      number_cores = 8,
      visibility = 65,
      albedo = .25,
      moon = FALSE,
      sampling_resolution = 32,
      sun_resolution = 128
    ),
    iso = 1.82,
    tonemap = "raw",
    bloom = FALSE,
    integrator_type = "nee",
    progress = FALSE
  )
  seed = 20261219L + as.integer(sub("G", "", site$id))
  set.seed(seed)
  message("Tracing ", site$id, " ground")
  ground = do.call(
    render_highquality,
    c(
      common,
      list(
        width = 352L,
        height = 198L,
        # Keep the physical sky, but omit the additional haze pass. It can
        # draw a sharp angular boundary against a finite cloud volume.
        sky_haze = FALSE,
        camera_location = eye,
        camera_lookat = eye + forward,
        camera_up = c(0, 1, 0),
        fov = site$fov,
        aperture = 0
      )
    )
  )
  stopifnot(all(is.finite(ground)), max(ground[,, 1:3]) > 0)
  # Meter the upper sky, then protect bright clouds and the horizon from
  # clipping. Let the solar disc exceed the highlight target.
  sky = ground[1:142, , 1:3]
  luma = .2126 * sky[,, 1] + .7152 * sky[,, 2] + .0722 * sky[,, 3]
  bright = quantile(
    .2126 * ground[,, 1] + .7152 * ground[,, 2] + .0722 * ground[,, 3],
    .9,
    names = FALSE
  )
  gain = min(
    30,
    max(.45, min(.18 / max(.001, median(luma)), .75 / max(.001, bright)))
  )
  rayimage::ray_write_image(
    rayimage::render_tonemap(ground * gain, method = "hbd"),
    paste0(prefix, "-sky.png")
  )
  ground_done = proc.time()[["elapsed"]]
  # Project a north-up central crop into the satellite camera plane. Keep
  # a margin around the crop for cloud parallax at low viewing angles.
  half = site$width_km * 1000 * .39 / (if (context) 2 else 1)
  frame = rast(
    ext(c(-1, 1) * half, c(-.75, .75) * half),
    ncols = 240,
    nrows = 180,
    crs = crs(dem)
  )
  target = c(0, -baseline, 0)
  scene = get_scene_metadata()
  coords = xyFromCell(frame, seq_len(ncell(frame)))
  units = scene$map_units_per_scene_unit
  east = coords[, 1] / units[["x"]]
  north = coords[, 2] / units[["y"]]
  toward = acq$toward
  right = c(-toward[2], toward[1], 0)
  right = right / sqrt(sum(right^2))
  up = c(0, 0, 1) - toward * toward[3]
  up = up / sqrt(sum(up^2))
  uv = cbind(
    -east * right[1] + north * right[3],
    -east * up[1] + north * up[3]
  )
  spacing = res(frame)[1] / units[["x"]]
  dims = 2 * ceiling(apply(abs(uv), 2, max) / spacing + 2)
  camera = if (length(volume)) {
    list(cloud_view = "satellite")
  } else {
    list(
      camera_location = target + 1500 * toward,
      fov = 0,
      camera_up = c(0, 0, 1)
    )
  }
  camera$camera_lookat = target
  camera$ortho_dimensions = dims * spacing
  message("Tracing ", site$id, " satellite")
  set.seed(seed)
  plane = do.call(
    render_highquality,
    c(common, camera, list(width = dims[1], height = dims[2], sky_haze = FALSE))
  )
  stopifnot(all(is.finite(plane)), max(plane[,, 1:3]) > 0)
  plane_file = tempfile(fileext = ".png")
  on.exit(unlink(plane_file), add = TRUE)
  overhead_gain = min(6, 1 / max(.16, sinpi(acq$sun_elevation / 180)))
  rayimage::ray_write_image(
    rayimage::render_tonemap(plane * overhead_gain, method = "hbd"),
    plane_file
  )
  map_satellite_render(
    plane_file,
    list(uv = uv, dims = dims, spacing = spacing, shape = c(180, 240)),
    paste0(prefix, "-orbit.png")
  )
  overhead_done = proc.time()[["elapsed"]]
  refs = survey_inputs(obs, frame, dem, prefix)
  list(
    site = site[1, ] |> as.list(),
    scan = format(obs$midpoint, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    cycle = format(obs$hrrr_cycle, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    satellite = obs$satellite,
    product = obs$product,
    scan_url = obs$url,
    sun = acq$sun_elevation,
    sun_azimuth = acq$sun_azimuth,
    ground_m = h[centre],
    land = mean(land),
    surface = if (!land[centre]) {
      "Water"
    } else if (mean(land) < .95) {
      "Shore"
    } else {
      "Inland"
    },
    display_km = 2 * half / 1000,
    sky_gain = gain,
    sky_haze = FALSE,
    orbit_gain = overhead_gain,
    cloud_fraction = obs$cloud_fraction,
    valid_fraction = obs$valid_fraction,
    model = model_status,
    volume = length(volume) > 0,
    red_guidance = obs$reflectance_guided_fraction,
    overcast = obs$overcast_contrast,
    depth = obs$measured_opacity_fraction,
    estimated = obs$estimated_opacity_fraction,
    sources = obs$sources,
    inputs = refs,
    samples = common$samples,
    seconds = list(
      lookup = fetched - before,
      sky = ground_done - fetched,
      orbit = overhead_done - ground_done,
      total = proc.time()[["elapsed"]] - started
    )
  )
}

#' @param obs Public dated cloud report for this scene.
#' @param frame North-up map of the satellite camera crop.
#' @param dem Projected elevation raster.
#' @param prefix Image path stem.
#' @return Matched files and display diagnostics for the source panels.
#' @keywords internal
#' @noRd
survey_inputs = function(obs, frame, dem, prefix) {
  # Keep the same instant for the red reference even on a clear scene,
  # where no C02 fetch is necessary for reconstruction.
  red = obs$reflectance_file
  if (is.null(red)) {
    scan = data.frame(start = obs$start, url = obs$url)
    red = goes_same_scan_file(
      scan,
      as.integer(sub("GOES-", "", obs$satellite)),
      archive,
      sub("ACM", "CMIP", obs$product),
      "C02"
    )
  }
  stopifnot(
    length(red) == 1,
    identical(
      regmatches(red, regexpr("_s[0-9]{14}_", red)),
      regmatches(obs$file, regexpr("_s[0-9]{14}_", obs$file))
    )
  )
  write_abi_reference(obs$file, "BCM", frame, paste0(prefix, "-mask.png"))
  xy = xyFromCell(frame, seq_len(ncell(frame)))
  red_values = goes_abi_read({
    band = sds(red)["CMI"]
    goes_sample_band(red, project(xy, crs(frame), crs(band)), "CMI")
  })
  stopifnot(any(is.finite(red_values)))
  write_cloud_reference(
    sqrt(pmax(0, red_values)),
    frame,
    c("#0f1921", "#ffffff"),
    paste0(prefix, "-red.png")
  )
  # Native HRRR grid, shown as peak above-ground liquid plus ice over
  # pressure levels. Only read cells that occur in the displayed crop.
  model = rast(obs$hrrr_files)
  levels = nlyr(model) / 3
  cell = cellFromXY(model, project(xy, crs(frame), crs(model)))
  ids = unique(cell[is.finite(cell)])
  stopifnot(length(ids) > 0)
  native = xyFromCell(model, ids)
  ground = extract(dem, project(native, crs(model), crs(dem)))[[1]]
  m = as.matrix(extract(model, native))
  q = m[, levels + seq_len(levels), drop = FALSE] +
    m[, 2 * levels + seq_len(levels), drop = FALSE]
  q[
    m[, seq_len(levels), drop = FALSE] < ground | !is.finite(ground)
  ] = NA_real_
  peak = apply(q, 1, function(v) {
    if (any(is.finite(v))) max(v, na.rm = TRUE) else NA_real_
  })
  write_cloud_reference(
    sqrt(1000 * pmax(0, peak[match(cell, ids)])),
    frame,
    c("#132634", "#4c7c8b", "#f4f5eb"),
    paste0(prefix, "-hrrr.png")
  )
  list(
    mask = basename(obs$file),
    red = basename(red),
    red_reference_only = obs$reflectance_guided_fraction == 0,
    depth = if (length(obs$optical_depth_file)) {
      basename(obs$optical_depth_file)
    },
    height = if (length(obs$height_file)) basename(obs$height_file),
    hrrr_records = nlyr(model)
  )
}

failed = character()
for (i in seq_len(nrow(sites))) {
  s = sites[i, ]
  key = if (context) paste0(s$id, "-context") else s$id
  prefix = file.path(out, "images", key)
  report = file.path(out, "reports", paste0(key, ".json"))
  images = paste0(
    prefix,
    "-",
    c("sky", "orbit", "red", "mask", "hrrr"),
    ".png"
  )
  if (
    file.exists(report) &&
      all(file.exists(images)) &&
      !"--redo" %in% args &&
      identical(jsonlite::read_json(report)$sky_haze, FALSE)
  ) {
    next
  }
  message(format(Sys.time()), " starting ", s$id, " ", s$region)
  tryCatch(
    {
      record = survey_render(s, prefix)
      stopifnot(all(file.size(images) > 0))
      jsonlite::write_json(
        record,
        report,
        auto_unbox = TRUE,
        pretty = TRUE,
        digits = 7,
        POSIXt = "ISO8601",
        null = "null",
        na = "null"
      )
      message(
        format(Sys.time()),
        " completed ",
        s$id,
        " ",
        round(record$seconds$total, 1),
        " seconds"
      )
    },
    error = function(e) {
      message("FAILED ", s$id, " ", conditionMessage(e))
      failed <<- c(failed, s$id)
    }
  )
  gc()
}
if (length(failed)) {
  stop("Retry sites: ", paste(failed, collapse = " "))
}
