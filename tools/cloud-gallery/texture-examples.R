# Usage from the repository root: Rscript tools/cloud-gallery/texture-examples.R summer
options(rgl.useNULL = TRUE)
library(terra)
library(rayshader)
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
gallery = dirname(normalizePath(script))
source(file.path(gallery, "inputs.R"))
source(file.path(gallery, "dorian-fusion.R"))
source(file.path(gallery, "texture-inputs.R"))
cache = Sys.getenv(
  "RAYSHADER_CLOUD_CACHE",
  file.path(tools::R_user_dir("rayshader", "cache"), "cloud-gallery")
)
matched_cover = "--matched-cover" %in% commandArgs(TRUE)
billow_comparison = "--billow-comparison" %in% commandArgs(TRUE)
if (billow_comparison) {
  stopifnot(matched_cover)
  pkgload::load_all(dirname(dirname(gallery)), quiet = TRUE)
  source(file.path(gallery, "billow-reference.R"))
}
settings = read.csv(file.path(
  gallery,
  if (matched_cover) "matched-cover-scenes.csv" else "texture-scenes.csv"
))
scene = match.arg(commandArgs(TRUE)[1], settings$example)
case = settings[settings$example == scene, ]
root = file.path(gallery, "texture-examples")
out = if (matched_cover) {
  file.path(root, "matched-cover", scene)
} else {
  file.path(root, scene)
}
if (billow_comparison) {
  out = file.path(out, "billows")
}
dir.create(out, recursive = TRUE, showWarnings = FALSE)

# Restrict the view to the lower troposphere. Interpolate liquid and ice on
# geopotential height and sample at actual vertical scale (metres above sea level).
levels = seq(1000, 400, -25)
w = read_gallery_hrrr(cache, levels, cycle = case$cycle)
center = crds(project(
  vect(matrix(c(case$lon, case$lat), 1), crs = "EPSG:4326"),
  crs(w)
))
center = xyFromCell(w, cellFromXY(w, center))
w = crop(w, ext(center[1] + c(-19500, 19500), center[2] + c(-16500, 16500)))
terrain = w[["terrain"]]
cell_m = res(terrain)[1]
dz = 100
ground = values(terrain, mat = FALSE)
z = seq(floor(min(ground) / dz) * dz + dz / 2, max(ground) + 4100, dz)
profiles = interpolate_cloud_profiles(w, levels, z)
profiles[profiles < 1e-7 | outer(ground, z, function(h, a) a - h > 4000)] = 0
fact = 24L
fine = disagg(rast(terrain), fact = fact)
xy = xyFromCell(fine, seq_len(ncell(fine)))
parent = cellFromXY(terrain, xy)
stopifnot(all(tabulate(parent, nbins = ncell(terrain)) == fact^2))
on_fine_grid = function(x) {
  values(
    resample(setValues(rast(terrain), x), fine, method = "bilinear"),
    mat = FALSE
  )
}
surface = on_fine_grid(ground)
dims = c(ncol(fine), length(z), nrow(fine))
control = array(0, dims)
tau = numeric(ncell(fine))
moment = numeric(ncell(fine))
for (k in seq_along(z)) {
  q = on_fine_grid(profiles[, k])
  q[z[k] < surface | z[k] > surface + 4000] = 0
  control[, k, ] = q
  tau = tau + q * 8 * dz / 1000
  moment = moment + q * 8 * dz / 1000 * z[k]
}
# Where the model has appreciable cloud, center the illustrative puffs on
# its density-weighted mean height. In clear columns use a named scene prior.
thickness = if (scene == "snow") 450 else 900
base = pmax(
  surface + 60,
  ifelse(
    tau > .15,
    moment / pmax(tau, 1e-12) - thickness / 2,
    surface + case$base_agl
  )
)
base = pmin(base, surface + 4000 - 2 * thickness)
parallax_height = if (any(tau > .15)) {
  median(moment[tau > .15] / tau[tau > .15])
} else {
  median(surface) + case$base_agl + thickness / 2
}
joint_only = "--joint" %in% commandArgs(TRUE)
sky_view = "--sky" %in% commandArgs(TRUE)
overhead = matched_cover || "--overhead" %in% commandArgs(TRUE)
goes_edges = matched_cover || "--goes-edges" %in% commandArgs(TRUE)
stopifnot(
  sum(c(joint_only, sky_view, overhead)) <= 1,
  !(joint_only || sky_view) || scene == "summer",
  !goes_edges || !joint_only
)
inputs = if (goes_edges) {
  sentinel_texture_inputs(
    if (matched_cover) case$asset_scene else scene,
    fine,
    cache,
    parallax_height,
    gallery,
    edge_offsets_m = if (matched_cover) 2000 else c(0, 1000, 2000),
    include_sentinel = matched_cover,
    cloud_depth_file = if (matched_cover) {
      fetch_texture_asset(
        case$cod_url,
        file.path(cache, "matched-cover-cod", basename(case$cod_url)),
        case$cod_bytes
      )
    }
  )
} else if (scene %in% c("viirs", "modis", "landsat")) {
  polar_texture_inputs(scene, fine, cache)
} else {
  sentinel_texture_inputs(scene, fine, cache, parallax_height, gallery)
}
if (matched_cover) {
  write.csv(
    inputs$depth_summary,
    file.path(out, "depth.csv"),
    row.names = FALSE
  )
}
if (!joint_only && !sky_view && !is.null(inputs$reference)) {
  red = inputs$reference
  # A fixed reflectance scale allows brightness comparisons across matched scenes.
  limits = if (matched_cover) {
    c(0, 1)
  } else {
    quantile(red, c(.02, .98), na.rm = TRUE)
  }
  red = pmin(pmax((red - limits[1]) / diff(limits), 0), 1)^.85
  red[!is.finite(red)] = .5
  png::writePNG(red, file.path(out, "observed-red.png"))
}
# Fixed-seed 3D noise stays correlated across heights. Scaling vertical
# coordinates more strongly gives the sub-kilometre billows shallower relief.
billows = array(1, dims)
for (k in seq_along(z)) {
  if (!any(control[, k, ] > 0)) {
    next
  }
  broad = ambient::gen_perlin(
    xy[, 1],
    xy[, 2],
    rep(2 * z[k], nrow(xy)),
    frequency = 1 / 1500,
    seed = 73
  )
  small = ambient::gen_perlin(
    xy[, 1],
    xy[, 2],
    rep(2 * z[k], nrow(xy)),
    frequency = 1 / 480,
    seed = 37
  )
  billows[, k, ] = exp(pmin(2.5, pmax(-2.5, 4 * broad + 1.8 * small)))
}
# Construct an identical physical scene for each variant. The ground color is
# illustrative. Model heights, horizontal grid, camera, exposure and seed match.
hm = matrix(ground, nrow = ncol(terrain))
land = matrix(values(w[["land"]], mat = FALSE), nrow = ncol(terrain))
if (overhead) {
  # The terrain mesh ends at the outermost cell centers. Extend the edge
  # values so the ground covers the half-cells at the edge of the red image.
  ix = c(1, seq_len(nrow(hm)), nrow(hm))
  iz = c(1, seq_len(ncol(hm)), ncol(hm))
  hm = hm[ix, iz]
  land = land[ix, iz]
}
land_rgb = if (scene == "snow") c(.64, .70, .75) else c(.16, .24, .14)
ocean_rgb = c(.08, .17, .23)
texture = array(0, c(dim(hm), 3))
for (ch in 1:3) {
  texture[,, ch] = land_rgb[ch] * land + ocean_rgb[ch] * (1 - land)
}
plot_3d(texture, hm, zscale = cell_m, solid = FALSE, shadow = FALSE)
origin = mean(rgl::par3d("bbox")[3:4])
target = c(0, (median(ground) + 650) / cell_m - origin, 0)
size = c(ncol(terrain), length(z) * dz / cell_m, nrow(terrain))
box = rayrender::cube(
  y = mean(z) / cell_m - origin,
  xwidth = size[1],
  ywidth = size[2] + 2,
  zwidth = size[3]
)
sky = tempfile(fileext = ".png")
png::writePNG(array(.85, c(8, 16, 3)), sky)
render_field = function(field, id) {
  cloud = NULL
  if (max(field) > 0) {
    cloud = rayrender::set_medium(
      box,
      rayrender::grid_medium(
        field,
        bounds = rbind(-size / 2, size / 2),
        sigma_s = .999 * 8 * cell_m / 1000,
        sigma_a = .001 * 8 * cell_m / 1000,
        g = .65,
        haze = FALSE
      )
    )
  }
  set.seed(614)
  if (sky_view) {
    # Fixed eye near ground, looking above the horizon towards the cloud field.
    # Relight the same observed midday footprints under an illustrative evening sky.
    camera = c(0, (max(ground) + 90) / cell_m - origin, -2.7)
    north = crds(project(
      vect(matrix(c(case$lon, case$lat + .01), 1), crs = "EPSG:4326"),
      crs(w)
    )) -
      crds(project(
        vect(matrix(c(case$lon, case$lat), 1), crs = "EPSG:4326"),
        crs(w)
      ))
    render_highquality(
      filename = file.path(out, paste0("sky-", id, ".png")),
      scene_elements = cloud,
      camera_location = camera,
      camera_lookat = camera + c(.10, .57, 1),
      camera_up = c(0, 1, 0),
      fov = 49,
      width = 560,
      height = 315,
      samples = 24,
      integrator_type = "nee",
      lat = case$lat,
      long = case$lon,
      datetime = as.POSIXct("2024-06-02 00:58:00", tz = "UTC"),
      light = FALSE,
      sky_query_altitude = TRUE,
      sky_haze = FALSE,
      sky_args = list(
        meters_per_unit = cell_m,
        visibility = 65,
        albedo = .25,
        moon = FALSE,
        sampling_resolution = 32,
        sun_resolution = 128,
        rotation = atan2(north[1], north[2]) * 180 / pi
      ),
      iso = 20,
      tonemap = "uncharted",
      bloom = FALSE
    )
    return(invisible(NULL))
  }
  # In the final camera coordinates +Z is grid north. The orthographic frame
  # spans the outer cell edges and samples one pixel per red-band grid cell.
  render_highquality(
    filename = file.path(
      out,
      paste0(if (overhead) "overhead-" else "", id, ".png")
    ),
    scene_elements = cloud,
    camera_location = target + if (overhead) c(0, 25, 0) else c(0, 10, -15),
    camera_lookat = target,
    camera_up = if (overhead) c(0, 0, 1) else c(0, 1, 0),
    fov = 0,
    ortho_dimensions = if (overhead) {
      size[c(1, 3)]
    } else {
      c(19000, 10700) / cell_m
    },
    width = if (overhead) ncol(fine) else 540,
    height = if (overhead) nrow(fine) else 304,
    samples = 32,
    integrator_type = "nee",
    light_direction = 295,
    light_altitude = 29,
    light_intensity = 340,
    environment_light = sky,
    intensity_env = .45,
    iso = 110
  )
}
methods = c("perlin", names(inputs$masks))
if (scene == "summer" && !goes_edges) {
  # Treat a valid coarse retrieval as representative of in-cloud optical depth
  # on the finer Sentinel footprint. This deliberately leaves clear subpixels
  # transparent. It makes no assumption about a GOES pixel-mean extinction.
  inputs$masks$joint = ifelse(
    is.na(inputs$optical_depth),
    NA,
    ifelse(inputs$optical_depth == 0, 0, inputs$masks$sen2cor)
  )
  methods = c(methods, "joint")
}
if (goes_edges) {
  methods = names(inputs$masks)
} else if (joint_only) {
  methods = "joint"
} else {
  render_field(control, "hrrr")
}
if (sky_view && !goes_edges) {
  methods = c("goes", "fmask", "sen2cor", "joint")
}
summary_rows = list()
if (matched_cover) {
  common = is.finite(inputs$masks$goes) & is.finite(inputs$masks$sen2cor)
  stopifnot(
    any(common),
    identical(
      is.na(inputs$masks$goes),
      is.na(inputs$masks[["goes-edge-2000m"]])
    )
  )
}
if (billow_comparison) {
  reference = gallery_billow_reference(case, fine, cache, gallery)
  measurements = do.call(rayshader:::estimate_cloud_texture, reference)
  writeRaster(
    measurements,
    file.path(out, "cloud-texture.tif"),
    overwrite = TRUE
  )
  measured_texture = rayshader:::cloud_billow_on_grid(measurements, fine)
  methods = c("goes", "clustered", "matched")
}
for (method in methods) {
  mask_method = if (billow_comparison) "goes" else method
  mask = if (method == "perlin") {
    rep(1, ncell(fine))
  } else {
    inputs$masks[[mask_method]]
  }
  valid = is.finite(mask)
  stopifnot(any(valid), all(mask[valid] >= 0 & mask[valid] <= 1))
  field = control
  residual_tau = numeric(length(tau))
  largest_error = 0
  for (k in seq_along(z)) {
    original = as.vector(control[, k, ])
    if (!any(original > 0)) {
      next
    }
    # Allocate the existing mixing ratio among valid subpixels in each 3 km
    # cell at THIS altitude. Keep unknown subpixels identical to the control.
    # The positive floor prevents extreme amplification in mostly clear cells.
    raw = original * as.vector(billows[, k, ]) * (.14 + mask)
    totals = rowsum(
      cbind(
        original = ifelse(valid, original, 0),
        weighted = ifelse(valid, raw, 0)
      ),
      parent,
      reorder = FALSE
    )
    ratio = totals[, 1] / pmax(totals[, 2], 1e-30)
    textured = original
    textured[valid] = raw[valid] * ratio[parent[valid]]
    error = rowsum(textured - original, parent, reorder = FALSE) / fact^2
    largest_error = max(largest_error, abs(error))
    field[, k, ] = textured
  }
  stopifnot(largest_error < 1e-10, all(is.finite(field)), min(field) >= 0)
  if (!goes_edges && !sky_view && method != "joint") {
    render_field(field, method)
  }
  if (method != "perlin") {
    # A second, explicitly additive mode for small clouds missing from HRRR.
    # The local mean tapers the added volume. Multiplying by the footprint
    # confines the puffs to its support, including any horizontal displacement.
    # Optical depth 6 and nominal thickness are shared scene settings.
    support = ifelse(valid, mask, 0)
    smoothed = values(
      focal(
        setValues(rast(fine), support),
        w = matrix(1 / 49, 7, 7),
        fun = "sum",
        fillvalue = 0
      ),
      mat = FALSE
    )
    strength = support * sqrt(pmax(0, smoothed))
    depth = thickness * sqrt(strength)
    original_bumps = !billow_comparison || method == "goes"
    if (!original_bumps) {
      texture = if (method == "matched") measured_texture else "clustered"
      depth = depth *
        rayshader:::cloud_billow_multiplier(xy, max(res(fine)), 1, texture)
    }
    puff = gallery_puff_profile(depth, fine, base, original_bumps)
    textured_tau = as.vector(apply(field, c(1, 3), sum)) * 8 * dz / 1000
    tau_scale = if (method == "joint") {
      ifelse(valid, inputs$optical_depth, 0)
    } else {
      6
    }
    residual_tau = pmax(0, tau_scale * strength - textured_tau)
    integral = numeric(length(tau))
    for (k in seq_along(z)) {
      add = residual_tau * (puff(z[k] + dz / 2) - puff(z[k] - dz / 2))
      field[, k, ] = as.vector(field[, k, ]) + add / (8 * dz / 1000)
      integral = integral + add
    }
    stopifnot(
      max(abs(integral - residual_tau)) < 1e-7,
      all(integral[!valid | support == 0] == 0)
    )
    render_field(field, paste0(method, "-puffs"))
  }
  summary_rows[[method]] = data.frame(
    method = method,
    valid_pct = 100 * mean(valid),
    flagged_pct_of_valid = if (method == "perlin") {
      NA_real_
    } else {
      100 * mean(mask[valid])
    },
    mean_model_tau = mean(tau),
    mean_added_tau = mean(residual_tau),
    max_parent_layer_mean_error_g_kg = largest_error,
    goes_navigation_height_m = parallax_height
  )
  if (matched_cover) {
    # Count each horizontal or vertical cloud/clear transition once. Both
    # neighboring cells must be observed by both sensors for every method.
    footprint = mask >= .5
    footprint[!common] = NA
    flags = matrix(footprint, nrow = nrow(fine), byrow = TRUE)
    transitions = sum(flags[-1, ] != flags[-nrow(flags), ], na.rm = TRUE) +
      sum(flags[, -1] != flags[, -ncol(flags)], na.rm = TRUE)
    summary_rows[[method]]$common_valid_pct = mean(common) * 100
    summary_rows[[method]]$common_cover_pct = mean(mask[common]) * 100
    summary_rows[[method]]$common_edge_count = transitions
    summary_rows[[method]]$agreement_sen2cor_pct = 100 *
      mean(footprint[common] == (inputs$masks$sen2cor[common] >= .5))
  } else if (goes_edges) {
    summary_rows[[method]]$changed_class_pct = 100 *
      mean(
        (mask[valid] >= .5) != inputs$masks$goes[valid]
      )
  }
}
rgl::close3d()
if (matched_cover) {
  write.csv(
    do.call(rbind, summary_rows),
    file.path(out, "metrics.csv"),
    row.names = FALSE
  )
} else if (goes_edges && overhead) {
  write.csv(
    do.call(rbind, summary_rows),
    file.path(out, "goes-edge-footprints.csv"),
    row.names = FALSE
  )
} else if (!goes_edges && !sky_view && !overhead) {
  write.csv(
    do.call(rbind, summary_rows),
    file.path(out, if (joint_only) "joint.csv" else "comparison.csv"),
    row.names = FALSE
  )
}
