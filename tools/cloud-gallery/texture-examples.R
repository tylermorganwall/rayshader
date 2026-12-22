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
relief_review = "--relief-review" %in% commandArgs(TRUE)
hybrid_review = relief_review || "--hybrid-review" %in% commandArgs(TRUE)
contrast_review = hybrid_review || "--contrast-review" %in% commandArgs(TRUE)
shape_review = "--shape-review" %in% commandArgs(TRUE) || contrast_review
edge_review = "--edge-review" %in% commandArgs(TRUE) || shape_review
feedback = "--feedback" %in% commandArgs(TRUE) || edge_review
if (feedback || billow_comparison) {
  stopifnot(matched_cover, !(feedback && billow_comparison))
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
if (feedback) {
  source(file.path(gallery, "feedback-relief.R"))
  out = file.path(gallery, "feedback-gallery", "images")
  options(cores = as.integer(Sys.getenv("RAYSHADER_REVIEW_CORES", "4")))
  plan = read.csv(file.path(gallery, "feedback-experiments.csv"))
  plan = plan[plan$scene == scene & !nzchar(plan$archive), ]
  group_id = substr(plan$id, 1, 1)
  plan = plan[
    if (hybrid_review) {
      plan$id %in% c("H11", "H12")
    } else if (contrast_review) {
      group_id == "H" & !plan$id %in% c("H11", "H12")
    } else if (shape_review) {
      group_id == "G"
    } else if (edge_review) {
      group_id == "F"
    } else {
      !group_id %in% c("F", "G", "H")
    },
  ]
  ids = Sys.getenv("RAYSHADER_REVIEW_IDS", "")
  if (nzchar(ids)) {
    plan = plan[plan$id %in% strsplit(ids, ",", fixed = TRUE)[[1]], ]
  }
  if (relief_review) {
    plan = plan[rep(which(plan$id == "H12"), 3L), ]
    plan$amplitude = 1:3
    plan$id = paste0("relief-", plan$amplitude, "x")
    plan$label = paste0(plan$amplitude, "× fine relief")
    out = file.path(dirname(out), "relief-crops")
  }
  stopifnot(nrow(plan) > 0)
  plan$group = if (relief_review) plan$id else paste(plan$source, plan$texture)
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
dz = if (edge_review) 50 else 100
ground = values(terrain, mat = FALSE)
z = seq(
  floor(min(ground) / dz) * dz + dz / 2,
  max(ground) +
    if (
      shape_review &&
        any(
          plan$texture %in%
            c("observed-shape", "observed-both", "visible-structure")
        )
    ) {
      if (relief_review) 9000 else 6500
    } else {
      4100
    },
  dz
)
profiles = interpolate_cloud_profiles(w, levels, z)
profiles[profiles < 1e-7 | outer(ground, z, function(h, a) a - h > 4000)] = 0
fact = if (edge_review) 48L else 24L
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
if (matched_cover && !feedback) {
  write.csv(
    inputs$depth_summary,
    file.path(out, "depth.csv"),
    row.names = FALSE
  )
}
if (!feedback && !joint_only && !sky_view && !is.null(inputs$reference)) {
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
render_field = function(field, id, view = NULL, extinction = 1) {
  if (!is.null(view)) {
    overhead = view == "overhead"
  }
  high_samples = relief_review || id %in% c("H09", "H10", "H11", "H12")
  long_paths = high_samples || id %in% c("H07", "H08")
  daylight = long_paths || id %in% c("H03", "H06")
  sensor_view = !is.null(view) && view %in% c("goes-view", "sentinel-view")
  low_view = shape_review && !overhead && !sensor_view
  if (low_view) {
    target = target + c(0, 0, -2000 / cell_m)
  }
  cloud = NULL
  if (max(field) > 0) {
    cloud = rayrender::set_medium(
      box,
      rayrender::grid_medium(
        field,
        density_scale = extinction,
        bounds = rbind(-size / 2, size / 2),
        sigma_s = .999 * 8 * cell_m / 1000,
        sigma_a = .001 * 8 * cell_m / 1000,
        g = if (daylight) .85 else .65,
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
  if (sensor_view) {
    source(file.path(gallery, "feedback-satellite-view.R"))
    camera = gallery_satellite_view(view, fine, case, gallery, cache)
    if (relief_review) {
      # Use exactly rows 270:365 and columns 185:280 of the full matched map.
      rc = expand.grid(x = 185:280, y = 270:365)
      uv = camera$uv[(rc$y - 1) * camera$shape[2] + rc$x, , drop = FALSE]
      mid = colMeans(uv)
      camera$uv = sweep(uv, 2, mid, "-")
      camera$dims = 2 *
        ceiling(apply(abs(camera$uv), 2, max) / camera$spacing + 2)
      camera$shape = c(96, 96)
    }
    image_plane = tempfile(fileext = ".png")
    on.exit(unlink(image_plane), add = TRUE)
    # Anchor the image plane to the local terrain. A raised cloud then
    # projects away from the satellite in the north-up orthorectified map.
    target = c(0, median(ground) / cell_m - origin, 0)
    if (relief_review) {
      right = c(-camera$toward[2], camera$toward[1], 0)
      right = right / sqrt(sum(right^2))
      target = target + (mid[1] * right + mid[2] * camera$up) / cell_m
    }
    render_highquality(
      filename = image_plane,
      scene_elements = cloud,
      camera_location = target + 25 * camera$toward,
      camera_lookat = target,
      camera_up = camera$up,
      fov = 0,
      ortho_dimensions = camera$dims * camera$spacing / cell_m,
      width = camera$dims[1],
      height = camera$dims[2],
      samples = if (high_samples) 96L else 24L,
      integrator_type = "nee",
      # Optically thick cores return light after hundreds of scatterings.
      # Roulette samples long paths with compensation after the first 20 bounces.
      max_depth = if (long_paths) 600L else 50L,
      roulette_active_depth = if (long_paths) 20L else 100L,
      light_direction = camera$sun_direction,
      light_altitude = camera$sun_altitude,
      light_intensity = 340,
      environment_light = sky,
      intensity_env = if (daylight) .06 else .45,
      iso = 110
    )
    map_satellite_render(
      image_plane,
      camera,
      file.path(out, paste0(id, ".png"))
    )
    write.csv(
      camera$meta,
      file.path(dirname(out), paste0("camera-", id, ".csv")),
      row.names = FALSE
    )
    return(invisible(NULL))
  }
  # G09/G10 use the 17:02:59 UTC solar bearing of 139.063 degrees plus
  # the true-north rotation of -4.451 degrees in this HRRR projection.
  # In the final camera coordinates +Z is grid north. The orthographic frame
  # spans the outer cell edges and samples one pixel per red-band grid cell.
  render_highquality(
    filename = file.path(
      out,
      paste0(if (overhead && !feedback) "overhead-" else "", id, ".png")
    ),
    scene_elements = cloud,
    camera_location = target +
      if (overhead) {
        c(0, 25, 0)
      } else if (feedback) {
        if (low_view) c(0, 9, -16) else c(0, 7.5, -17)
      } else {
        c(0, 10, -15)
      },
    camera_lookat = target,
    camera_up = if (overhead) c(0, 0, 1) else c(0, 1, 0),
    fov = 0,
    ortho_dimensions = if (overhead) {
      size[c(1, 3)]
    } else {
      if (low_view) {
        c(24000, 10500) / cell_m
      } else if (feedback) {
        c(24000, 14500) / cell_m
      } else {
        c(19000, 10700) / cell_m
      }
    },
    width = if (overhead) {
      ncol(fine)
    } else if (low_view) {
      624
    } else if (feedback) {
      368
    } else {
      540
    },
    height = if (overhead) {
      nrow(fine)
    } else if (low_view) {
      273
    } else if (feedback) {
      222
    } else {
      304
    },
    samples = if (edge_review) {
      24
    } else if (feedback && !(scene == "ozarks" && overhead)) {
      20
    } else {
      32
    },
    integrator_type = "nee",
    light_direction = if (id %in% c("G09", "G10")) 134.612 else 295,
    light_altitude = if (id %in% c("G09", "G10")) 69.873 else 29,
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
if (feedback) {
  # Fill unknown or partly unobserved Sen2Cor render cells with the same
  # 2 km edge-adjusted GOES mask used in the matched gallery.
  mask = inputs$masks$sen2cor
  mask[!is.finite(mask)] = inputs$masks[["goes-edge-2000m"]][!is.finite(mask)]
  inputs$masks$combined = inputs$masks[["satellite-combined"]] = mask
  if (edge_review) {
    source(file.path(gallery, "feedback-cloud-edges.R"))
    calibration = measure_cloud_rim(case, fine, cache, gallery)
    rim = cloud_rim_gain(mask, fine, calibration$length_m)
    if (hybrid_review) {
      rim = rayshader:::cloud_footprint_edges(
        mask,
        fine,
        res(fine),
        calibration$length_m,
        as.vector(t(inputs$reference))
      )
      mask = rim$footprint
      inputs$masks$combined = mask
      message(
        "Fine red reflectance softened ",
        rim$softened,
        " enclosed low-cover cells"
      )
    }
    message(
      "Inward brightness e-folding scale: ",
      round(calibration$length_m),
      " m"
    )
    write.csv(
      calibration$profile,
      file.path(dirname(out), paste0("edge-observations-", scene, ".csv")),
      row.names = FALSE
    )
    # A third octave at 240 m has 3.84 horizontal samples per lattice interval.
    # Modulate its gain continuously at 1.25 km so every cloud gets a different
    # balance of coarse and fine relief. The two original hill fields stay fixed.
    activity = .55 +
      .45 *
        tanh(
          4 *
            ambient::gen_perlin(
              xy[, 1],
              xy[, 2],
              frequency = 1 / 1250,
              seed = 881
            )
        )
    detail = 1 +
      .70 *
        activity *
        ambient::gen_perlin(xy[, 1], xy[, 2], frequency = 1 / 240, seed = 241)
    stopifnot(min(detail) > 0, all(rim$gain >= 0 & rim$gain <= 1))
    edge_audit = list()
    if (shape_review && any(plan$texture != "edge-detail")) {
      source(file.path(gallery, "feedback-cloud-shape.R"))
      catalog = read.csv(file.path(gallery, "feedback-goes-assets.csv"))
      ht = catalog[catalog$scene == scene & catalog$product == "ABI-L2-ACHAC", ]
      stopifnot(nrow(ht) == 1L)
      structure_fit = sample_cloud_structure(
        fine,
        mask,
        base + thickness,
        fetch_texture_asset(
          ht$url,
          file.path(cache, "matched-cover-cod", basename(ht$url)),
          ht$bytes
        ),
        file.path(cache, "matched-cover-cod", basename(case$cod_url))
      )
      # Use the observed broad depth gradients to position lobes between the
      # coarse height anchors. Bound this illustrative height anomaly to 850 m.
      # Smooth shoulders several km wide can surround multiple offset cores.
      occupied = structure_fit$occupied
      core = numeric(ncell(fine))
      core[occupied] = tanh(log(pmax(1, structure_fit$depth) / 13.2))
      shoulder = -expm1(-rim$distance_m / 2200)
      broad_depth = pmax(
        100,
        structure_fit$top - base + 850 * core - 350 * (1 - shoulder)
      )
      base_relief = gallery_billow_multiplier(fine) * detail - 1
      if (contrast_review) {
        red_asset = catalog[
          catalog$scene == scene & catalog$product == "ABI-L2-CMIPC",
        ]
        red_file = fetch_texture_asset(
          red_asset$url,
          file.path(cache, "quartet-goes", basename(red_asset$url)),
          red_asset$bytes
        )
        red_core = cloud_reflectance_structure(fine, structure_fit, red_file)
        # Interpret broad bright cores as deeper, smoother cloud bodies.
        # This bounded height prior acts below the resolution of the IR height.
        broad_depth = pmax(100, broad_depth + red_core$height_offset)
        if (!hybrid_review) base_relief = base_relief * red_core$relief_scale
      }
    }
  }
  if ("guided" %in% plan$texture) {
    reference = gallery_billow_reference(case, fine, cache, gallery)
    measured_texture = rayshader:::cloud_billow_on_grid(
      do.call(rayshader:::estimate_cloud_texture, reference),
      fine
    )
  }
  render_review_group = function(field, rows) {
    for (i in seq_len(nrow(rows))) {
      message("Rendering ", rows$id[i], "  ", rows$label[i], "  ", rows$view[i])
      render_field(
        field,
        rows$id[i],
        view = rows$view[i],
        extinction = rows$extinction[i]
      )
    }
  }
  methods = unique(plan$group)
}
for (method in methods) {
  mask_method = if (billow_comparison) "goes" else method
  satellite_only = FALSE
  if (feedback) {
    variants = plan[plan$group == method, ]
    mask_method = variants$source[1]
    if (mask_method == "hrrr") {
      render_review_group(control, variants)
      next
    }
    satellite_only = mask_method == "satellite-combined"
  }
  mask = if (method == "perlin") {
    rep(1, ncell(fine))
  } else {
    inputs$masks[[mask_method]]
  }
  valid = is.finite(mask)
  stopifnot(any(valid), all(mask[valid] >= 0 & mask[valid] <= 1))
  field = if (satellite_only) array(0, dims) else control
  residual_tau = numeric(length(tau))
  largest_error = 0
  for (k in if (satellite_only) integer() else seq_along(z)) {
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
    kernel = matrix(1 / 49, 7, 7)
    if (edge_review) {
      # Same 875 m box as the original seven 125 m cells.
      weights = c(.5, rep(1, 13), .5) / 14
      kernel = outer(weights, weights)
    }
    smoothed = values(
      focal(
        setValues(rast(fine), support),
        w = kernel,
        fun = "sum",
        fillvalue = 0
      ),
      mat = FALSE
    )
    observed_depth = observed_shape = FALSE
    strength = support * sqrt(pmax(0, smoothed))
    depth = thickness * sqrt(strength)
    original_bumps = !billow_comparison || method == "goes"
    if (!original_bumps) {
      texture = if (method == "matched") measured_texture else "clustered"
      depth = depth *
        rayshader:::cloud_billow_multiplier(xy, max(res(fine)), 1, texture)
    }
    if (feedback) {
      kind = variants$texture[1]
      observed_shape = kind %in%
        c("observed-both", "observed-shape", "visible-structure")
      observed_depth = kind %in%
        c("observed-both", "observed-depth", "visible-structure")
      if (kind %in% c("short", "broad")) {
        depth = depth * feedback_relief(xy, kind, 1)
      } else if (kind == "guided") {
        depth = depth *
          rayshader:::cloud_billow_multiplier(
            xy,
            max(res(fine)),
            1,
            measured_texture
          )
      }
      original_bumps = kind == "uniform" || edge_review
      if (edge_review) {
        # Each sensitivity run uses the same fine-detail realization.
        width_scale = switch(
          kind,
          "edge-short-detail" = .5,
          "edge-long-detail" = 2,
          1
        )
        trial_rim = if (width_scale == 1) {
          rim
        } else {
          cloud_rim_gain(mask, fine, calibration$length_m * width_scale)
        }
        if (
          observed_depth ||
            observed_shape ||
            kind %in%
              c(
                "edge-only",
                "edge-detail",
                "edge-short-detail",
                "edge-long-detail"
              )
        ) {
          # Thin the added layer and reduce its target optical depth. At 4x
          # a change to height alone leaves even a shallow rim opaque.
          depth = depth * trial_rim$gain
          strength = strength * trial_rim$gain^2
        }
        if (
          observed_depth ||
            observed_shape ||
            kind %in%
              c(
                "detail-only",
                "edge-detail",
                "edge-short-detail",
                "edge-long-detail"
              )
        ) {
          depth = depth * detail
        }
      }
    }
    if (observed_shape) {
      # The same fine displacement in metres rides on both envelopes. Making
      # displacement proportional to the new top would exaggerate tall cores.
      # Compress extreme troughs smoothly if they would penetrate the base.
      relief_m = thickness * base_relief
      if (relief_review) {
        relief_m = variants$amplitude[1] * relief_m
      }
      relief_m = ifelse(
        relief_m < 0,
        pmax(relief_m, -.8 * broad_depth),
        relief_m
      )
      depth = sqrt(support * sqrt(pmax(0, smoothed))) *
        rim$gain *
        (broad_depth + relief_m)
      original_bumps = FALSE
      stopifnot(all(base + depth < max(z) + dz / 2), all(depth >= 0))
    }
    puff_base = if (satellite_only) surface + case$base_agl else base
    puff = gallery_puff_profile(depth, fine, puff_base, original_bumps)
    textured_tau = as.vector(apply(field, c(1, 3), sum)) * 8 * dz / 1000
    tau_scale = if (method == "joint") {
      ifelse(valid, inputs$optical_depth, 0)
    } else {
      6
    }
    residual_tau = pmax(0, tau_scale * strength - textured_tau)
    if (observed_depth) {
      # The model and F04 control use 4x extinction. COD is already a final
      # optical depth, so undo the renderer multiplier before allocating it.
      scale_tau = unique(variants$extinction)
      stopifnot(length(scale_tau) == 1L)
      fitted = fit_cloud_optical_depth(
        structure_fit,
        strength,
        textured_tau * scale_tau
      )
      if (contrast_review) {
        fitted = redistribute_cloud_extinction(
          fitted,
          structure_fit,
          red_core$core,
          textured_tau * scale_tau
        )
      }
      residual_tau = pmax(0, fitted$target / scale_tau - textured_tau)
      write.csv(
        fitted$audit,
        file.path(dirname(out), paste0("goes-depth-", variants$id[1], ".csv")),
        row.names = FALSE
      )
    }
    if (observed_shape) {
      active = support > 0
      heights = data.frame(
        percentile = c(10, 50, 90),
        base_asl_m = unname(quantile(base[active], c(.1, .5, .9))),
        envelope_depth_m = unname(quantile(broad_depth[active], c(.1, .5, .9))),
        rendered_top_asl_m = unname(quantile(
          (base + depth)[active],
          c(.1, .5, .9)
        ))
      )
      write.csv(
        heights,
        file.path(dirname(out), paste0("goes-shape-", variants$id[1], ".csv")),
        row.names = FALSE
      )
    }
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
    if (edge_review) {
      # Summarize the actual integrated volume in the same distance bands.
      total_tau = textured_tau + integral
      occupied = valid & support > 0 & is.finite(rim$distance_m)
      band = cut(
        rim$distance_m[occupied],
        c(0, 100, 300, 600, 1200, Inf),
        include.lowest = TRUE
      )
      edge_audit[[method]] = data.frame(
        id = variants$id[1],
        length_m = calibration$length_m * width_scale,
        band = levels(band),
        cells = as.integer(table(band)),
        mean_added_tau = as.numeric(tapply(integral[occupied], band, mean)),
        mean_total_tau = variants$extinction[1] *
          as.numeric(tapply(total_tau[occupied], band, mean)),
        max_integration_error = max(abs(integral - residual_tau)),
        mean_model_tau = mean(textured_tau)
      )
    }
    if (feedback) {
      render_review_group(field, variants)
    } else {
      render_field(field, paste0(method, "-puffs"))
    }
  }
  summary_rows[[method]] = data.frame(
    method = method,
    valid_pct = 100 * mean(valid),
    flagged_pct_of_valid = if (method == "perlin") {
      NA_real_
    } else {
      100 * mean(mask[valid])
    },
    mean_model_tau = if (satellite_only) 0 else mean(tau),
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
if (feedback) {
  if (edge_review) {
    write.csv(
      do.call(rbind, edge_audit),
      file.path(
        dirname(out),
        paste0("edge-columns-", scene, "-", plan$id[1], ".csv")
      ),
      row.names = FALSE
    )
  }
  # Include separate audit files when rendering disjoint sets concurrently.
  if (length(summary_rows)) {
    write.csv(
      do.call(rbind, summary_rows),
      file.path(dirname(out), paste0("audit-", scene, "-", plan$id[1], ".csv")),
      row.names = FALSE
    )
  }
} else if (matched_cover) {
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
