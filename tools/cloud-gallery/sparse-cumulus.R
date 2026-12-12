# Scattered marine clouds east of Daytona Beach, 1 September 2019 at 18 UTC.
options(rgl.useNULL = TRUE)
library(rayshader)
library(terra)
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
gallery_dir = dirname(normalizePath(script))
source(file.path(gallery_dir, "inputs.R"))
source(file.path(gallery_dir, "dorian-fusion.R"))
out = file.path(gallery_dir, "sparse-cumulus")
args = commandArgs(TRUE)
threshold_case = identical(args[1], "--threshold-case")
operational = identical(args, "--goes-mask")
billows = identical(args, "--billows") || threshold_case || operational
if (operational) {
  out = file.path(out, "goes-mask")
}
red_contrast = .055
min_kelvin = 283
min_cells = 3
if (threshold_case) {
  # Individual run used by sparse-thresholds.R. Isolate all outputs from the
  # original gallery and keep the same oblique camera and fixed Perlin seeds.
  stopifnot(length(args) == 5L)
  red_contrast = as.numeric(args[2])
  min_kelvin = as.numeric(args[3])
  min_cells = as.numeric(args[4])
  stopifnot(
    all(is.finite(c(red_contrast, min_kelvin, min_cells))),
    red_contrast >= 0,
    min_kelvin > 0,
    min_cells >= 1,
    min_cells == floor(min_cells)
  )
  out = args[5]
}
dir.create(out, recursive = TRUE, showWarnings = FALSE)
cache = Sys.getenv(
  "RAYSHADER_CLOUD_CACHE",
  file.path(tools::R_user_dir("rayshader", "cache"), "cloud-gallery")
)

# Pad the displayed 42 x 28 km frame for oblique rays and feature matching.
levels = seq(1000, 100, -25)
weather = read_gallery_hrrr(cache, levels, cycle = "20190901-18")
location = vect(matrix(c(-80.0, 29.5), nrow = 1), crs = "EPSG:4326")
p = as.numeric(crds(project(location, crs(weather))))
weather = crop(weather, ext(p[1] + c(-36000, 36000), p[2] + c(-27000, 27000)))
terrain = weather[["terrain"]]
center = c(
  mean(c(xmin(terrain), xmax(terrain))),
  mean(c(ymin(terrain), ymax(terrain)))
)
frame = ext(center[1] + c(-21000, 21000), center[2] + c(-14000, 14000))
stopifnot(all(values(weather[["land"]]) == 0), all(is.finite(values(weather))))
dz = 100
altitude = seq(dz / 2, 18000 - dz / 2, dz)
model = interpolate_cloud_profiles(weather, levels, altitude)
# Same visual calibration as the Dorian examples. Use all heights for the
# render, and separately look for comparable low cloud in the bottom 4 km.
tau_low = rowSums(model[, altitude <= 4000]) * 8 * dz / 1000
nearby_model_xy = xyFromCell(terrain, which(tau_low >= 0.3))

# Sample the visible and IR observations at an assumed 1.4 km height to
# account for GOES's oblique viewing angle. A 500 m comparison grid avoids
# counting interpolated 150 m rendering voxels as independent observations.
sample_grid = disagg(rast(terrain), fact = 6)
goes = read_dorian_goes(cache, terrain)
ll = crds(project(as.points(sample_grid, values = FALSE), "EPSG:4326")) *
  pi /
  180
scan = goes16_scan_navigation(ll)
xy_goes = scan(1400)
red = setValues(
  rast(sample_grid),
  extract(goes$red, xy_goes, method = "bilinear")[[1]]
)
brightness = values(red, mat = FALSE)
ir = extract(goes$bt, xy_goes, method = "bilinear")[[1]]
cloud_flag = extract(goes$clear, xy_goes)[[1]] == 0
if (!operational) {
  stopifnot(all(is.finite(brightness)), all(is.finite(ir)))
}

# Over dark open water, select warm, locally bright patches. The 20th
# percentile estimates this scene's ocean background. The temperature gate
# rejects cold high clouds; the 2 km binary cloud mask is a separate check.
ocean = unname(quantile(brightness, .20, na.rm = TRUE))
onset = ocean + red_contrast
labels = detect_gallery_puffs(
  sample_grid,
  brightness,
  ir,
  onset,
  min_kelvin,
  min_cells
)
xy = xyFromCell(sample_grid, seq_len(ncell(sample_grid)))
in_frame = xy[, 1] > xmin(frame) &
  xy[, 1] < xmax(frame) &
  xy[, 2] > ymin(frame) &
  xy[, 2] < ymax(frame)
if (operational) {
  # Both detection methods see the same cells. Score the classifiers here,
  # before the optical-depth retrieval or any fine-grid rendering or smoothing.
  valid = in_frame & is.finite(ir) & is.finite(brightness) & !is.na(cloud_flag)
  old = !is.na(labels)
  tau_obs = extract(goes$tau, xy_goes)[[1]]
  write.csv(
    data.frame(
      valid_cells = sum(valid),
      previous_cloud_cells = sum(old[valid]),
      goes_cloud_cells = sum(cloud_flag[valid]),
      both_cloud_cells = sum(old[valid] & cloud_flag[valid]),
      goes_cloud_with_optical_depth = sum(
        cloud_flag[valid] & is.finite(tau_obs[valid])
      ),
      median_cloud_optical_depth = median(
        tau_obs[valid & cloud_flag],
        na.rm = TRUE
      )
    ),
    file.path(out, "coverage.csv"),
    row.names = FALSE
  )
  mask = crop(setValues(rast(sample_grid), as.numeric(cloud_flag)), frame)
  png::writePNG(as.matrix(mask, wide = TRUE), file.path(out, "footprint.png"))
} else {
  cells_by_puff = split(which(!is.na(labels)), labels[!is.na(labels)])
  # Exclude clipped objects from counts and sizes but keep them in the renders.
  complete = Filter(function(cells) all(in_frame[cells]), cells_by_puff)
  puffs = do.call(
    rbind,
    lapply(complete, function(cells) {
      pts = xy[cells, , drop = FALSE]
      close = FALSE
      if (nrow(nearby_model_xy)) {
        close = any(vapply(
          seq_len(nrow(pts)),
          function(i) {
            any(rowSums(sweep(nearby_model_xy, 2, pts[i, ])^2) <= 3000^2)
          },
          logical(1)
        ))
      }
      data.frame(
        x_m = mean(pts[, 1]),
        y_m = mean(pts[, 2]),
        diameter_km = 2 *
          sqrt(length(cells) * prod(res(sample_grid)) / pi) /
          1000,
        goes_mask_cloudy = any(cloud_flag[cells] %in% TRUE),
        nearby_hrrr_low_cloud = close
      )
    })
  )
  if (length(complete)) {
    geo = crds(project(
      vect(as.matrix(puffs[, c("x_m", "y_m")]), crs = crs(terrain)),
      "EPSG:4326"
    ))
    puffs = data.frame(longitude = geo[, 1], latitude = geo[, 2], puffs[, 3:5])
  } else {
    puffs = data.frame(
      longitude = numeric(),
      latitude = numeric(),
      diameter_km = numeric(),
      goes_mask_cloudy = logical(),
      nearby_hrrr_low_cloud = logical()
    )
  }
  if (!threshold_case) {
    write.csv(puffs, file.path(out, "puffs.csv"), row.names = FALSE)
  }
  cover = mean(!is.na(labels[in_frame]))
  if (threshold_case) {
    mask = crop(setValues(rast(sample_grid), as.numeric(!is.na(labels))), frame)
    png::writePNG(as.matrix(mask, wide = TRUE), file.path(out, "mask.png"))
    channels = list(
      red = brightness[in_frame],
      ir = ir[in_frame],
      cloud_mask = cloud_flag[in_frame]
    )
    channels = lapply(
      channels,
      matrix,
      nrow = nrow(mask),
      ncol = ncol(mask),
      byrow = TRUE
    )
    saveRDS(channels, file.path(out, "inputs.rds"))
    write.csv(
      data.frame(
        red_contrast,
        min_kelvin,
        min_cells,
        red_background = ocean,
        red_cutoff = onset,
        complete_objects = nrow(puffs),
        coverage_percent = 100 * cover,
        objects_overlapping_goes_mask = sum(puffs$goes_mask_cloudy),
        ir_min_in_frame = min(ir[in_frame]),
        ir_max_in_frame = max(ir[in_frame])
      ),
      file.path(out, "metrics.csv"),
      row.names = FALSE
    )
  }
  message(sprintf(
    "%d complete patches; %d below 3 km; median diameter %.2f km; %.1f%% footprint; %d have a nearby model column; %d have support from the 2 km cloud mask.",
    nrow(puffs),
    sum(puffs$diameter_km < 3),
    median(puffs$diameter_km),
    100 * cover,
    sum(puffs$nearby_hrrr_low_cloud),
    sum(puffs$goes_mask_cloudy)
  ))
  message(sprintf(
    "Red onset %.3f, ocean %.3f, model max low optical depth %.4g, max condensate %.4g g/kg.",
    onset,
    ocean,
    max(tau_low),
    max(model)
  ))
}

# The same visible-band data are displayed with a contrast stretch above the
# ocean background. Their geolocation and map footprint match the renders.
observed = as.matrix(crop(red, frame), wide = TRUE)
png::writePNG(
  pmin(pmax((observed - ocean + .02) / .35, 0), 1)^.7,
  file.path(out, "goes.png")
)

# Preserve every populated HRRR altitude. Give the detected footprints a
# nominal base and a rounded top that rises with local visible contrast.
# Brightness shapes the puffs; optical depth and cloud base are assumptions.
keep = which(altitude <= 3000 | colSums(model) > 0)
altitude = altitude[seq_len(max(keep))]
model = model[, seq_along(altitude), drop = FALSE]
fine = disagg(rast(terrain), fact = 20)
if (operational) {
  # Keep categorical boundaries with nearest-neighbour sampling. The shared
  # reader assigns clear columns zero and redistributes each valid 2 km
  # optical-depth retrieval using the subpixel red reflectance. Each 2 km
  # parent retains its mean. Missing retrievals leave the HRRR column alone.
  ll_fine = crds(project(as.points(fine, values = FALSE), "EPSG:4326")) *
    pi /
    180
  xy_fine = goes16_scan_navigation(ll_fine)(1400)
  tau = extract(goes$tau, xy_fine)[[1]]
  clear = extract(goes$clear, xy_fine)[[1]]
  stopifnot(all(tau[which(clear == 1)] == 0), all(is.na(tau[is.na(clear)])))
  tau[!is.finite(tau)] = 0
  # Match the legacy thickness scale for a given optical depth while leaving
  # the retrieved optical depth intact. The marine deck height is illustrative.
  depth = 1100 * pmin(1, (tau / 14)^(1 / (2 * 1.15)))
  puff = list(
    tau = tau,
    fraction_below = gallery_puff_profile(depth, fine, 800, billows)
  )
} else {
  puff = gallery_puff_layer(
    brightness,
    onset,
    !is.na(labels),
    sample_grid,
    fine,
    base = 800,
    billows = billows
  )
}
# Add only the missing optical depth in the puff layer. Clear satellite pixels
# and all cloud above the puff layer retain the original HRRR density.
low_fine = values(
  resample(setValues(rast(terrain), tau_low), fine, method = "bilinear"),
  mat = FALSE
)
excess = pmax(0, puff$tau - low_fine)
control = array(0, c(ncol(fine), length(altitude), nrow(fine)))
fused = control
integral = numeric(length(excess))
for (k in seq_along(altitude)) {
  coarse = setValues(rast(terrain), model[, k])
  q = values(resample(coarse, fine, method = "bilinear"), mat = FALSE)
  fraction = puff$fraction_below(altitude[k] + dz / 2) -
    puff$fraction_below(altitude[k] - dz / 2)
  added = excess * fraction / (8 * dz / 1000)
  control[, k, ] = q
  fused[, k, ] = q + added
  integral = integral + added * 8 * dz / 1000
}
stopifnot(
  all(is.finite(fused)),
  min(fused) >= 0,
  max(abs(excess - integral)) < 1e-6
)

cell_m = res(terrain)[1]
hm = matrix(0, ncol(terrain), nrow(terrain))
texture = array(rep(c(.095, .15, .245), each = length(hm)), c(dim(hm), 3))
plot_3d(texture, hm, zscale = cell_m, solid = FALSE, shadow = FALSE)
origin_y = mean(rgl::par3d("bbox")[3:4])
size = c(ncol(terrain), length(altitude) * dz / cell_m, nrow(terrain))
box = rayrender::cube(
  y = mean(altitude) / cell_m - origin_y,
  xwidth = size[1],
  ywidth = size[2] + 2,
  zwidth = size[3]
)
sky = tempfile(fileext = ".png")
png::writePNG(array(.82, c(8, 16, 3)), sky)
views = if (billows) "billows" else c("hrrr", "fused", "oblique")
for (view in views) {
  field = if (view == "hrrr") control else fused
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
  angled = view %in% c("oblique", "billows")
  target = if (angled) c(0, 0.4, 0) else c(0, 0, 0)
  offset = if (angled) c(0, 10, -18) else c(0, 35, 0)
  width_km = if (angled) 22.5 else 42
  message("Rendering ", view)
  set.seed(20190901)
  render_highquality(
    filename = file.path(out, paste0(view, ".png")),
    scene_elements = cloud,
    camera_location = target + offset,
    camera_lookat = target,
    camera_up = if (angled) c(0, 1, 0) else c(0, 0, 1),
    fov = 0,
    ortho_dimensions = width_km * 1000 / cell_m * c(1, 2 / 3),
    width = 750,
    height = 500,
    samples = 48,
    integrator_type = "nee",
    light_direction = 285,
    light_altitude = 35,
    light_intensity = 400,
    environment_light = sky,
    intensity_env = .45,
    iso = 120
  )
}
rgl::close3d()
if (operational) {
  source(file.path(gallery_dir, "sparse-mask-comparison.R"))
}
