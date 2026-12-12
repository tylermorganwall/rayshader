# Evaluate the Daytona warm-puff detector on land, holding the GOES scan fixed.
options(rgl.useNULL = TRUE)
library(terra)
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
gallery = dirname(normalizePath(script))
source(file.path(gallery, "inputs.R"))
source(file.path(gallery, "dorian-fusion.R"))
out = file.path(gallery, "land-cumulus")
dir.create(out, showWarnings = FALSE)
cache = Sys.getenv(
  "RAYSHADER_CLOUD_CACHE",
  file.path(tools::R_user_dir("rayshader", "cache"), "cloud-gallery")
)
# Include pressure levels above the 4 km comparison ceiling for interpolation.
levels = seq(1000, 400, -25)
weather = read_gallery_hrrr(cache, levels, cycle = "20190901-18")

# Clear-sky reference scenes before the evaluation date (August 27, 29, 31).
# The matched GOES-East CONUS slot keeps the look angle and solar time similar.
starts = c(
  "20192391801168_e20192391803541",
  "20192411801162_e20192411803535",
  "20192431801159_e20192431803532"
)
hist_files = data.frame(
  day = c("239", "241", "243"),
  red = paste0(
    "OR_ABI-L2-CMIPC-M6C02_G16_s",
    starts,
    "_c",
    c("20192391804068", "20192411804070", "20192431804064"),
    ".nc"
  ),
  mask = paste0(
    "OR_ABI-L2-ACMC-M6_G16_s",
    starts,
    "_c",
    c("20192391804399", "20192411804409", "20192431804369"),
    ".nc"
  ),
  red_bytes = c(78314550, 76982843, 78983124),
  mask_bytes = c(423441, 449646, 446982)
)
directory = file.path(cache, "land-background-goes16")
dir.create(directory, showWarnings = FALSE, recursive = TRUE)
history = lapply(seq_len(nrow(hist_files)), function(i) {
  row = hist_files[i, ]
  files = c(red = row$red, mask = row$mask)
  bytes = c(red = row$red_bytes, mask = row$mask_bytes)
  products = c(red = "CMIPC", mask = "ACMC")
  datasets = list()
  for (key in names(files)) {
    path = file.path(directory, files[[key]])
    if (!file.exists(path) || file.size(path) != bytes[[key]]) {
      url = sprintf(
        "https://noaa-goes16.s3.amazonaws.com/ABI-L2-%s/2019/%s/18/%s",
        products[[key]],
        row$day,
        files[[key]]
      )
      tmp = tempfile(tmpdir = directory)
      download.file(url, tmp, mode = "wb", quiet = TRUE)
      stopifnot(file.size(tmp) == bytes[[key]], file.rename(tmp, path))
    }
    datasets[[key]] = sds(path)
  }
  datasets
})
sites = data.frame(
  site = c(
    "Daytona offshore",
    "Ocala National Forest",
    "Nacogdoches",
    "Orlando",
    "Belle Glade",
    "White Sands",
    "Phoenix"
  ),
  lon = c(-80, -81.65, -94.66, -81.38, -80.72, -106.24, -112.07),
  lat = c(29.5, 29.20, 31.6, 28.54, 26.59, 32.82, 33.45),
  surface = c("water", rep("land", 6))
)
results = list()
maps = list()
render_sites = list()
pct = function(x) if (length(x)) 100 * mean(x) else NA_real_
for (i in seq_len(nrow(sites))) {
  site = sites[i, ]
  p = as.numeric(crds(project(
    vect(matrix(c(site$lon, site$lat), nrow = 1), crs = "EPSG:4326"),
    crs(weather)
  )))
  w = crop(weather, ext(p[1] + c(-36000, 36000), p[2] + c(-27000, 27000)))
  terrain = w[["terrain"]]
  grid = disagg(rast(terrain), fact = 6)
  ctr = c(mean(c(xmin(w), xmax(w))), mean(c(ymin(w), ymax(w))))
  frame = ext(ctr[1] + c(-21000, 21000), ctr[2] + c(-14000, 14000))
  goes = read_dorian_goes(cache, terrain)
  ll = crds(project(as.points(grid, values = FALSE), "EPSG:4326")) * pi / 180
  scan = goes16_scan_navigation(ll)
  ground = values(resample(terrain, grid, method = "bilinear"), mat = FALSE)
  # The original 1.4 km cloud-height assumption here is above local terrain.
  # Use identical scan coordinates for every date so stationary terrain lines up.
  xy = scan(ground + 1400)
  red = extract(goes$red, xy, method = "bilinear")[[1]]
  ir = extract(goes$bt, xy, method = "bilinear")[[1]]
  reference = extract(goes$clear, xy)[[1]] == 0
  history_red = vapply(
    history,
    function(day) {
      # Restrict processing to this fixed-grid window before applying quality
      # flags. Red-band CMI/DQF and mask BCM/DQF use different native grids.
      win = ext(goes$red)
      r = crop(day$red["CMI"], win)
      r = ifel(crop(day$red["DQF"], win) == 0, r, NA)
      clear = ifel(
        crop(day$mask["DQF"], win) == 0,
        crop(day$mask["BCM"], win) == 0,
        NA
      )
      seen_clear = extract(clear, xy)[[1]]
      value = extract(r, xy, method = "bilinear")[[1]]
      value[is.na(seen_clear) | seen_clear == 0] = NA_real_
      value
    },
    numeric(ncell(grid))
  )
  has_background = rowSums(is.finite(history_red)) > 0
  baseline = unname(quantile(red, .2, na.rm = TRUE))
  background = rep(baseline, ncell(grid))
  background[has_background] = apply(
    history_red[has_background, , drop = FALSE],
    1,
    median,
    na.rm = TRUE
  )
  footprints = list(
    "Scene percentile" = detect_gallery_puffs(
      grid,
      red,
      ir,
      baseline + .055,
      283,
      3
    ),
    "Clear-sky history" = detect_gallery_puffs(
      grid,
      red,
      ir,
      background + .055,
      283,
      3
    )
  )
  plain = !is.na(footprints[[1]])
  adjusted = !is.na(footprints[[2]])
  land = values(resample(w[["land"]], grid, method = "near"), mat = FALSE) > .5
  on_surface = if (site$surface == "water") !land else land
  loc = xyFromCell(grid, seq_len(ncell(grid)))
  # Same low-cloud and distance criteria as the Daytona comparison. Distances
  # are between actual cell centers in the HRRR projection, in metres.
  profiles = interpolate_cloud_profiles(w, levels, seq(50, 3950, by = 100))
  model_cloud = which(rowSums(profiles) * 8 * .1 >= .3)
  near_model = rep(FALSE, ncell(grid))
  for (cell in model_cloud) {
    center = xyFromCell(terrain, cell)
    near_model = near_model |
      (loc[, 1] - center[1])^2 + (loc[, 2] - center[2])^2 <= 3000^2
  }
  inframe = abs(loc[, 1] - ctr[1]) < 21000 & abs(loc[, 2] - ctr[2]) < 14000
  valid = inframe &
    on_surface &
    is.finite(red) &
    is.finite(ir) &
    !is.na(reference)
  stopifnot(any(valid), all(is.finite(background)))
  for (method in names(footprints)) {
    ids = footprints[[method]]
    det = !is.na(ids)
    # Count only footprints lying wholly inside the scored surface and frame.
    complete_ids = setdiff(unique(ids[valid & det]), unique(ids[!valid & det]))
    sizes = as.numeric(table(ids[ids %in% complete_ids]))
    diameters = 2 * sqrt(sizes * prod(res(grid)) / pi) / 1000
    # All percentages are area fractions on the 500 m comparison grid.
    # The 2 km operational mask is a reference from the same sensor.
    results[[length(results) + 1]] = data.frame(
      site = site$site,
      lon = site$lon,
      lat = site$lat,
      method,
      valid_cells = sum(valid),
      valid_percent_of_frame = pct(valid[inframe]),
      background_available_pct = pct(has_background[valid]),
      uniform_red_background = baseline,
      complete_patches = length(diameters),
      complete_patches_under_3km = sum(diameters < 3),
      complete_patches_near_model_cloud = sum(
        complete_ids %in% ids[near_model]
      ),
      complete_patches_overlapping_mask = sum(
        complete_ids %in% ids[reference %in% TRUE]
      ),
      median_diameter_km = median(diameters),
      detected_pct = pct(det[valid]),
      reference_cloud_pct = pct(reference[valid]),
      fraction_of_reference_clear_flagged_pct = pct(det[valid & !reference]),
      fraction_of_detected_reference_cloud_pct = pct(reference[valid & det]),
      fraction_of_warm_reference_cloud_flagged_pct = pct(det[
        valid & reference & ir >= 283
      ]),
      reference_clear_cells = sum(valid & !reference),
      warm_reference_cloud_cells = sum(valid & reference & ir >= 283),
      detected_reference_clear_cells = sum(valid & !reference & det),
      detected_reference_cloud_cells = sum(valid & reference & det)
    )
  }
  if (site$site %in% c("Nacogdoches", "Orlando", "White Sands")) {
    render_sites[[site$site]] = list(
      grid = grid,
      terrain = terrain,
      ground = ground,
      red = red,
      scene_cutoff = baseline + .055,
      local_cutoff = background + .055,
      original = plain,
      corrected = adjusted
    )
  }
  get_frame = function(v) {
    as.matrix(crop(setValues(rast(grid), v), frame), wide = TRUE)
  }
  maps[[site$site]] = lapply(
    list(
      red = red,
      valid = valid,
      reference = reference,
      plain = plain,
      adjusted = adjusted
    ),
    get_frame
  )
}
results = do.call(rbind, results)
write.csv(results, file.path(out, "measurements.csv"), row.names = FALSE)
print(
  results[, c(
    "site",
    "method",
    "background_available_pct",
    "detected_pct",
    "fraction_of_reference_clear_flagged_pct",
    "fraction_of_warm_reference_cloud_flagged_pct"
  )],
  row.names = FALSE,
  digits = 3
)
source(file.path(gallery, "land-cumulus-figures.R"))
