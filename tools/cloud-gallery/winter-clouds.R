# Snow and low cloud over the Dakotas, 6 January 2023, 19:01–19:04 UTC.
library(terra)
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
gallery = dirname(normalizePath(script))
source(file.path(gallery, "inputs.R"))
source(file.path(gallery, "dorian-fusion.R"))
out = file.path(gallery, "winter-clouds")
dir.create(out, showWarnings = FALSE)
cache = file.path(
  Sys.getenv(
    "RAYSHADER_CLOUD_CACHE",
    file.path(tools::R_user_dir("rayshader", "cache"), "cloud-gallery")
  ),
  "winter-20230106"
)
dir.create(cache, showWarnings = FALSE, recursive = TRUE)

# Files from one GOES-East CONUS scan. Keep native categorical values when
# sampling. The 500 m display grid does not increase their resolution.
products = c(
  red = "CMIPC",
  swir = "CMIPC",
  bt = "CMIPC",
  mask = "ACMC",
  phase = "ACTPC",
  top = "ACHAC"
)
suffix = c("C02", "C05", "C13", "", "", "")
times = c(
  "550_c20230061904056",
  "555_c20230061904073",
  "563_c20230061904041",
  "549_c20230061905032",
  "549_c20230061905470",
  "549_c20230061907042"
)
files = sprintf(
  "OR_ABI-L2-%s-M6%s_G16_s20230061901176_e20230061903%s.nc",
  products,
  suffix,
  times
)
bytes = c(72448322, 14352598, 4251560, 3843958, 608708, 248165)
sat = list()
for (i in seq_along(files)) {
  path = file.path(cache, files[i])
  if (!file.exists(path) || file.size(path) != bytes[i]) {
    download.file(
      sprintf(
        "https://noaa-goes16.s3.amazonaws.com/ABI-L2-%s/2023/006/19/%s",
        products[i],
        files[i]
      ),
      path,
      mode = "wb",
      quiet = TRUE
    )
  }
  stopifnot(file.size(path) == bytes[i])
  sat[[names(products)[i]]] = sds(path)
}

# Exact byte ranges from the public wrfsfcf00 GRIB2 index for this analysis.
grib = "https://noaa-hrrr-bdp-pds.s3.amazonaws.com/hrrr.20230106/conus/hrrr.t19z.wrfsfcf00.grib2"
fields = c("HGT", "SNOD", "LAND")
starts = c(30066895, 36116848, 138301526)
ends = c(32220589, 36789672, 138352465)
paths = file.path(cache, paste0(fields, ".grib2"))
for (i in seq_along(paths)) {
  if (
    !file.exists(paths[i]) || file.size(paths[i]) != ends[i] - starts[i] + 1
  ) {
    res = curl::curl_fetch_memory(
      grib,
      curl::new_handle(range = sprintf("%d-%d", starts[i], ends[i]))
    )
    stopifnot(
      res$status_code == 206,
      length(res$content) == ends[i] - starts[i] + 1
    )
    writeBin(res$content, paths[i])
  }
}
hrrr = rast(paths)
names(hrrr) = fields
mid = crds(project(
  vect(matrix(c(-99.9, 45.9), 1), crs = "EPSG:4326"),
  crs(hrrr)
))
w = crop(hrrr, ext(mid[1] + c(-240000, 240000), mid[2] + c(-180000, 180000)))
grid = disagg(rast(w[[1]]), fact = 6)
ground = values(resample(w$HGT, grid, method = "bilinear"), mat = FALSE)
snow = values(resample(w$SNOD, grid, method = "near"), mat = FALSE)
land = values(resample(w$LAND, grid, method = "near"), mat = FALSE) > .5
stopifnot(units(hrrr$SNOD) == "m", all(is.finite(ground)), all(is.finite(snow)))
ll = crds(project(as.points(grid, values = FALSE), "EPSG:4326")) * pi / 180
# Give the low deck a common nominal observation height for parallax. This
# shifts surface features slightly, especially close to snow and cloud edges.
xy = goes16_scan_navigation(ll)(ground + 500)
win = ext(range(xy[, 1]) + c(-15000, 15000), range(xy[, 2]) + c(-15000, 15000))
vars = c(
  red = "CMI",
  swir = "CMI",
  bt = "CMI",
  mask = "ACM",
  phase = "Phase",
  top = "HT"
)
bands = list()
for (name in names(vars)) {
  ds = sat[[name]]
  raw = crop(ds[vars[[name]]], win, snap = "out")
  dqf = crop(ds["DQF"], raw)
  # Phase stores the overall degraded bit in its least significant bit.
  good = if (name == "phase") (dqf %% 2 == 0) else (dqf == 0)
  qualified = ifel(good, raw, NA)
  nearest = name %in% c("mask", "phase", "top")
  bands[[name]] = extract(
    qualified,
    xy,
    method = if (nearest) "simple" else "bilinear"
  )[[1]]
}
valid = land &
  snow >= .05 &
  is.finite(bands$red) &
  is.finite(bands$swir) &
  is.finite(bands$bt) &
  is.finite(bands$mask)
stopifnot(any(valid), all(na.omit(bands$mask) %in% 0:3))
cutoff = unname(quantile(bands$red, .2, na.rm = TRUE)) + .055
original = !is.na(detect_gallery_puffs(
  grid,
  bands$red,
  bands$bt,
  cutoff,
  283,
  3
))
bright = !is.na(detect_gallery_puffs(
  grid,
  bands$red,
  bands$bt,
  cutoff,
  -Inf,
  3
))
cloud = bands$mask >= 2
liquid = cloud & bands$phase %in% c(1, 2)
# Stratify spectral summaries by cloud phase. The two satellite products
# share inputs, so these statistics describe the scene and its classifications.
groups = list(
  snow_covered_land = valid,
  noaa_clear_snow = valid & !cloud,
  noaa_cloudy_snow = valid & cloud,
  noaa_liquid_cloud_over_snow = valid & liquid
)
coverage = do.call(
  rbind,
  lapply(names(groups), function(group) {
    ii = which(groups[[group]])
    stopifnot(length(ii) > 0)
    data.frame(
      group,
      valid_cells = length(ii),
      original_pct = 100 * mean(original[ii]),
      red_only_pct = 100 * mean(bright[ii]),
      noaa_cloud_pct = 100 * mean(cloud[ii]),
      liquid_cloud_pct = 100 * mean(liquid[ii]),
      median_red = median(bands$red[ii]),
      median_swir = median(bands$swir[ii]),
      median_ir_k = median(bands$bt[ii]),
      max_ir_k = max(bands$bt[ii]),
      median_snow_m = median(snow[ii]),
      red_cutoff = cutoff
    )
  })
)
write.csv(coverage, file.path(out, "measurements.csv"), row.names = FALSE)
print(coverage, digits = 3)

# Compare airport reports from within 15 minutes of scan midpoint against
# the satellite value at each station. Restrict to unambiguous sky categories.
observations = lapply(c("ND_ASOS", "SD_ASOS"), function(network) {
  path = file.path(cache, paste0(network, ".csv"))
  if (!file.exists(path)) {
    url = paste0(
      "https://mesonet.agron.iastate.edu/cgi-bin/request/asos.py?network=",
      network,
      "&data=metar&data=skyc1&data=skyc2&data=skyc3&data=skyc4&year1=2023&month1=1&day1=6&hour1=18&minute1=45&year2=2023&month2=1&day2=6&hour2=19&minute2=18&tz=Etc%2FUTC&format=onlycomma&latlon=yes&report_type=3&report_type=4"
    )
    download.file(url, path, quiet = TRUE)
  }
  read.csv(path, na.strings = c("M", ""), strip.white = TRUE)
})
obs = do.call(rbind, observations)
obs$seconds_from_scan = as.numeric(difftime(
  as.POSIXct(obs$valid, tz = "UTC"),
  as.POSIXct("2023-01-06 19:02:30", tz = "UTC"),
  units = "secs"
))
obs = obs[abs(obs$seconds_from_scan) <= 15 * 60, ]
obs = obs[order(abs(obs$seconds_from_scan)), ]
obs = obs[!duplicated(obs$station), ]
xystation = crds(project(
  vect(obs, geom = c("lon", "lat"), crs = "EPSG:4326"),
  crs(grid)
))
idx = cellFromXY(grid, xystation)
keep = which(!is.na(idx) & valid[idx])
obs = obs[keep, ]
idx = idx[keep]
codes = obs[, paste0("skyc", 1:4)]
reported_cloud = apply(codes, 1, function(x) {
  any(trimws(x) %in% c("BKN", "OVC", "VV"))
})
reported_clear = apply(codes, 1, function(x) {
  any(trimws(x) %in% c("SKC", "CLR")) &&
    all(is.na(x) | trimws(x) %in% c("SKC", "CLR"))
})
obs$ground_report = ifelse(
  reported_cloud,
  "cloud",
  ifelse(reported_clear, "clear", "ambiguous")
)
obs$snow_depth_m = snow[idx]
obs$noaa_class = c("clear", "probably clear", "probably cloudy", "cloudy")[
  bands$mask[idx] + 1
]
obs$noaa_cloud = cloud[idx]
obs$old_cloud = original[idx]
obs$red = bands$red[idx]
obs$swir = bands$swir[idx]
obs$ir_kelvin = bands$bt[idx]
obs$noaa_top_m_asl = bands$top[idx]
obs$noaa_phase = c(
  "clear",
  "liquid",
  "supercooled liquid",
  "mixed",
  "ice",
  "unknown"
)[bands$phase[idx] + 1]
obs = obs[order(obs$station), ]
write.csv(obs, file.path(out, "airport-check.csv"), row.names = FALSE)
print(with(obs, table(ground_report, noaa_class)))

source(file.path(gallery, "winter-arctic.R"))
source(file.path(gallery, "winter-comparison.R"))
source(file.path(gallery, "winter-stratus.R"))
