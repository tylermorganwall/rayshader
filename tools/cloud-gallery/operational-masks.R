# Same Sentinel-2B exposure processed independently by Fmask and Sen2Cor.
# A contemporary GOES scan and airport reports provide other viewpoints.
library(terra)
script = sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE))
gallery = dirname(normalizePath(script))
source(file.path(gallery, "inputs.R"))
source(file.path(gallery, "dorian-fusion.R"))
out = file.path(gallery, "operational-masks")
dir.create(out, showWarnings = FALSE)
cache = file.path(
  Sys.getenv(
    "RAYSHADER_CLOUD_CACHE",
    file.path(tools::R_user_dir("rayshader", "cache"), "cloud-gallery")
  ),
  "cloud-mask-comparison"
)
dir.create(cache, recursive = TRUE, showWarnings = FALSE)
id = "HLS.S30.T13TFM.2023006T175729.v2.0"
base = paste0(
  "https://hls2euwest.blob.core.windows.net/hls2/S30/13/T/FM/2023/01/06/",
  id,
  "/",
  id
)
goes_file = "OR_ABI-L2-ACMC-M6_G16_s20230061801176_e20230061803549_c20230061805048.nc"
urls = c(
  Fmask = paste0(base, ".Fmask.tif"),
  B04 = paste0(base, ".B04.tif"),
  SCL = "https://sentinel-cogs.s3.us-west-2.amazonaws.com/sentinel-s2-l2a-cogs/13/T/FM/2023/1/S2B_13TFM_20230106_0_L2A/SCL.tif",
  GOES = paste0(
    "https://noaa-goes16.s3.amazonaws.com/ABI-L2-ACMC/2023/006/18/",
    goes_file
  )
)
paths = setNames(
  file.path(cache, c("Fmask.tif", "B04.tif", "SCL.tif", goes_file)),
  names(urls)
)
bytes = c(Fmask = 624304, B04 = 29483608, SCL = 447030, GOES = 3887450)
for (key in names(urls)) {
  if (file.exists(paths[key]) && file.size(paths[key]) == bytes[key]) {
    next
  }
  url = urls[[key]]
  if (key %in% c("Fmask", "B04")) {
    # The public Planetary Computer endpoint issues a temporary read-only URL.
    sign = paste0(
      "https://planetarycomputer.microsoft.com/api/sas/v1/sign?href=",
      utils::URLencode(url, reserved = TRUE)
    )
    url = jsonlite::fromJSON(sign)$href
  }
  tmp = tempfile(tmpdir = cache)
  download.file(url, tmp, mode = "wb", quiet = TRUE)
  stopifnot(file.size(tmp) == bytes[key], file.rename(tmp, paths[key]))
}
qa = rast(paths["Fmask"])
# HLS v2 QA bit 1 is cloud. Adjacency, shadow and snow have their own bits.
# 255 is fill and must be removed before interpreting individual bits.
fmask = read_gallery_hls_cloud_mask(paths["Fmask"])
scl = rast(paths["SCL"])
# SCL 8, 9, 10 are medium/high probability cloud and thin cirrus.
# Exclude fill, defective and unclassified pixels from the comparison.
sen2cor = ifel(scl >= 2 & scl <= 11 & scl != 7, scl >= 8 & scl <= 10, NA)
# Cell boundaries align at 120 m for the 20 m and 30 m native products.
# Compare fractions so small cloud edges survive aggregation. Score only
# cells whose underlying samples are all valid in both products.
ff = aggregate(fmask, fact = 4, fun = "mean", na.rm = FALSE)
ss = aggregate(sen2cor, fact = 6, fun = "mean", na.rm = FALSE)
stopifnot(compareGeom(ff, ss))
ll = crds(project(as.points(rast(ff), values = FALSE), "EPSG:4326")) * pi / 180
xy = goes16_scan_navigation(ll)(1200)
window = ext(range(xy[, 1]) + c(-6000, 6000), range(xy[, 2]) + c(-6000, 6000))
gm = read_gallery_goes_cloud_mask(paths["GOES"], window)
gg = setValues(rast(ff), extract(gm, xy, method = "simple")[[1]])
v = values(c(ff, ss, gg))
ok = complete.cases(v)
stopifnot(any(ok), all(v[ok, ] >= 0 & v[ok, ] <= 1))
cover = data.frame(
  method = c("HLS Fmask", "Sen2Cor SCL", "GOES Enterprise"),
  valid_120m_cells = sum(ok),
  cloud_area_pct = 100 * colMeans(v[ok, , drop = FALSE]),
  row.names = NULL
)
write.csv(cover, file.path(out, "snow-area.csv"), row.names = FALSE)

# Nearest report per North Dakota station within 15 min of the 18:01 UTC
# exposure, within the tile and a valid cell for all three masks.
station_file = file.path(cache, "ND-1801.csv")
if (!file.exists(station_file)) {
  url = paste0(
    "https://mesonet.agron.iastate.edu/cgi-bin/request/asos.py?network=ND_ASOS&data=metar&data=skyc1&data=skyc2&data=skyc3&data=skyc4",
    "&year1=2023&month1=1&day1=6&hour1=17&minute1=46&year2=2023&month2=1&day2=6&hour2=18&minute2=17&tz=Etc%2FUTC&format=onlycomma&latlon=yes&report_type=3&report_type=4"
  )
  download.file(url, station_file, quiet = TRUE)
}
obs = read.csv(station_file, strip.white = TRUE, na.strings = c("M", ""))
delta = as.numeric(difftime(
  as.POSIXct(obs$valid, tz = "UTC"),
  as.POSIXct("2023-01-06 18:01:05", tz = "UTC"),
  units = "mins"
))
obs$minutes_from_pass = delta
obs = obs[order(abs(delta)), ]
obs = obs[abs(obs$minutes_from_pass) <= 15, ]
obs = obs[!duplicated(obs$station), ]
sites = project(
  vect(obs, geom = c("lon", "lat"), crs = "EPSG:4326"),
  crs(fmask)
)
obs$fmask_qa = extract(qa, sites)[[2]]
obs$fmask_cloud = extract(fmask, sites)[[2]]
obs$sen2cor_class = extract(scl, sites)[[2]]
obs$sen2cor_cloud = extract(sen2cor, sites)[[2]]
ll_site = as.matrix(obs[, c("lon", "lat")]) * pi / 180
obs$goes_cloud = extract(gm, goes16_scan_navigation(ll_site)(1200))[[1]] == 1
obs = obs[
  complete.cases(obs[, c("fmask_cloud", "sen2cor_cloud", "goes_cloud")]),
]
write.csv(obs, file.path(out, "airport-check.csv"), row.names = FALSE)
print(cover, digits = 4)
print(obs[, c(
  "station",
  "valid",
  "skyc1",
  "fmask_cloud",
  "sen2cor_class",
  "goes_cloud"
)])

library(grid)
ragg::agg_png(
  file.path(out, "snow-masks.png"),
  width = 1190,
  height = 750,
  res = 72,
  background = "white"
)
grid.newpage()
pushViewport(viewport(xscale = c(0, 1190), yscale = c(750, 0)))
label = function(x, y, words, size, bold = FALSE) {
  grid.text(
    words,
    x,
    y,
    just = c("left", "top"),
    default.units = "native",
    gp = gpar(
      fontsize = size,
      fontface = if (bold) "bold" else "plain",
      col = "#1F3946"
    )
  )
}
label(24, 18, "Three operational masks over western North Dakota", 32, TRUE)
label(
  24,
  64,
  "6 January 2023  ·  Sentinel-2B at 18:01 UTC  ·  GOES-16 scan at 18:01–18:03 UTC  ·  110 km across each map",
  17
)
red = values(
  aggregate(rast(paths["B04"]), fact = 4, fun = "mean", na.rm = TRUE),
  mat = FALSE
)
stretch = quantile(red, c(.015, .985), na.rm = TRUE)
gray_level = pmin(1, pmax(0, (red - stretch[1]) / diff(stretch)))
gray_level[!is.finite(gray_level)] = 0
titles = c("NASA HLS Fmask", "ESA Sen2Cor", "NOAA GOES Enterprise")
subtitles = c(
  "30 m QA cloud bit",
  "20 m scene classification",
  "2 km mask at nadir"
)
site_xy = crds(project(
  vect(obs, geom = c("lon", "lat"), crs = "EPSG:4326"),
  crs(ff)
))
for (j in 1:3) {
  left = 24 + (j - 1) * 388
  label(left, 122, titles[j], 22, TRUE)
  label(left, 154, subtitles[j], 16)
  # Orange alpha is the cloud fraction in each comparison cell. Use the same
  # observed red band underneath all three masks and gray for unavailable data.
  a = .85 * v[, j]
  a[!ok] = 0
  color = rgb(
    (1 - a) * gray_level + a * .91,
    (1 - a) * gray_level + a * .37,
    (1 - a) * gray_level + a * .09
  )
  color[!ok] = "#A6B4BA"
  grid.raster(
    matrix(color, nrow(ff), ncol(ff), byrow = TRUE),
    unit(left, "native"),
    unit(185, "native"),
    width = unit(366 / 72, "inches"),
    height = unit(366 / 72, "inches"),
    just = c("left", "top"),
    interpolate = FALSE
  )
  for (i in seq_len(nrow(obs))) {
    x = left + 366 * (site_xy[i, 1] - xmin(ff)) / (xmax(ff) - xmin(ff))
    y = 185 + 366 * (ymax(ff) - site_xy[i, 2]) / (ymax(ff) - ymin(ff))
    grid.points(
      unit(x, "native"),
      unit(y, "native"),
      pch = 21,
      size = unit(9, "points"),
      gp = gpar(fill = "white", col = "#12232F")
    )
    grid.text(
      obs$station[i],
      unit(x + 8, "native"),
      unit(y - 5, "native"),
      just = "left",
      gp = gpar(fontsize = 12, col = "#102C38", fontface = "bold")
    )
  }
  label(
    left,
    566,
    sprintf("%.1f%% cloud area", cover$cloud_area_pct[j]),
    20,
    TRUE
  )
}
label(
  24,
  617,
  "Orange marks cloud over the Sentinel-2 red image. The two high-resolution masks use the same exposure.",
  17
)
label(
  24,
  656,
  "DIK  ·  Dickinson reported mist and an overcast ceiling 200 ft above ground at 17:56 UTC.",
  17,
  TRUE
)
label(
  24,
  693,
  "BWW  ·  Bowman and HEI  ·  Hettinger both reported clear skies. Three stations give a local check.",
  16
)
invisible(dev.off())
