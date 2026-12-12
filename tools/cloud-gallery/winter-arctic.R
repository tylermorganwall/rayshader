# Companion Arctic cutout for winter-clouds.R. Keep native 20 m classes for
# scoring and only reduce the rasters for the final figure.
arctic_cache = file.path(dirname(cache), "arctic-20230224")
dir.create(arctic_cache, recursive = TRUE, showWarnings = FALSE)
base_url = "https://sentinel-cogs.s3.us-west-2.amazonaws.com/sentinel-s2-l2a-cogs/4/W/EE/2023/2/S2A_4WEE_20230224_0_L2A"
assets = c("B04.tif", "B11.tif", "SCL.tif", "70026027502.csv")
urls = c(
  paste(base_url, assets[1:3], sep = "/"),
  "https://noaa-global-hourly-pds.s3.amazonaws.com/2023/70026027502.csv"
)
arctic_sizes = c(172708995, 46627081, 1726467, 9981758)
local = file.path(arctic_cache, assets)
for (i in seq_along(local)) {
  if (!file.exists(local[i]) || file.size(local[i]) != arctic_sizes[i]) {
    download.file(urls[i], local[i], mode = "wb", quiet = TRUE)
  }
  stopifnot(file.size(local[i]) == arctic_sizes[i])
}
scl = rast(local[3])
# Attach the nearest routine or special airport report within half an hour.
reports = read.csv(local[4], colClasses = "character")
reports = reports[reports$REPORT_TYPE %in% c("FM-15", "FM-16"), ]
pass = as.POSIXct("2023-02-24 22:35:45", tz = "UTC")
times_utc = as.POSIXct(reports$DATE, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")
delay = as.numeric(difftime(times_utc, pass, units = "mins"))
k = which.min(abs(delay))
stopifnot(abs(delay[k]) <= 30)
station = reports[k, c("STATION", "DATE", "LATITUDE", "LONGITUDE", "REM")]
location = vect(
  matrix(as.numeric(c(station$LONGITUDE, station$LATITUDE)), 1),
  crs = "EPSG:4326"
)
st_xy = project(location, crs(scl))
pt = crds(st_xy)
aoi = ext(pt[1] + c(-21000, 21000), pt[2] + c(-14000, 14000))
arctic_class = crop(scl, aoi)
stopifnot(ncell(arctic_class) == 2100 * 1400, all(res(arctic_class) == 20))
arctic_freq = freq(arctic_class)
arctic_freq = subset(
  arctic_freq,
  value >= 2 & value <= 11,
  select = c("value", "count")
)
classes = c(
  "cast shadow",
  "cloud shadow",
  "vegetation",
  "bare surface",
  "water",
  "unclassified",
  "medium-probability cloud",
  "high-probability cloud",
  "thin cirrus",
  "snow or ice"
)
arctic_freq$class = classes[arctic_freq$value - 1]
arctic_freq$percent = 100 * arctic_freq$count / sum(arctic_freq$count)
write.csv(arctic_freq, file.path(out, "arctic-classes.csv"), row.names = FALSE)
station$minutes_after_pass = delay[k]
station$class_at_airport = classes[extract(arctic_class, st_xy)[[2]] - 1]
vicinity = buffer(st_xy, width = 1000)
neighbor = extract(arctic_class, vicinity, touches = FALSE)[[2]]
neighbor = neighbor[neighbor %in% 2:11]
station$pct_cloud_within_1km = 100 * mean(neighbor %in% 8:10)
write.csv(station, file.path(out, "arctic-airport.csv"), row.names = FALSE)
print(arctic_freq)
print(station[c(
  "DATE",
  "minutes_after_pass",
  "class_at_airport",
  "pct_cloud_within_1km"
)])

# Separate display stretches for each Sentinel band. Digital values preserve
# order within each band. No inter-band arithmetic uses these display values.
arctic_panels = list()
for (j in 1:2) {
  band = crop(rast(local[j]), arctic_class)
  arctic_panels[[j]] = as.matrix(
    aggregate(band, fact = 100 / res(band)[1], fun = "mean", na.rm = TRUE),
    wide = TRUE
  )
}
arctic_panels[[3]] = as.matrix(
  aggregate(arctic_class, fact = 5, fun = "modal", na.rm = TRUE),
  wide = TRUE
)
