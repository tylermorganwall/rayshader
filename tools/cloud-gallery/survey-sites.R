# Generate a fixed, weather-blind sample. Each archive time serves five
# different maps, so repeating the experiment reuses large source files.
out = "tools/cloud-gallery/sky-survey"
dir.create(out, recursive = TRUE, showWarnings = FALSE)
times = c(
  "2024-05-22T16:15:00Z",
  "2024-08-29T19:15:00Z",
  "2024-02-11T15:02:00Z",
  "2024-03-16T23:02:00Z",
  "2024-06-12T12:02:00Z",
  "2024-07-19T21:02:00Z",
  "2024-09-12T22:02:00Z",
  "2024-11-06T17:02:00Z",
  "2024-12-03T20:02:00Z",
  "2024-10-03T14:32:00Z"
)
# Broad geographic anchors. Each observer is displaced within a 16 km
# square around its anchor. Selection never depends on the scene's weather.
sites = read.table(
  text = "
Ozark_Foothills 35.85 -92.51
Lake_Michigan 43.48 -87.06
Central_Iowa 41.85 -93.79
Louisiana_Delta 29.52 -90.06
Blue_Ridge 35.63 -82.65
Puget_Sound 47.83 -122.51
Snake_River_Plain 42.88 -114.55
Mendocino_Shelf 39.32 -124.65
Mojave_Desert 35.22 -115.56
Wasatch_Range 40.66 -111.59
Michigan_Thumb 43.65 -83.04
Piedmont 34.11 -83.49
Chesapeake_Bay 37.78 -76.27
Southern_Ozarks 36.87 -91.36
Cape_Canaveral 28.52 -80.60
Columbia_Gorge 45.68 -121.53
Olympic_Coast 47.34 -124.31
Central_Valley 36.64 -119.84
Sonoran_Desert 32.25 -111.19
Powder_River_Basin 44.49 -107.55
Cape_Cod 41.84 -70.02
Adirondacks 44.12 -73.96
Alabama_Black_Belt 32.37 -87.32
Mississippi_Sound 30.22 -88.93
Upper_Red_River 46.22 -96.74
Big_Bend 29.38 -103.18
Flint_Hills 38.18 -96.53
Palm_Beach_Shelf 26.68 -79.71
Lake_Erie_East 42.29 -79.96
Delaware_Valley 40.07 -75.23
Mobile_Bay 30.47 -88.01
Cumberland_Plateau 36.02 -85.01
Georgia_Bight 31.42 -80.27
Long_Island_Sound 41.09 -72.47
Northern_Maine 46.56 -68.47
Monterey_Shelf 36.55 -122.82
San_Juan_Mountains 37.76 -107.66
Oregon_High_Desert 43.52 -119.20
Gallatin_Valley 45.79 -111.22
Southern_California_Bight 33.22 -118.02
Lake_Superior 47.58 -88.59
Coastal_Bend 28.52 -96.51
Red_River_South 33.98 -98.35
Sandhills 42.12 -101.58
Hudson_Valley 41.92 -73.95
San_Francisco_Bay 37.70 -122.31
Sierra_Nevada 38.74 -120.04
Pacific_Northwest_Shelf 46.21 -124.82
Great_Salt_Lake 41.19 -112.53
Grand_Canyon 36.19 -112.08
",
  col.names = c("region", "lat", "lon")
)
set.seed(20261219)
n = nrow(sites)
sites$id = sprintf("G%02d", seq_len(n))
sites$region = gsub("_", " ", sites$region)
sites$datetime = rep(times, each = 5)
sites$lon = round(
  sites$lon + runif(n, -8, 8) / (111.32 * cospi(sites$lat / 180)),
  5
)
sites$lat = round(sites$lat + runif(n, -8, 8) / 111.32, 5)
sites$width_km = unlist(replicate(
  length(times),
  sample(c(40, 56, 72, 96, 128)),
  simplify = FALSE
))
sites$bearing = sample(0:359, n)
sites$pitch = sample(rep(c(26, 30, 34, 40, 55), 10))
sites$fov = 74
sites = sites[c(
  "id",
  "region",
  "lon",
  "lat",
  "datetime",
  "width_km",
  "bearing",
  "pitch",
  "fov"
)]
stopifnot(
  n == 50,
  !anyDuplicated(sites[c("lon", "lat")]),
  !anyDuplicated(sites$id)
)
old = read.csv("tools/cloud-gallery/datetime-validation/scenes.csv")
stopifnot(
  !any(
    outer(sites$lat, old$lat, "-")^2 + outer(sites$lon, old$lon, "-")^2 < .1^2
  )
)
write.csv(sites, file.path(out, "sites.csv"), row.names = FALSE)
